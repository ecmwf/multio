/*
 * (C) Copyright 2026- ECMWF.
 *
 * This software is licensed under the terms of the Apache Licence Version 2.0
 * which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
 * In applying this licence, ECMWF does not waive the privileges and immunities
 * granted to it by virtue of its status as an intergovernmental organisation nor
 * does it submit to any jurisdiction.
 */

#include "TypeOfStatisticalProcessing.h"

#include <sstream>

#include "eckit/exception/Exceptions.h"

#include "multio/datamod/ContainerInterop.h"
#include "multio/datamod/MarsKeys.h"
#include "multio/datamod/core/EntryParser.h"


namespace multio::action::statistics_mtg2 {

namespace dm = multio::datamod;
namespace mm = metkit::mappings;

namespace {

// Operations with a typeOfStatisticalProcessing in GRIB2 code table 4.10. Difference (4) and inverse-difference (8)
// are in the table but not in metkit::mappings::TypeOfStatisticalProcessing: no param has them as variant.
bool isInCodeTable(const std::string& opname) {
    return operationTypeOfStatisticalProcessing(opname).has_value() || opname == "difference"
        || opname == "inverse-difference";
}

}  // namespace

std::optional<TypeOfStatisticalProcessing> operationTypeOfStatisticalProcessing(const std::string& opname) {
    if (opname == "average") {
        return TypeOfStatisticalProcessing::Average;
    }
    if (opname == "accumulate") {
        return TypeOfStatisticalProcessing::Accumulation;
    }
    if (opname == "maximum") {
        return TypeOfStatisticalProcessing::Maximum;
    }
    if (opname == "minimum") {
        return TypeOfStatisticalProcessing::Minimum;
    }
    if (opname == "stddev") {
        return TypeOfStatisticalProcessing::StandardDeviation;
    }
    return std::nullopt;
}

std::optional<TypeOfStatisticalProcessing> paramTypeOfStatisticalProcessing(std::int64_t param) {
    const auto type = mm::typeOfStatisticalProcessing(param);
    if (type == TypeOfStatisticalProcessing::Instant) {
        return std::nullopt;
    }
    return type;
}

bool hasOperation(std::int64_t param, const std::string& opname) {
    if (!isInCodeTable(opname)) {
        std::ostringstream os;
        os << "TypeOfStatisticalProcessing of operation " << opname << " is undefined!" << std::endl;
        throw eckit::SeriousBug(os.str(), Here());
    }
    const auto type = operationTypeOfStatisticalProcessing(opname);
    return type && paramTypeOfStatisticalProcessing(param) == type;
}

void applyParamMapping(message::Metadata& metadata, const std::string& opname, bool strict) {
    if (!isInCodeTable(opname)) {
        return;
    }

    const auto& param = dm::parseEntry(dm::PARAM, metadata);
    if (!param.isSet()) {
        throw eckit::SeriousBug("Metadata does not contain param!", Here());
    }

    const auto paramOld = param.get().id();
    if (const auto type = operationTypeOfStatisticalProcessing(opname)) {
        if (const auto paramNew = mm::paramVariant(paramOld, *type)) {
            dm::dumpEntry(dm::PARAM, dm::PARAM.makeEntry(dm::Param{*paramNew}), metadata);
            return;
        }
    }
    if (!strict) {
        return;
    }

    std::ostringstream os;
    os << "Mapping for param=" << paramOld << " and operation=" << opname << " is undefined!" << std::endl;
    throw eckit::SeriousBug(os.str(), Here());
}

}  // namespace multio::action::statistics_mtg2
