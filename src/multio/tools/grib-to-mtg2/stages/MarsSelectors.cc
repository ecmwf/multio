/*
 * (C) Copyright 2025- ECMWF.
 *
 * This software is licensed under the terms of the Apache Licence Version 2.0
 * which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
 * In applying this licence, ECMWF does not waive the privileges and immunities
 * granted to it by virtue of its status as an intergovernmental organisation
 * nor does it submit to any jurisdiction.
 */

/// @file
/// @brief Option-file selectors shared by the `SourceMarsFilter` and `MarsBasedFilter` stages.

#include "multio/tools/grib-to-mtg2/stages/MarsSelectors.h"

#include "eckit/exception/Exceptions.h"

#include "multio/message/Metadata.h"

namespace multio::grib_to_mtg2 {

std::optional<multio::message::match::MatchReduce> parseMarsSelectors(const eckit::LocalConfiguration& config,
                                                                      const std::string& stageName) {
    if (!config.has("selectors")) {
        return std::nullopt;
    }

    if (!config.isSubConfiguration("selectors")) {
        throw eckit::BadValue(stageName + " option 'selectors' must be a configuration section", Here());
    }

    return multio::message::match::MatchReduce::construct(config.getSubConfiguration("selectors"));
}

bool marsSelectorsMatch(const multio::message::match::MatchReduce& selectors, const eckit::LocalConfiguration& mars,
                        const eckit::LocalConfiguration& misc) {
    multio::message::Metadata metadata = multio::message::toMetadata(mars);
    metadata.updateOverwrite(multio::message::toMetadata(misc));
    return selectors.matches(metadata);
}

}  // namespace multio::grib_to_mtg2
