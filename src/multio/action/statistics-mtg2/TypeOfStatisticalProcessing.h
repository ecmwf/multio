/*
 * (C) Copyright 2026- ECMWF.
 *
 * This software is licensed under the terms of the Apache Licence Version 2.0
 * which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
 * In applying this licence, ECMWF does not waive the privileges and immunities
 * granted to it by virtue of its status as an intergovernmental organisation nor
 * does it submit to any jurisdiction.
 */

#pragma once

#include <cstdint>
#include <optional>
#include <string>

#include "eccodes/mappings/statistics/StatisticsMappings.h"

#include "multio/message/Metadata.h"


namespace multio::action::statistics_mtg2 {

using eccodes::mappings::TypeOfStatisticalProcessing;

// The typeOfStatisticalProcessing (GRIB2 code table 4.10) of an operation, or nullopt if the operation has none in
// eccodes::mappings::TypeOfStatisticalProcessing (e.g. difference, inverse-difference, instant).
std::optional<TypeOfStatisticalProcessing> operationTypeOfStatisticalProcessing(const std::string& opname);

// The typeOfStatisticalProcessing of a param, from the metkit statistics mappings, or nullopt if the param is not
// known to be statistical with a type in eccodes::mappings::TypeOfStatisticalProcessing.
std::optional<TypeOfStatisticalProcessing> paramTypeOfStatisticalProcessing(std::int64_t param);

// Whether param is statistical with the typeOfStatisticalProcessing of the operation. Throws if the operation has no
// typeOfStatisticalProcessing in GRIB2 code table 4.10.
bool hasOperation(std::int64_t param, const std::string& opname);

// Replaces the param in the metadata by its variant for the typeOfStatisticalProcessing of the operation. If there is
// no such variant, throws if strict and leaves the param unchanged otherwise. Does nothing for an operation without a
// typeOfStatisticalProcessing in GRIB2 code table 4.10.
void applyParamMapping(message::Metadata& metadata, const std::string& opname, bool strict = true);

}  // namespace multio::action::statistics_mtg2
