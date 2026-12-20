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

#pragma once

#include <optional>
#include <string>

#include "eckit/config/LocalConfiguration.h"

#include "multio/message/MetadataMatcher.h"

namespace multio::grib_to_mtg2 {

/// @brief Parse the optional `selectors` section of a filter stage.
/// @param config Stage-local context subconfiguration.
/// @param stageName Option-file name of the stage, used in error messages.
/// @return The parsed selectors, or `std::nullopt` when the stage has none.
/// @throw eckit::BadValue If `selectors` is present but is not a configuration section.
std::optional<multio::message::match::MatchReduce> parseMarsSelectors(const eckit::LocalConfiguration& config,
                                                                      const std::string& stageName);

/// @brief Evaluate selectors against `mars + misc` converted into `multio::message::Metadata`.
/// @return `true` when the selectors match, which for a filter stage means rejection.
bool marsSelectorsMatch(const multio::message::match::MatchReduce& selectors, const eckit::LocalConfiguration& mars,
                        const eckit::LocalConfiguration& misc);

}  // namespace multio::grib_to_mtg2
