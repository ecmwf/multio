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
/// @brief Standalone `SourceMarsFilter` stage for the isolated `grib-to-mtg2` pipeline.
///
/// The stage runs between `GribToMars` and `MarsToMars`, on the MARS keys of the source message (the pre-MTG2
/// keys produced by grib2mars). The later `MarsBasedFilter` stage is its counterpart on the converted (MTG2)
/// keys.

#pragma once

#include <cstdint>
#include <optional>

#include "eckit/config/LocalConfiguration.h"

#include "multio/message/MetadataMatcher.h"
#include "multio/tools/grib-to-mtg2/StageOutcomes.h"

namespace multio::grib_to_mtg2 {

/// @brief Parsed context consumed by the standalone `SourceMarsFilter` stage.
///
/// The stage first asks metkit whether the field has a counterpart after the conversion
/// (`metkit::mars2mars::isRequestValidForConversion`); that check is not optional, because mars2mars refuses
/// to convert such a field. When `selectors` is present, it is then evaluated against the source `mars + misc`
/// converted into `multio::message::Metadata`; a selector match means rejection.
struct SourceMarsFilterContext {
    std::int64_t verbosity = 0;
    bool enableDebugSink = false;
    std::optional<multio::message::match::MatchReduce> selectors;
};

/// @brief Validate the raw context consumed by the `SourceMarsFilter` stage.
/// @param config Stage-local context subconfiguration.
/// @throw eckit exception If a known option value is invalid.
void validateSourceMarsFilterContext(const eckit::LocalConfiguration& config);

/// @brief Parse the stage-local `SourceMarsFilter` context once for reuse.
/// @param config Stage-local context subconfiguration.
/// @return Parsed stage-local context.
SourceMarsFilterContext parseSourceMarsFilterContext(const eckit::LocalConfiguration& config);

void freeSourceMarsFilterContext(SourceMarsFilterContext& context) noexcept;

/// @brief Run the standalone `SourceMarsFilter` stage.
/// @param mars Source (pre-MTG2) MARS dictionary, as produced by `GribToMars`.
/// @param misc Source misc dictionary.
/// @param context Parsed stage-local context.
/// @return `RejectedNotValidForConversion` when the field has no counterpart after the conversion,
///         `RejectedBySelector` when a configured selector matches, `FailedSourceMarsFilter` when the checks
///         themselves fail, otherwise `Accepted`.
SourceMarsFilterCode runSourceMarsFilterStage(const eckit::LocalConfiguration& mars,
                                              const eckit::LocalConfiguration& misc,
                                              const SourceMarsFilterContext& context) noexcept;

}  // namespace multio::grib_to_mtg2
