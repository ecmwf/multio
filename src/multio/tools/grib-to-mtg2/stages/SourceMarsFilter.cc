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
/// @brief Standalone `SourceMarsFilter` stage implementation for the isolated `grib-to-mtg2` pipeline.

#include "multio/tools/grib-to-mtg2/stages/SourceMarsFilter.h"

#include <iostream>

#include "metkit/mars2mars/api/RequestValidity.h"

#include "multio/tools/grib-to-mtg2/Utils.h"
#include "multio/tools/grib-to-mtg2/stages/MarsSelectors.h"

namespace multio::grib_to_mtg2 {

void validateSourceMarsFilterContext(const eckit::LocalConfiguration& config) {
    if (config.has("verbosity")) {
        (void)config.getLong("verbosity");
    }
    if (config.has("enable-debug-sink")) {
        (void)config.getBool("enable-debug-sink");
    }

    (void)parseMarsSelectors(config, "source-mars-filter");
}

SourceMarsFilterContext parseSourceMarsFilterContext(const eckit::LocalConfiguration& config) {
    SourceMarsFilterContext parsed;

    parsed.verbosity = config.has("verbosity") ? config.getLong("verbosity") : 0;
    parsed.enableDebugSink = config.has("enable-debug-sink") && config.getBool("enable-debug-sink");
    if (parsed.verbosity < 0) {
        parsed.verbosity = 0;
    }
    if (parsed.verbosity > 3) {
        parsed.verbosity = 3;
    }

    parsed.selectors = parseMarsSelectors(config, "source-mars-filter");

    return parsed;
}

void freeSourceMarsFilterContext(SourceMarsFilterContext& context) noexcept {
    (void)context;
}

SourceMarsFilterCode runSourceMarsFilterStage(const eckit::LocalConfiguration& mars,
                                              const eckit::LocalConfiguration& misc,
                                              const SourceMarsFilterContext& context) noexcept {
    try {
        // The same check as every other conversion tool: a field without a counterpart in the converted
        // archive (e.g. a statistic over a time window at step 0) is not converted.
        const auto validity = metkit::mars2mars::isRequestValidForConversion(mars);
        if (!validity.valid) {
            if (context.verbosity > 1) {
                std::cout << "source-mars-filter: not valid for conversion: " << validity.reason << std::endl;
            }
            return SourceMarsFilterCode::RejectedNotValidForConversion;
        }

        if (context.selectors && marsSelectorsMatch(*context.selectors, mars, misc)) {
            return SourceMarsFilterCode::RejectedBySelector;
        }

        return SourceMarsFilterCode::Accepted;
    }
    catch (...) {
        printTrappedErrorDisclaimer();
        return SourceMarsFilterCode::FailedSourceMarsFilter;
    }
}

}  // namespace multio::grib_to_mtg2
