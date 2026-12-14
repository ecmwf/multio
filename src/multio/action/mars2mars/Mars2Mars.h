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
/// @brief Action `mars2mars`: normalise the MARS keys of a field through metkit's mars2mars rules.
///
/// The action reads the MARS record from the message metadata, passes it through
/// `metkit::mars2mars::Mars2Mars::convert` and writes the changed keys back into the
/// metadata. The payload is never touched.
///
/// Configuration:
///
/// @code{.yaml}
/// - type: select
///   match:
///     - param: [139, 170, 183, 236, 39, 40, 41, 42, 228246, 228247]
///       levtype: [sfc]
/// - type: mars2mars
///   # Optional. Forwarded to the metkit API.
///   mars2mars-options:
///     printErrorStackToStdErr: false
///   # Optional. Fields of these streams keep their stream; all their other keys are converted.
///   preserve-streams: [wave, waef]
/// @endcode
///
/// The action converts every field it receives: metkit applies *all* of its rules, there is
/// no switch for individual rules. The one exception is `preserve-streams`: metkit maps the
/// wave streams to their atmospheric counterparts (`wave` to `oper`, `waef` to `enfo`, ...) and
/// the retired `scda` and `scwv` to `oper`. A field whose incoming stream is listed keeps it.
/// The metkit rules still run on the mapped stream, only the result for `stream` is not
/// written back. Some rules (local-to-WMO parameter renames) also require
/// the field values to be scaled. This action does not transform values and fails loudly
/// when such a rule fires. Selecting the fields is not its job: put a `select` action in
/// front of it, in a plan of its own, so that only the fields whose keys need renaming
/// reach it.

#pragma once

#include <memory>
#include <set>
#include <string>

#include "metkit/mars2mars/api/Mars2Mars.h"

#include "multio/action/ChainedAction.h"

namespace multio::action::mars2mars {

//----------------------------------------------------------------------------------------------------------------------

class Mars2Mars : public ChainedAction {
public:
    explicit Mars2Mars(const ComponentConfiguration& compConf);

    void executeImpl(message::Message msg) override;

private:
    void print(std::ostream& os) const override;

    void applyInplace(message::Metadata& md);

    std::unique_ptr<metkit::mars2mars::Mars2Mars> converter_;

    /// Incoming streams that are kept as they are instead of being replaced by the stream metkit maps them to.
    std::set<std::string> preserveStreams_;
};

//----------------------------------------------------------------------------------------------------------------------

}  // namespace multio::action::mars2mars
