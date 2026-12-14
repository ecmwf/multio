/*
 * (C) Copyright 2025- ECMWF.
 *
 * This software is licensed under the terms of the Apache Licence Version 2.0
 * which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
 * In applying this licence, ECMWF does not waive the privileges and immunities
 * granted to it by virtue of its status as an intergovernmental organisation nor
 * does it submit to any jurisdiction.
 */

#include "eckit/testing/Test.h"

#include "../../MultioTestEnvironment.h"

namespace multio::test::mars2mars {

using multio::message::Message;
using multio::message::Metadata;
using multio::test::MultioTestEnvironment;

namespace {

/// A plan that only converts the AIFS v3.0 special cases: soil temperature and soil moisture
/// layers passed on levtype=sfc, and the 100 m wind components. The fields are chosen by a
/// `select` action in front of `mars2mars`, which converts whatever it receives.
const std::string aifsPlan = R"json({
    "name": "mars2mars_aifs_test",
    "actions": [
        {
            "type": "select",
            "match": [
                {
                    "param": [139, 170, 183, 236, 39, 40, 41, 42, 228246, 228247],
                    "levtype": ["sfc"]
                }
            ]
        },
        { "type": "mars2mars" },
        {
            "type": "debug-sink"
        }
    ]
})json";

/// A plan without a `select` action: every field goes through all metkit rules.
const std::string unrestrictedPlan = R"json({
    "name": "mars2mars_unrestricted_test",
    "actions": [
        { "type": "mars2mars" },
        { "type": "debug-sink" }
    ]
})json";

/// A plan that keeps the ensemble wave stream but lets every other stream be mapped.
const std::string preserveWaefPlan = R"json({
    "name": "mars2mars_preserve_streams_test",
    "actions": [
        { "type": "mars2mars", "preserve-streams": ["waef"] },
        { "type": "debug-sink" }
    ]
})json";

/// Metadata of an operational wave field: significant wave height (140229).
Metadata waveField(const std::string& stream, const std::string& type) {
    auto md = Metadata({
        {"class", "od"},
        {"stream", stream},
        {"type", type},
        {"expver", "0001"},
        {"date", 20260901},
        {"time", 0},
        {"step", 6},
        {"param", 140229},
        {"levtype", "sfc"},
        {"grid", "O1280"},
    });
    if (type == "pf") {
        md.set("number", std::int64_t{1});
    }
    return md;
}

/// Metadata of an AIFS single forecast field as the anemoi multio plugin sends it.
Metadata aifsField(std::int64_t param, const std::string& levtype) {
    return Metadata({
        {"class", "ai"},
        {"stream", "oper"},
        {"type", "fc"},
        {"expver", "0001"},
        {"model", "aifs-single"},
        {"date", 20260930},
        {"time", 0},
        {"step", 6},
        {"timespan", "none"},
        {"param", param},
        {"levtype", levtype},
        {"grid", "N320"},
        {"packing", "ccsds"},
        {"misc-generatingProcessIdentifier", 6},
        {"misc-precision", "double"},
    });
}

Message fieldMessage(Metadata md) {
    std::vector<double> values = {0.0, 1.0, 2.0};
    auto pl = eckit::Buffer(values.data(), values.size() * sizeof(double));
    return Message({Message::Tag::Field, {}, {}, std::move(md)}, std::move(pl));
}

}  // namespace

//----------------------------------------------------------------------------------------------------------------------

CASE("Soil temperature stl1 on sfc becomes sot on sol level 1") {
    auto env = MultioTestEnvironment(aifsPlan);

    EXPECT_NO_THROW(env.process(fieldMessage(aifsField(139, "sfc"))));
    EXPECT_EQUAL(env.debugSink().size(), 1);

    const auto& md = env.debugSink().front().metadata();
    EXPECT_EQUAL(md.get<std::int64_t>("param"), 260360);
    EXPECT_EQUAL(md.get<std::string>("levtype"), "sol");
    EXPECT_EQUAL(md.get<std::int64_t>("levelist"), 1);

    // Untouched keys keep their original representation
    EXPECT_EQUAL(md.get<std::string>("model"), "aifs-single");
    EXPECT_EQUAL(md.get<std::int64_t>("step"), 6);
    EXPECT_EQUAL(md.get<std::int64_t>("misc-generatingProcessIdentifier"), 6);
}

CASE("Soil temperature stl4 on sfc becomes sot on sol level 4") {
    auto env = MultioTestEnvironment(aifsPlan);

    EXPECT_NO_THROW(env.process(fieldMessage(aifsField(236, "sfc"))));
    EXPECT_EQUAL(env.debugSink().size(), 1);

    const auto& md = env.debugSink().front().metadata();
    EXPECT_EQUAL(md.get<std::int64_t>("param"), 260360);
    EXPECT_EQUAL(md.get<std::string>("levtype"), "sol");
    EXPECT_EQUAL(md.get<std::int64_t>("levelist"), 4);
}

CASE("Soil moisture swvl3 on sfc becomes vsw on sol level 3") {
    auto env = MultioTestEnvironment(aifsPlan);

    EXPECT_NO_THROW(env.process(fieldMessage(aifsField(41, "sfc"))));
    EXPECT_EQUAL(env.debugSink().size(), 1);

    const auto& md = env.debugSink().front().metadata();
    EXPECT_EQUAL(md.get<std::int64_t>("param"), 260199);
    EXPECT_EQUAL(md.get<std::string>("levtype"), "sol");
    EXPECT_EQUAL(md.get<std::int64_t>("levelist"), 3);
}

CASE("100 m wind 100u on sfc becomes u on hl level 100") {
    // mars2grib encodes this as 0/2/2 on a 103 surface at 100 m. With the AIFS v3.0 entries of
    // the eccodes MTG2 switch concept, eccodes reads the message back as param=228246, levtype=sfc,
    // which is what FDB indexes.
    auto env = MultioTestEnvironment(aifsPlan);

    EXPECT_NO_THROW(env.process(fieldMessage(aifsField(228246, "sfc"))));
    EXPECT_EQUAL(env.debugSink().size(), 1);

    const auto& md = env.debugSink().front().metadata();
    EXPECT_EQUAL(md.get<std::int64_t>("param"), 131);
    EXPECT_EQUAL(md.get<std::string>("levtype"), "hl");
    EXPECT_EQUAL(md.get<std::int64_t>("levelist"), 100);
}

CASE("100 m wind 100v on sfc becomes v on hl level 100") {
    auto env = MultioTestEnvironment(aifsPlan);

    EXPECT_NO_THROW(env.process(fieldMessage(aifsField(228247, "sfc"))));
    EXPECT_EQUAL(env.debugSink().size(), 1);

    const auto& md = env.debugSink().front().metadata();
    EXPECT_EQUAL(md.get<std::int64_t>("param"), 132);
    EXPECT_EQUAL(md.get<std::string>("levtype"), "hl");
    EXPECT_EQUAL(md.get<std::int64_t>("levelist"), 100);
}

CASE("Fields the select action leaves out never reach the conversion") {
    auto env = MultioTestEnvironment(aifsPlan);

    // Total precipitation has a local-to-WMO rule in metkit that needs value scaling; the select
    // action in front keeps it out of this plan, so nothing is converted and nothing fails.
    EXPECT_NO_THROW(env.process(fieldMessage(aifsField(228, "sfc"))));
    EXPECT_EQUAL(env.debugSink().size(), 0);
}

CASE("Without a select action a rule that needs value scaling is an error") {
    auto env = MultioTestEnvironment(unrestrictedPlan);

    // 228 -> 228228 requires scaleValuesBy=1000 which this action cannot honour
    EXPECT_THROWS(env.process(fieldMessage(aifsField(228, "sfc"))));
    EXPECT_EQUAL(env.debugSink().size(), 0);
}

CASE("Wave streams are mapped to the atmospheric streams by default") {
    auto env = MultioTestEnvironment(unrestrictedPlan);

    EXPECT_NO_THROW(env.process(fieldMessage(waveField("waef", "pf"))));
    EXPECT_NO_THROW(env.process(fieldMessage(waveField("wave", "fc"))));
    EXPECT_EQUAL(env.debugSink().size(), 2);

    EXPECT_EQUAL(env.debugSink().front().metadata().get<std::string>("stream"), "enfo");
    env.debugSink().pop();
    EXPECT_EQUAL(env.debugSink().front().metadata().get<std::string>("stream"), "oper");
}

CASE("A stream listed in preserve-streams is kept, the others are still mapped") {
    auto env = MultioTestEnvironment(preserveWaefPlan);

    EXPECT_NO_THROW(env.process(fieldMessage(waveField("waef", "pf"))));
    EXPECT_NO_THROW(env.process(fieldMessage(waveField("wave", "fc"))));
    EXPECT_EQUAL(env.debugSink().size(), 2);

    const auto& waef = env.debugSink().front().metadata();
    EXPECT_EQUAL(waef.get<std::string>("stream"), "waef");
    EXPECT_EQUAL(waef.get<std::int64_t>("param"), 140229);
    EXPECT_EQUAL(waef.get<std::int64_t>("number"), 1);
    env.debugSink().pop();

    EXPECT_EQUAL(env.debugSink().front().metadata().get<std::string>("stream"), "oper");
}

CASE("preserve-streams must be a list of stream names") {
    const std::string badPlan = R"json({
        "name": "mars2mars_bad_preserve_streams_test",
        "actions": [
            { "type": "mars2mars", "preserve-streams": "waef" },
            { "type": "debug-sink" }
        ]
    })json";

    EXPECT_THROWS(MultioTestEnvironment{badPlan});
}

CASE("Non-field messages pass through") {
    auto env = MultioTestEnvironment(aifsPlan);

    EXPECT_NO_THROW(env.process(Message({Message::Tag::Flush, {}, {}, Metadata{}})));
    EXPECT_EQUAL(env.debugSink().size(), 1);
    EXPECT(env.debugSink().front().tag() == Message::Tag::Flush);
}

//----------------------------------------------------------------------------------------------------------------------

}  // namespace multio::test::mars2mars

int main(int argc, char** argv) {
    return eckit::testing::run_tests(argc, argv);
}
