/*
 * (C) Copyright 2026- ECMWF.
 *
 * This software is licensed under the terms of the Apache Licence Version 2.0
 * which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
 * In applying this licence, ECMWF does not waive the privileges and immunities
 * granted to it by virtue of its status as an intergovernmental organisation nor
 * does it submit to any jurisdiction.
 */

#include <algorithm>
#include <iostream>
#include <sstream>
#include <string>

#include "eckit/config/LocalConfiguration.h"
#include "eckit/config/YAMLConfiguration.h"
#include "eckit/exception/Exceptions.h"
#include "eckit/testing/Test.h"

#include "multio/action/statistics-mtg2/cfg/StatisticsOptions.h"

namespace multio::test::statistics_mtg2 {

using multio::action::statistics_mtg2::StatisticsOptions;

namespace {

eckit::LocalConfiguration options(const std::string& yaml) {
    std::istringstream in(yaml);
    return eckit::LocalConfiguration{eckit::YAMLConfiguration{in}};
}

// Construct the options, expect a UserError and return its message
std::string userError(const std::string& yaml) {
    try {
        StatisticsOptions opt{options(yaml)};
    }
    catch (const eckit::UserError& e) {
        std::cout << e.what() << std::endl;
        return e.what();
    }
    throw eckit::SeriousBug("Expected eckit::UserError to be thrown", Here());
}

bool contains(const std::string& s, const std::string& sub) {
    return s.find(sub) != std::string::npos;
}

}  // namespace

CASE("set-metadata - a map of strings is accepted") {
    StatisticsOptions opt{options("set-metadata:\n  stream: sfmd\n  type: fcmean\n")};
    const auto& md = opt.setMetadata();
    EXPECT_EQUAL(md.size(), std::size_t{2});
    EXPECT(std::find(md.begin(), md.end(), std::make_pair(std::string{"stream"}, std::string{"sfmd"})) != md.end());
    EXPECT(std::find(md.begin(), md.end(), std::make_pair(std::string{"type"}, std::string{"fcmean"})) != md.end());
}

CASE("set-metadata - missing is empty") {
    StatisticsOptions opt{options("restart-prefix: StatisticsDump\n")};
    EXPECT(opt.setMetadata().empty());
}

CASE("set-metadata - a list gives a clear error") {
    auto msg = userError("set-metadata:\n  - stream: sfmd\n");
    EXPECT(contains(msg, "\"options.set-metadata\" must be a map"));
    EXPECT(contains(msg, "remove the leading \"-\""));
    EXPECT(contains(msg, "sfmd"));
}

CASE("set-metadata - non-string values are converted to strings (existing behaviour)") {
    StatisticsOptions opt{options("set-metadata:\n  number: 5\n")};
    const auto& md = opt.setMetadata();
    EXPECT_EQUAL(md.size(), std::size_t{1});
    EXPECT(md[0] == std::make_pair(std::string{"number"}, std::string{"5"}));
}

}  // namespace multio::test::statistics_mtg2

int main(int argc, char** argv) {
    return eckit::testing::run_tests(argc, argv);
}
