/*
 * (C) Copyright 2026- ECMWF.
 *
 * This software is licensed under the terms of the Apache Licence Version 2.0
 * which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
 * In applying this licence, ECMWF does not waive the privileges and immunities
 * granted to it by virtue of its status as an intergovernmental organisation nor
 * does it submit to any jurisdiction.
 */

#include "EosConversion.h"

#include <cmath>
#include <cstdint>
#include <limits>
#include <sstream>
#include <type_traits>

#include <unistd.h>

#include "atlas/grid.h"
#include "atlas/library.h"
#include "atlas/parallel/mpi/mpi.h"

#include "eckit/config/LocalConfiguration.h"
#include "eckit/exception/Exceptions.h"
#include "eckit/log/Log.h"

#include "multio/domain/Mask.h"
#include "multio/util/PrecisionTag.h"

#include "gswteos-10.h"

namespace multio::action::eos_conversion {

namespace {

const std::vector<std::string> defaultMatchKeys{"level",       "step",        "startDate",
                                                "startTime",   "currentDate", "currentTime"};

std::string fullGridName(const std::string& grid) {
    // eORCA1 -> eORCA1_T ; an explicit subtype (eORCA1_T) is kept as is
    return (grid.find('_') == std::string::npos) ? grid + "_T" : grid;
}

// Numeric metadata value, or nothing if the key is absent. Senders put doubles in the metadata, but a whole-number
// double (e.g. a depth of 0.0 at the surface, or a missing value of 0.0) is written as "0" in the metadata string that
// is passed between client and server, and comes back as an integer. Both are accepted here, so a plain integer
// does not make the action fail (getOpt<double> throws on an integer).
std::optional<double> numberFromMetadata(const message::Message& msg, const std::string& key) {
    const auto& md = msg.metadata();
    auto it = md.find(key);
    if (it == md.end()) {
        return std::nullopt;
    }
    return it->second.visit([&](const auto& v) -> double {
        using V = std::decay_t<decltype(v)>;
        if constexpr (std::is_same_v<V, double>) {
            return v;
        }
        else if constexpr (std::is_same_v<V, std::int64_t>) {
            return static_cast<double>(v);
        }
        else {
            throw eckit::UserError("eos-conversion: metadata \"" + key + "\" must be a number", Here());
        }
    });
}

}  // namespace


EosConversion::EosConversion(const ComponentConfiguration& compConf) :
    ChainedAction(compConf),
    gridName_{fullGridName(compConf.parsedConfig().getString("grid"))},
    matchKeys_{compConf.parsedConfig().getStringVector("match-keys", defaultMatchKeys)},
    depthKey_{compConf.parsedConfig().getString("depth-key", "misc-depth")},
    applyLandMask_{compConf.parsedConfig().getBool("apply-land-mask", true)} {

    const auto& cfg = compConf.parsedConfig();
    if (!cfg.has("pairs")) {
        throw eckit::UserError("eos-conversion: \"pairs\" (list of {temperature, salinity}) is required", Here());
    }
    for (const auto& p : cfg.getSubConfigurations("pairs")) {
        pairs_.push_back(FieldPair{p.getString("temperature"), p.getString("salinity")});
    }
    if (pairs_.empty()) {
        throw eckit::UserError("eos-conversion: \"pairs\" must not be empty", Here());
    }
}


// DEVELOPMENT ONLY: timing and memory summary, to measure the cost of the conversion.
// Printed at each flush after new pairs were converted (running totals), and once at exit.
void EosConversion::logSummary(const char* when) const {
    char host[256] = "?";
    gethostname(host, sizeof(host) - 1);
    std::size_t cacheBytes = 0;
    for (const auto& entry : factors_) {
        cacheBytes += entry.second.spFactor.size() * sizeof(double);
    }
    eckit::Log::info() << "eos-conversion summary (" << when << ") [" << host << ":" << getpid()
                       << "] grid=" << gridName_ << " points=" << lon_.size()
                       << " pairs=" << statistics_.actionTiming_.updates()
                       << " total=" << statistics_.actionTiming_.elapsedTimeSeconds() << "s"
                       << " coordinates=" << coordinateTiming_.elapsedTimeSeconds() << "s"
                       << " factors=" << factorTiming_.elapsedTimeSeconds() << "s (" << factors_.size() << " levels, "
                       << cacheBytes / (1024.0 * 1024.0) << " MiB)"
                       << " unpaired=" << pending_.size() << std::endl;
}


EosConversion::~EosConversion() {
    try {
        logSummary("exit");
    }
    catch (...) {
        // never throw from a destructor
    }
}


std::optional<std::size_t> EosConversion::pairIndex(const std::string& name, bool& isTemperature) const {
    for (std::size_t i = 0; i < pairs_.size(); ++i) {
        if (pairs_[i].temperature == name) {
            isTemperature = true;
            return i;
        }
        if (pairs_[i].salinity == name) {
            isTemperature = false;
            return i;
        }
    }
    return std::nullopt;
}


std::string EosConversion::pairingKey(std::size_t pair, const message::Message& msg) const {
    std::ostringstream os;
    os << "pair=" << pair;
    const auto& md = msg.metadata();
    for (const auto& k : matchKeys_) {
        auto it = md.find(k);
        if (it != md.end()) {
            os << ";" << k << "=" << it->second;
        }
    }
    return os.str();
}


void EosConversion::executeImpl(message::Message msg) {
    if (msg.tag() == message::Message::Tag::Flush) {
        if (!pending_.empty()) {
            std::ostringstream os;
            os << "eos-conversion: " << pending_.size() << " field(s) without their temperature/salinity partner at flush:";
            for (const auto& [key, entry] : pending_) {
                os << " [" << entry.first.name() << " " << key << "]";
            }
            os << ". Both fields of each pair must be output, at the same frequency, and reach the same"
                  " server and plan (check the NEMO output, the transport hash-keys and the select action).";
            throw eckit::SeriousBug(os.str(), Here());
        }
        if (statistics_.actionTiming_.updates() != pairsAtLastSummary_) {  // DEVELOPMENT ONLY
            pairsAtLastSummary_ = statistics_.actionTiming_.updates();
            logSummary("flush");
        }
        executeNext(std::move(msg));
        return;
    }

    if (msg.tag() != message::Message::Tag::Field) {
        executeNext(std::move(msg));
        return;
    }

    bool isTemperature = false;
    auto pair = pairIndex(msg.name(), isTemperature);
    if (!pair) {
        executeNext(std::move(msg));
        return;
    }

    auto key = pairingKey(*pair, msg);
    auto it = pending_.find(key);
    if (it == pending_.end()) {
        pending_.emplace(key, std::make_pair(std::move(msg), isTemperature));
        return;
    }

    if (it->second.second == isTemperature) {
        throw eckit::SeriousBug("eos-conversion: received field \"" + msg.name() + "\" twice for " + key, Here());
    }

    message::Message other = std::move(it->second.first);
    pending_.erase(it);

    message::Message& temperature = isTemperature ? msg : other;
    message::Message& salinity = isTemperature ? other : msg;

    {
        util::ScopedTiming timing{statistics_.actionTiming_};
        convert(temperature, salinity);
    }

    executeNext(std::move(temperature));
    executeNext(std::move(salinity));
}


void EosConversion::convert(message::Message& temperature, message::Message& salinity) {
    if (temperature.precision() != salinity.precision()) {
        throw eckit::SeriousBug("eos-conversion: \"" + temperature.name() + "\" and \"" + salinity.name()
                                    + "\" have different precisions",
                                Here());
    }
    util::dispatchPrecisionTag(temperature.precision(), [&](auto pt) {
        using Precision = typename decltype(pt)::type;
        convertImpl<Precision>(temperature, salinity);
    });
}


void EosConversion::loadCoordinates() {
    if (!lon_.empty()) {
        return;
    }
    util::ScopedTiming timing{coordinateTiming_};
    atlas::initialize();  // no-op if atlas is already initialised (e.g. by the encode action)

    eckit::Log::info() << "eos-conversion: loading coordinates of grid " << gridName_ << std::endl;
    atlas::Grid grid;
    {
        atlas::mpi::Scope mpi_scope("self");
        grid = atlas::Grid{gridName_};
    }

    lon_.reserve(grid.size());
    lat_.reserve(grid.size());
    for (const auto p : grid.lonlat()) {
        lon_.push_back(p.lon());
        lat_.push_back(p.lat());
    }
}


const EosConversion::LevelFactors& EosConversion::levelFactors(double depth) {
    auto it = factors_.find(depth);
    if (it != factors_.end()) {
        return it->second;
    }

    util::ScopedTiming timing{factorTiming_};

    // SP = (SA / ups) / (1 + SAAR(p, lon, lat)), as in gsw_sp_from_sa, except in the
    // Baltic Sea where gsw_sp_from_sa returns gsw_sp_from_sa_baltic (affine in SA).
    // SAAR does not depend on time, so the factor is computed once per level.
    const double ups = 35.16504 / 35.0;  // gsw_ups
    const std::size_t n = lon_.size();

    LevelFactors lf;
    lf.spFactor.resize(n);
#pragma omp parallel for schedule(static)
    for (std::size_t i = 0; i < n; ++i) {
        if (gsw_sp_from_sa_baltic(35.0, lon_[i], lat_[i]) < GSW_ERROR_LIMIT) {
            lf.spFactor[i] = std::numeric_limits<double>::quiet_NaN();
            continue;
        }
        const double p = (depth > 0.0) ? gsw_p_from_z(-depth, lat_[i], 0.0, 0.0) : 0.0;
        double saar = gsw_saar(p, lon_[i], lat_[i]);
        if (saar == GSW_INVALID_VALUE) {
            saar = 0.0;  // outside the SAAR atlas: use the reference composition
        }
        lf.spFactor[i] = 1.0 / (ups * (1.0 + saar));
    }

    return factors_.emplace(depth, std::move(lf)).first->second;
}


std::vector<bool> EosConversion::oceanPoints(const message::Message& msg, std::size_t size) const {
    std::vector<bool> ocean(size, true);

    if (applyLandMask_) {
        const auto bkey = domain::Mask::key(msg.metadata());
        const auto bitmask = domain::Mask::instance().get(bkey);
        std::size_t offset = 0;
        for (const auto& valLengthPair : bitmask) {
            if (!valLengthPair.first) {
                for (std::size_t i = offset; i < offset + valLengthPair.second && i < size; ++i) {
                    ocean[i] = false;
                }
            }
            offset += valLengthPair.second;
        }
        if (offset != size) {
            std::ostringstream oss;
            oss << "eos-conversion: land mask for key \"" << bkey << "\" has " << offset
                << " points but the field has " << size;
            throw eckit::SeriousBug(oss.str(), Here());
        }
    }

    return ocean;
}


template <typename Precision>
void EosConversion::convertImpl(message::Message& temperature, message::Message& salinity) {
    const std::size_t n = temperature.size() / sizeof(Precision);
    if (salinity.size() / sizeof(Precision) != n) {
        throw eckit::SeriousBug("eos-conversion: \"" + temperature.name() + "\" and \"" + salinity.name()
                                    + "\" have different sizes",
                                Here());
    }

    loadCoordinates();
    if (lon_.size() != n) {
        std::ostringstream oss;
        oss << "eos-conversion: grid " << gridName_ << " has " << lon_.size() << " points but field \""
            << temperature.name() << "\" has " << n;
        throw eckit::SeriousBug(oss.str(), Here());
    }

    const double depth = numberFromMetadata(salinity, depthKey_).value_or(0.0);
    const auto& lf = levelFactors(depth);

    const auto ocean = oceanPoints(salinity, n);

    // Missing values already present in the fields (if any) are skipped too
    auto missing = [](const message::Message& m) -> std::optional<Precision> {
        if (m.metadata().getOpt<bool>("bitmapPresent").value_or(false)) {
            if (auto mv = numberFromMetadata(m, "missingValue")) {
                return static_cast<Precision>(*mv);
            }
        }
        return std::nullopt;
    };
    const auto tMissing = missing(temperature);
    const auto sMissing = missing(salinity);

    temperature.acquire();
    salinity.acquire();
    auto* t = static_cast<Precision*>(temperature.payload().modifyData());
    auto* s = static_cast<Precision*>(salinity.payload().modifyData());

    // Points are independent; shared data (ocean, lf, lon_, lat_) is only read
#pragma omp parallel for schedule(static)
    for (std::size_t i = 0; i < n; ++i) {
        if (!ocean[i] || (tMissing && t[i] == *tMissing) || (sMissing && s[i] == *sMissing)) {
            continue;
        }
        const double sa = s[i];
        const double ct = t[i];

        t[i] = static_cast<Precision>(gsw_pt_from_ct(sa, ct));

        const double f = lf.spFactor[i];
        s[i] = static_cast<Precision>(std::isnan(f) ? gsw_sp_from_sa_baltic(sa, lon_[i], lat_[i]) : sa * f);
    }
}


void EosConversion::print(std::ostream& os) const {
    os << "EosConversion(TEOS-10 -> EOS-80, grid=" << gridName_ << ", pairs=[";
    for (const auto& p : pairs_) {
        os << " (" << p.temperature << "," << p.salinity << ")";
    }
    os << " ], depth-key=" << depthKey_ << ")";
}


static ActionBuilder<EosConversion> EosConversionBuilder("eos-conversion");

}  // namespace multio::action::eos_conversion
