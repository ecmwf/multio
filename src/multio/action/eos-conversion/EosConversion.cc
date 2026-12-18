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

#include "atlas/grid.h"
#include "atlas/library.h"
#include "atlas/parallel/mpi/mpi.h"

#include "eckit/config/LocalConfiguration.h"
#include "eckit/exception/Exceptions.h"
#include "eckit/log/Log.h"

#include "multio/domain/Mask.h"
#include "multio/message/Parametrization.h"
#include "multio/util/PrecisionTag.h"

#include "gswteos-10.h"

namespace multio::action::eos_conversion {

namespace {

// Within one plan, the two fields of a pair are at the same level and output step
const std::vector<std::string> defaultMatchKeys{"level", "step"};

std::string fullGridName(const std::string& grid) {
    // eORCA1 -> eORCA1_T ; an explicit subtype (eORCA1_T) is kept as is
    return (grid.find('_') == std::string::npos) ? grid + "_T" : grid;
}

// The source and target EOS must be given explicitly in the plans. Only TEOS-10 -> EOS-80 is implemented.
void checkEosConversion(const eckit::Configuration& cfg) {
    for (const std::string key : {"source-eos", "target-eos"}) {
        if (!cfg.has(key)) {
            throw eckit::UserError("eos-conversion: \"" + key + "\" is required (teos10 or eos80)", Here());
        }
    }
    const std::string source = cfg.getString("source-eos");
    const std::string target = cfg.getString("target-eos");
    for (const std::string& eos : {source, target}) {
        if (eos != "teos10" && eos != "eos80") {
            throw eckit::UserError("eos-conversion: unknown EOS \"" + eos + "\" (use teos10 or eos80)", Here());
        }
    }
    if (source == target) {
        throw eckit::UserError("eos-conversion: source-eos and target-eos are both \"" + source
                                   + "\": this conversion is useless, remove the action",
                               Here());
    }
    if (source != "teos10" || target != "eos80") {
        throw eckit::UserError("eos-conversion: only teos10 -> eos80 is supported, got " + source + " -> " + target,
                               Here());
    }
}

// Numeric metadata value, or nothing if the key is absent. Senders put doubles in the metadata, but a whole-number
// double (e.g. a missing value of 0.0) is written as "0" in the metadata string that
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
    depthKeyPrefix_{compConf.parsedConfig().getString("depth-key-prefix", "nemo-depth-")},
    applyLandMask_{compConf.parsedConfig().getBool("apply-land-mask", true)} {

    const auto& cfg = compConf.parsedConfig();
    checkEosConversion(cfg);
    if (!cfg.has("pairs")) {
        throw eckit::UserError("eos-conversion: \"pairs\" (list of {temperature, salinity} paramIds) is required",
                               Here());
    }
    for (const auto& p : cfg.getSubConfigurations("pairs")) {
        pairs_.push_back(FieldPair{p.getLong("temperature"), p.getLong("salinity")});
    }
    if (pairs_.empty()) {
        throw eckit::UserError("eos-conversion: \"pairs\" must not be empty", Here());
    }
}


std::optional<std::size_t> EosConversion::pairIndex(std::int64_t paramId, bool& isTemperature) const {
    for (std::size_t i = 0; i < pairs_.size(); ++i) {
        if (pairs_[i].temperature == paramId) {
            isTemperature = true;
            return i;
        }
        if (pairs_[i].salinity == paramId) {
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
        executeNext(std::move(msg));
        return;
    }

    if (msg.tag() != message::Message::Tag::Field) {
        executeNext(std::move(msg));
        return;
    }

    const auto paramId = msg.metadata().getOpt<std::int64_t>("paramId");
    bool isTemperature = false;
    auto pair = paramId ? pairIndex(*paramId, isTemperature) : std::nullopt;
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
        throw eckit::SeriousBug("eos-conversion: received field \"" + msg.name() + "\" (paramId "
                                    + std::to_string(*paramId) + ") twice for " + key,
                                Here());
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


// Nominal depth [m] of the field's level. The depths of each type of level are sent once by the model as global
// parametrization (as doubles in a payload, so they are exact); the field's typeOfLevel selects the array and its
// level (counted from 1) the depth.
double EosConversion::depth(const message::Message& msg) const {
    const auto& md = msg.metadata();
    const auto typeOfLevel = md.getOpt<std::string>("typeOfLevel");
    if (!typeOfLevel) {
        throw eckit::SeriousBug("eos-conversion: field \"" + msg.name() + "\" has no typeOfLevel", Here());
    }
    if (*typeOfLevel == "oceanSurface") {
        return 0.0;
    }

    const std::string key = depthKeyPrefix_ + *typeOfLevel;
    const auto& global = message::Parametrization::instance().get();
    auto it = global.find(key);
    if (it == global.end()) {
        throw eckit::SeriousBug("eos-conversion: no depths for typeOfLevel \"" + *typeOfLevel + "\" of field \""
                                    + msg.name() + "\": parametrization \"" + key
                                    + "\" is missing (sent by the model at start, check the plans route it to the servers)",
                                Here());
    }
    const auto& depths = it->second.get<std::vector<double>>();

    const auto level = md.get<std::int64_t>("level");
    if (level < 1 || static_cast<std::size_t>(level) > depths.size()) {
        std::ostringstream oss;
        oss << "eos-conversion: level " << level << " of field \"" << msg.name() << "\" is outside the "
            << depths.size() << " depths of " << key;
        throw eckit::SeriousBug(oss.str(), Here());
    }
    return depths[level - 1];
}


const EosConversion::LevelFactors& EosConversion::levelFactors(double depth) {
    auto it = factors_.find(depth);
    if (it != factors_.end()) {
        return it->second;
    }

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

    const auto& lf = levelFactors(depth(salinity));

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
    os << " ], depth-key-prefix=" << depthKeyPrefix_ << ")";
}


static ActionBuilder<EosConversion> EosConversionBuilder("eos-conversion");

}  // namespace multio::action::eos_conversion
