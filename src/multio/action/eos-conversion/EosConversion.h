/*
 * (C) Copyright 2026- ECMWF.
 *
 * This software is licensed under the terms of the Apache Licence Version 2.0
 * which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
 * In applying this licence, ECMWF does not waive the privileges and immunities
 * granted to it by virtue of its status as an intergovernmental organisation nor
 * does it submit to any jurisdiction.
 */

/// @date Dec 2026

/// Action "eos-conversion": converts pairs of ocean temperature/salinity fields from
/// TEOS-10 (conservative temperature CT [degC], absolute salinity SA [g/kg]) to
/// EOS-80 (potential temperature [degC], practical salinity [psu]) using GSW-C:
///
///   theta = gsw_pt_from_ct(SA, CT)
///   SP    = gsw_sp_from_sa(SA, p, lon, lat)
///
/// The converted values replace the input values; the metadata is not changed.
/// The two fields of a pair are needed together, so the action keeps the first one
/// until its partner (same values of the "match-keys") arrives, then forwards both.
/// A field still without its partner at the next flush is an error.
///
/// Requirements on the input messages:
///  - global fields on a native ORCA grid (i.e. after "aggregate"); lon/lat are taken
///    from the atlas-orca grid "<grid>_T";
///  - the pressure comes from a nominal depth per level, chosen by the field's
///    "typeOfLevel": "oceanSurface" is at p = 0; for any other type T, the depths [m]
///    of all levels must be in the global parametrization under "<depth-key-prefix>T"
///    (default prefix "nemo-depth-"; NEMO sends nemo-depth-oceanModelLayer (T points)
///    and nemo-depth-oceanModel (W points) once at start), and "level" (from 1) picks
///    the depth;
///  - with "apply-land-mask" (default), the domain land mask (category ocean-mask)
///    must be known on this server, as for the "mask" action. Land points and points
///    equal to the message's missing value (if "bitmapPresent") are left unchanged.
///
/// The pairs are given by paramId. The two fields of a pair are matched on the
/// "match-keys" (default: level, step).
///
/// Example:
///   - type: eos-conversion
///     grid: eORCA1
///     source-eos: teos10
///     target-eos: eos80
///     pairs:
///       - temperature: 262501   # 3D sea water temperature (NEMO toce)
///         salinity: 262500      # 3D sea water salinity (NEMO soce)
///       - temperature: 262101   # sea surface temperature (NEMO sst)
///         salinity: 262100      # sea surface salinity (NEMO sss)

#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <string>
#include <vector>

#include "multio/action/ChainedAction.h"

namespace multio::action::eos_conversion {

class EosConversion : public ChainedAction {
public:
    explicit EosConversion(const ComponentConfiguration& compConf);

    void executeImpl(message::Message msg) override;

private:
    struct FieldPair {
        std::int64_t temperature;  // paramId
        std::int64_t salinity;     // paramId
    };

    // Per-level data that does not change in time (depth is nominal per level)
    struct LevelFactors {
        // SP = SA * factor, or NaN in the Baltic Sea where gsw_sp_from_sa_baltic is used
        std::vector<double> spFactor;
    };

    void print(std::ostream& os) const override;

    std::optional<std::size_t> pairIndex(std::int64_t paramId, bool& isTemperature) const;
    std::string pairingKey(std::size_t pair, const message::Message& msg) const;

    void convert(message::Message& temperature, message::Message& salinity);

    template <typename Precision>
    void convertImpl(message::Message& temperature, message::Message& salinity);

    std::vector<bool> oceanPoints(const message::Message& msg, std::size_t size) const;

    void loadCoordinates();
    const LevelFactors& levelFactors(double depth);
    double depth(const message::Message& msg) const;

    std::string gridName_;
    std::vector<FieldPair> pairs_;
    std::vector<std::string> matchKeys_;
    std::string depthKeyPrefix_;
    bool applyLandMask_;

    std::vector<double> lon_;
    std::vector<double> lat_;

    std::map<double, LevelFactors> factors_;  // keyed by depth [m]

    // pairing key -> (message, is temperature)
    std::map<std::string, std::pair<message::Message, bool>> pending_;
};

}  // namespace multio::action::eos_conversion
