/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "au3-builtin-effects/LegacyCompressorBase.h"

bool operator==(const LegacyCompressorSettings& a, const LegacyCompressorSettings& b);
inline bool operator!=(const LegacyCompressorSettings& a, const LegacyCompressorSettings& b) { return !(a == b); }

namespace au::effects {
class LegacyCompressorEffect : public LegacyCompressorBase
{
public:
    LegacyCompressorEffect() = default;
    ~LegacyCompressorEffect() override = default;

    EffectGroup GetGroup() const override;

    using LegacyCompressorBase::Threshold;
    using LegacyCompressorBase::NoiseFloor;
    using LegacyCompressorBase::Ratio;
    using LegacyCompressorBase::AttackTime;
    using LegacyCompressorBase::ReleaseTime;
    using LegacyCompressorBase::Normalize;
    using LegacyCompressorBase::UsePeak;
};
}
