#pragma once

#include "au3-builtin-effects/DistortionBase.h"

bool operator==(const EffectDistortionSettings& a, const EffectDistortionSettings& b);
inline bool operator!=(const EffectDistortionSettings& a, const EffectDistortionSettings& b) { return !(a == b); }

namespace au::effects {
class DistortionEffect : public DistortionBase
{
public:
    DistortionEffect() = default;
    ~DistortionEffect() override = default;

    EffectGroup GetGroup() const override;

    using DistortionBase::kTableType;
    using DistortionBase::kHardClip;
    using DistortionBase::kSoftClip;
    using DistortionBase::kHalfSinCurve;
    using DistortionBase::kExpCurve;
    using DistortionBase::kLogCurve;
    using DistortionBase::kCubic;
    using DistortionBase::kEvenHarmonics;
    using DistortionBase::kSinCurve;
    using DistortionBase::kLeveller;
    using DistortionBase::kRectifier;
    using DistortionBase::kHardLimiter;
    using DistortionBase::nTableTypes;
    using DistortionBase::kTableTypeStrings;
    using DistortionBase::TableTypeIndx;
    using DistortionBase::DCBlock;
    using DistortionBase::Threshold_dB;
    using DistortionBase::NoiseFloor;
    using DistortionBase::Param1;
    using DistortionBase::Param2;
    using DistortionBase::Repeats;
};
}
