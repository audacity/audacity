/*
 * Audacity: A Digital Audio Editor
 */
#include "distortionsettingspecs.h"
#include "distortioneffect.h"

#include "../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
namespace {
using Spec = SettingSpec<EffectDistortionSettings>;

Spec threshold(QString title)
{
    return { DistortionEffect::Threshold_dB, std::move(title), units::decibels() };
}

Spec noiseFloor(QString title)
{
    return { DistortionEffect::NoiseFloor, std::move(title), units::decibels() };
}

Spec param1(QString title)
{
    return { DistortionEffect::Param1, std::move(title), units::none() };
}

Spec param2(QString title)
{
    return { DistortionEffect::Param2, std::move(title), units::none() };
}

Spec repeats(QString title)
{
    return { DistortionEffect::Repeats, std::move(title), units::none() };
}
}

std::vector<Spec> DistortionSettingSpecs::specs()
{
    return {
        { DistortionEffect::DCBlock,
          //: Label of the Distortion effect checkbox that removes the DC offset (a constant shift away from zero) from the result
          muse::qtrc("effects/distortion", "DC blocking filter"),
          units::none() },
    };
}

std::vector<Spec> DistortionSettingSpecs::knobSpecs(int tableType)
{
    //: Label of the Distortion effect knob that sets how strong the distortion is
    const QString distortionAmount = muse::qtrc("effects/distortion", "Distortion amount");
    //: Label of the Distortion effect knob that sets the volume of the result
    const QString outputLevel = muse::qtrc("effects/distortion", "Output level");
    //: Label of the Distortion effect knob that sets how much the volume is raised again after clipping
    const QString makeupGain = muse::qtrc("effects/distortion", "Make-up gain");

    switch (static_cast<DistortionEffect::kTableType>(tableType)) {
    case DistortionEffect::kHardClip:
        return {
            //: Label of the Distortion effect knob that sets the level above which the sound is clipped, in decibels
            threshold(muse::qtrc("effects/distortion", "Clipping level")),
            //: Label of the Distortion effect knob that sets how much the sound is amplified before clipping
            param1(muse::qtrc("effects/distortion", "Drive")),
            param2(makeupGain),
        };
    case DistortionEffect::kSoftClip:
        return {
            //: Label of the Distortion effect knob that sets the level above which the sound is softly clipped, in decibels
            threshold(muse::qtrc("effects/distortion", "Clipping threshold")),
            //: Label of the Distortion effect knob that sets how abrupt the soft clipping is
            param1(muse::qtrc("effects/distortion", "Hardness")),
            param2(makeupGain),
        };
    case DistortionEffect::kHalfSinCurve:
    case DistortionEffect::kExpCurve:
    case DistortionEffect::kLogCurve:
    case DistortionEffect::kSinCurve:
        return {
            param1(distortionAmount),
            param2(outputLevel),
        };
    case DistortionEffect::kCubic:
        return {
            param1(distortionAmount),
            param2(outputLevel),
            //: Label of the Distortion effect knob that sets how many times the cubic curve is applied
            repeats(muse::qtrc("effects/distortion", "Repeat processing")),
        };
    case DistortionEffect::kEvenHarmonics:
        return {
            param1(distortionAmount),
            //: Label of the Distortion effect knob that sets how bright the added even harmonics sound
            param2(muse::qtrc("effects/distortion", "Harmonic brightness")),
        };
    case DistortionEffect::kLeveller:
        return {
            //: Label of the Distortion effect knob that sets the level below which the sound is treated as silence, in decibels
            noiseFloor(muse::qtrc("effects/distortion", "Noise floor")),
            //: Label of the Distortion effect knob that makes small changes to the levelling between two whole degrees
            param1(muse::qtrc("effects/distortion", "Levelling fine adjustment")),
            //: Label of the Distortion effect knob that sets how strongly the levels are made equal, from 0 to 5
            repeats(muse::qtrc("effects/distortion", "Degree of levelling")),
        };
    case DistortionEffect::kRectifier:
        return {
            param1(distortionAmount),
        };
    case DistortionEffect::kHardLimiter:
        return {
            //: Label of the Distortion effect knob that sets the level that the sound cannot go above, in decibels
            threshold(muse::qtrc("effects/distortion", "Limit")),
            //: Label of the Distortion effect knob that sets how much of the limited sound is in the result
            param1(muse::qtrc("effects/distortion", "Wet level")),
            //: Label of the Distortion effect knob that sets how much of the sound above the limit is added back
            param2(muse::qtrc("effects/distortion", "Residual level")),
        };
    case DistortionEffect::nTableTypes:
        break;
    }
    return {};
}
}
