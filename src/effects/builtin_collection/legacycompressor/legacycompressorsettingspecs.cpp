/*
 * Audacity: A Digital Audio Editor
 */
#include "legacycompressorsettingspecs.h"
#include "legacycompressoreffect.h"

#include "../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<LegacyCompressorSettings> > LegacyCompressorSettingSpecs::specs()
{
    return {
        { LegacyCompressorEffect::Threshold,
          //: Label of the Legacy Compressor effect knob that sets the level above which the sound is compressed, in decibels
          muse::qtrc("effects/legacycompressor", "Threshold"),
          units::decibels() },
        { LegacyCompressorEffect::NoiseFloor,
          //: Label of the Legacy Compressor effect knob that sets the level below which the sound is not made louder, in decibels
          muse::qtrc("effects/legacycompressor", "Noise floor"),
          units::decibels() },
        { LegacyCompressorEffect::Ratio,
          //: Label of the Legacy Compressor effect knob that sets how much the sound above the threshold is compressed. A value of 2 means 2:1.
          muse::qtrc("effects/legacycompressor", "Ratio"),
          units::none() },
        { LegacyCompressorEffect::AttackTime,
          //: Label of the Legacy Compressor effect knob that sets how fast the compression starts when the sound gets louder, in seconds
          muse::qtrc("effects/legacycompressor", "Attack time"),
          units::seconds() },
        { LegacyCompressorEffect::ReleaseTime,
          //: Label of the Legacy Compressor effect knob that sets how fast the compression stops when the sound gets quieter, in seconds
          muse::qtrc("effects/legacycompressor", "Release time"),
          units::seconds() },
        { LegacyCompressorEffect::Normalize,
          //: Label of the Legacy Compressor effect checkbox. When it is on, the result is made louder so that its peak is at 0 dB. "Make-up" means to correct for the reduction.
          muse::qtrc("effects/legacycompressor", "Make-up gain for 0 dB after compressing"),
          units::none() },
        { LegacyCompressorEffect::UsePeak,
          //: Label of the Legacy Compressor effect checkbox. When it is on, the compression uses the peak levels of the sound, not the average (RMS) levels.
          muse::qtrc("effects/legacycompressor", "Compress based on peaks"),
          units::none() },
    };
}
}
