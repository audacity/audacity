/*
 * Audacity: A Digital Audio Editor
 */
#include "limitersettingspecs.h"

#include "../../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<LimiterSettings> > LimiterSettingSpecs::specs()
{
    return {
        { LimiterEffect::thresholdDb,
          //: Label of the Compressor and Limiter effect knob that sets the level above which the effect turns the volume down, in decibels
          muse::qtrc("effects", "Threshold"),
          units::decibels() },
        { LimiterEffect::makeupTargetDb,
          //: Label of the Limiter effect knob that sets the level that the limited sound is brought to, in decibels
          muse::qtrc("effects", "Output"),
          units::decibels() },
        { LimiterEffect::kneeWidthDb,
          //: Label of the Compressor and Limiter effect knob that sets how gradually the effect sets in around the threshold, in decibels
          muse::qtrc("effects", "Knee width"),
          units::decibels() },
        { LimiterEffect::lookaheadMs,
          //: Label of the Compressor and Limiter effect knob that sets how far ahead the effect reads the sound, so that it can react before a peak, in milliseconds
          muse::qtrc("effects", "Lookahead"),
          units::milliseconds() },
        { LimiterEffect::releaseMs,
          //: Label of the Compressor and Limiter effect knob that sets how quickly the effect stops acting once the level falls back below the threshold, in milliseconds
          muse::qtrc("effects", "Release"),
          units::milliseconds() },
        { LimiterEffect::showInput,
          //: Label of the Compressor and Limiter effect checkbox that shows the input level in the graph
          muse::qtrc("effects/compressor", "Input"),
          units::none() },
        { LimiterEffect::showOutput,
          //: Label of the Compressor and Limiter effect checkbox that shows the output level in the graph
          muse::qtrc("effects/compressor", "Output"),
          units::none() },
        { LimiterEffect::showActual,
          //: Label of the Compressor and Limiter effect checkbox that shows the amount of compression in the graph
          muse::qtrc("effects/compressor", "Compression"),
          units::none() },
        // No view shows this setting
        { LimiterEffect::showTarget, QString(), units::none() },
    };
}
}
