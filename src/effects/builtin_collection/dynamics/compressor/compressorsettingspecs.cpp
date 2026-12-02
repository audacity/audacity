/*
 * Audacity: A Digital Audio Editor
 */
#include "compressorsettingspecs.h"

#include "../../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<CompressorSettings> > CompressorSettingSpecs::specs()
{
    return {
        { CompressorEffect::thresholdDb,
          //: Label of the Compressor and Limiter effect knob that sets the level above which the effect turns the volume down, in decibels
          muse::qtrc("effects", "Threshold"),
          units::decibels() },
        { CompressorEffect::makeupGainDb,
          //: Label of the Compressor effect knob that sets the gain added after the compression, to make up for the lost volume, in decibels
          muse::qtrc("effects", "Make-up gain"),
          units::decibels() },
        { CompressorEffect::kneeWidthDb,
          //: Label of the Compressor and Limiter effect knob that sets how gradually the effect sets in around the threshold, in decibels
          muse::qtrc("effects", "Knee width"),
          units::decibels() },
        { CompressorEffect::compressionRatio,
          //: Label of the Compressor effect knob that sets how strongly the level above the threshold is reduced. 4 means 4:1.
          muse::qtrc("effects", "Ratio"),
          units::none() },
        { CompressorEffect::lookaheadMs,
          //: Label of the Compressor and Limiter effect knob that sets how far ahead the effect reads the sound, so that it can react before a peak, in milliseconds
          muse::qtrc("effects", "Lookahead"),
          units::milliseconds() },
        { CompressorEffect::attackMs,
          //: Label of the Compressor effect knob that sets how quickly the compression starts once the level passes the threshold, in milliseconds
          muse::qtrc("effects", "Attack"),
          units::milliseconds() },
        { CompressorEffect::releaseMs,
          //: Label of the Compressor and Limiter effect knob that sets how quickly the effect stops acting once the level falls back below the threshold, in milliseconds
          muse::qtrc("effects", "Release"),
          units::milliseconds() },
        { CompressorEffect::showInput,
          //: Label of the Compressor and Limiter effect checkbox that shows the input level in the graph
          muse::qtrc("effects/compressor", "Input"),
          units::none() },
        { CompressorEffect::showOutput,
          //: Label of the Compressor and Limiter effect checkbox that shows the output level in the graph
          muse::qtrc("effects/compressor", "Output"),
          units::none() },
        { CompressorEffect::showActual,
          //: Label of the Compressor and Limiter effect checkbox that shows the amount of compression in the graph
          muse::qtrc("effects/compressor", "Compression"),
          units::none() },
        // No view shows this setting
        { CompressorEffect::showTarget, QString(), units::none() },
    };
}
}
