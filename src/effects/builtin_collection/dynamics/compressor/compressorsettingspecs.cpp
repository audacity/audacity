/*
 * Audacity: A Digital Audio Editor
 */
#include "compressorsettingspecs.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<CompressorSettings> > CompressorSettingSpecs::specs()
{
    return {
        { CompressorEffect::thresholdDb,
          muse::qtrc("effects", "Threshold"),
          //: Abbreviation of decibels, used as a unit suffix
          muse::qtrc("effects", "dB") },
        { CompressorEffect::makeupGainDb, muse::qtrc("effects", "Make-up gain"), muse::qtrc("effects", "dB") },
        { CompressorEffect::kneeWidthDb, muse::qtrc("effects", "Knee width"), muse::qtrc("effects", "dB") },
        { CompressorEffect::compressionRatio, muse::qtrc("effects", "Ratio"), QString() },
        { CompressorEffect::lookaheadMs,
          muse::qtrc("effects", "Lookahead"),
          //: Abbreviation of milliseconds, used as a unit suffix
          muse::qtrc("effects", "ms") },
        { CompressorEffect::attackMs, muse::qtrc("effects", "Attack"), muse::qtrc("effects", "ms") },
        { CompressorEffect::releaseMs, muse::qtrc("effects", "Release"), muse::qtrc("effects", "ms") },
        // The view has its own labels for the "show" settings
        { CompressorEffect::showInput, QString(), QString() },
        { CompressorEffect::showOutput, QString(), QString() },
        { CompressorEffect::showActual, QString(), QString() },
        { CompressorEffect::showTarget, QString(), QString() },
    };
}
}
