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
        { CompressorEffect::thresholdDb, muse::qtrc("effects", "Threshold"), units::decibels() },
        { CompressorEffect::makeupGainDb, muse::qtrc("effects", "Make-up gain"), units::decibels() },
        { CompressorEffect::kneeWidthDb, muse::qtrc("effects", "Knee width"), units::decibels() },
        { CompressorEffect::compressionRatio, muse::qtrc("effects", "Ratio"), units::none() },
        { CompressorEffect::lookaheadMs, muse::qtrc("effects", "Lookahead"), units::milliseconds() },
        { CompressorEffect::attackMs, muse::qtrc("effects", "Attack"), units::milliseconds() },
        { CompressorEffect::releaseMs, muse::qtrc("effects", "Release"), units::milliseconds() },
        // The view has its own labels for the "show" settings
        { CompressorEffect::showInput, QString(), units::none() },
        { CompressorEffect::showOutput, QString(), units::none() },
        { CompressorEffect::showActual, QString(), units::none() },
        { CompressorEffect::showTarget, QString(), units::none() },
    };
}
}
