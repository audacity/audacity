/*
 * Audacity: A Digital Audio Editor
 */
#include "limitersettingspecs.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<LimiterSettings> > LimiterSettingSpecs::specs()
{
    return {
        { LimiterEffect::thresholdDb, muse::qtrc("effects", "Threshold"), muse::qtrc("effects", "dB") },
        { LimiterEffect::makeupTargetDb, muse::qtrc("effects", "Output"), muse::qtrc("effects", "dB") },
        { LimiterEffect::kneeWidthDb, muse::qtrc("effects", "Knee width"), muse::qtrc("effects", "dB") },
        { LimiterEffect::lookaheadMs, muse::qtrc("effects", "Lookahead"), muse::qtrc("effects", "ms") },
        { LimiterEffect::releaseMs, muse::qtrc("effects", "Release"), muse::qtrc("effects", "ms") },
        // The view has its own labels for the "show" settings
        { LimiterEffect::showInput, QString(), QString() },
        { LimiterEffect::showOutput, QString(), QString() },
        { LimiterEffect::showActual, QString(), QString() },
        { LimiterEffect::showTarget, QString(), QString() },
    };
}
}
