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
        { LimiterEffect::thresholdDb, muse::qtrc("effects", "Threshold"), units::decibels() },
        { LimiterEffect::makeupTargetDb, muse::qtrc("effects", "Output"), units::decibels() },
        { LimiterEffect::kneeWidthDb, muse::qtrc("effects", "Knee width"), units::decibels() },
        { LimiterEffect::lookaheadMs, muse::qtrc("effects", "Lookahead"), units::milliseconds() },
        { LimiterEffect::releaseMs, muse::qtrc("effects", "Release"), units::milliseconds() },
        // The view has its own labels for the "show" settings
        { LimiterEffect::showInput, QString(), units::none() },
        { LimiterEffect::showOutput, QString(), units::none() },
        { LimiterEffect::showActual, QString(), units::none() },
        { LimiterEffect::showTarget, QString(), units::none() },
    };
}
}
