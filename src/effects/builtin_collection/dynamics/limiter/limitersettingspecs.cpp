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
        { LimiterEffect::thresholdDb, muse::qtrc("effects", "Threshold"), units::decibels().m_symbol },
        { LimiterEffect::makeupTargetDb, muse::qtrc("effects", "Output"), units::decibels().m_symbol },
        { LimiterEffect::kneeWidthDb, muse::qtrc("effects", "Knee width"), units::decibels().m_symbol },
        { LimiterEffect::lookaheadMs, muse::qtrc("effects", "Lookahead"), units::milliseconds().m_symbol },
        { LimiterEffect::releaseMs, muse::qtrc("effects", "Release"), units::milliseconds().m_symbol },
        // The view has its own labels for the "show" settings
        { LimiterEffect::showInput, QString(), units::none().m_symbol },
        { LimiterEffect::showOutput, QString(), units::none().m_symbol },
        { LimiterEffect::showActual, QString(), units::none().m_symbol },
        { LimiterEffect::showTarget, QString(), units::none().m_symbol },
    };
}
}
