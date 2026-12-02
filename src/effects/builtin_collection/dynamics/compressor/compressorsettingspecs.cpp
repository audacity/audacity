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
        { CompressorEffect::thresholdDb, muse::qtrc("effects", "Threshold"), units::decibels().m_symbol },
        { CompressorEffect::makeupGainDb, muse::qtrc("effects", "Make-up gain"), units::decibels().m_symbol },
        { CompressorEffect::kneeWidthDb, muse::qtrc("effects", "Knee width"), units::decibels().m_symbol },
        { CompressorEffect::compressionRatio, muse::qtrc("effects", "Ratio"), units::none().m_symbol },
        { CompressorEffect::lookaheadMs, muse::qtrc("effects", "Lookahead"), units::milliseconds().m_symbol },
        { CompressorEffect::attackMs, muse::qtrc("effects", "Attack"), units::milliseconds().m_symbol },
        { CompressorEffect::releaseMs, muse::qtrc("effects", "Release"), units::milliseconds().m_symbol },
        // The view has its own labels for the "show" settings
        { CompressorEffect::showInput, QString(), units::none().m_symbol },
        { CompressorEffect::showOutput, QString(), units::none().m_symbol },
        { CompressorEffect::showActual, QString(), units::none().m_symbol },
        { CompressorEffect::showTarget, QString(), units::none().m_symbol },
    };
}
}
