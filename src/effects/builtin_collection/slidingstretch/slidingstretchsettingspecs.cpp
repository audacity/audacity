/*
 * Audacity: A Digital Audio Editor
 */
#include "slidingstretchsettingspecs.h"

#include "../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<SlidingStretchEffectParams> > SlidingStretchSettingSpecs::specs()
{
    return {
        { SlidingStretchEffect::RatePercentStart, muse::qtrc("effects", "Initial tempo change"), units::percent().m_symbol },
        { SlidingStretchEffect::RatePercentEnd, muse::qtrc("effects", "Final tempo change"), units::percent().m_symbol },
        { SlidingStretchEffect::HalfStepsStart, muse::qtrc("effects", "Initial pitch shift"), units::semitones().m_symbol },
        { SlidingStretchEffect::HalfStepsEnd, muse::qtrc("effects", "Final pitch shift"), units::semitones().m_symbol },
        { SlidingStretchEffect::PitchPercentStart, muse::qtrc("effects", "Initial pitch shift"), units::percent().m_symbol },
        { SlidingStretchEffect::PitchPercentEnd, muse::qtrc("effects", "Final pitch shift"), units::percent().m_symbol },
    };
}
}
