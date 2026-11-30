/*
 * Audacity: A Digital Audio Editor
 */
#include "slidingstretchsettingspecs.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<SlidingStretchEffectParams> > SlidingStretchSettingSpecs::specs()
{
    return {
        { SlidingStretchEffect::RatePercentStart, muse::qtrc("effects", "Initial tempo change"), QString { "%" } },
        { SlidingStretchEffect::RatePercentEnd, muse::qtrc("effects", "Final tempo change"), QString { "%" } },
        { SlidingStretchEffect::HalfStepsStart, muse::qtrc("effects", "Initial pitch shift"), muse::qtrc("effects", "semitones") },
        { SlidingStretchEffect::HalfStepsEnd, muse::qtrc("effects", "Final pitch shift"), muse::qtrc("effects", "semitones") },
        { SlidingStretchEffect::PitchPercentStart, muse::qtrc("effects", "Initial pitch shift"), QString { "%" } },
        { SlidingStretchEffect::PitchPercentEnd, muse::qtrc("effects", "Final pitch shift"), QString { "%" } },
    };
}
}
