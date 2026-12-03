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
        { SlidingStretchEffect::RatePercentStart,
          //: Title of the Sliding stretch effect card that sets the tempo change at the start of the selection, in percent
          muse::qtrc("effects/slidingstretch", "Initial tempo change"),
          units::percent() },
        { SlidingStretchEffect::RatePercentEnd,
          //: Title of the Sliding stretch effect card that sets the tempo change at the end of the selection, in percent
          muse::qtrc("effects/slidingstretch", "Final tempo change"),
          units::percent() },
        { SlidingStretchEffect::HalfStepsStart,
          //: Title of the Sliding stretch effect card that sets the pitch shift at the start of the selection
          muse::qtrc("effects/slidingstretch", "Initial pitch shift"),
          units::semitones() },
        { SlidingStretchEffect::HalfStepsEnd,
          //: Title of the Sliding stretch effect card that sets the pitch shift at the end of the selection
          muse::qtrc("effects/slidingstretch", "Final pitch shift"),
          units::semitones() },
        { SlidingStretchEffect::PitchPercentStart,
          //: Title of the Sliding stretch effect card that sets the pitch shift at the start of the selection
          muse::qtrc("effects/slidingstretch", "Initial pitch shift"),
          units::percent() },
        { SlidingStretchEffect::PitchPercentEnd,
          //: Title of the Sliding stretch effect card that sets the pitch shift at the end of the selection
          muse::qtrc("effects/slidingstretch", "Final pitch shift"),
          units::percent() },
    };
}
}
