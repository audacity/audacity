/*
 * Audacity: A Digital Audio Editor
 */
#include "reverbsettingspecs.h"

#include "../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<ReverbSettings> > ReverbSettingSpecs::specs()
{
    return {
        { ReverbEffect::RoomSize,
          muse::qtrc("effects/reverb", "Room size"),
          units::percent() },
        { ReverbEffect::PreDelay,
          muse::qtrc("effects/reverb", "Pre-delay"),
          units::milliseconds() },
        { ReverbEffect::Reverberance,
          muse::qtrc("effects/reverb", "Reverberance"),
          units::percent() },
        { ReverbEffect::HfDamping,
          muse::qtrc("effects/reverb", "Damping"),
          units::percent() },
        { ReverbEffect::ToneLow,
          muse::qtrc("effects/reverb", "Low tone"),
          units::percent() },
        { ReverbEffect::ToneHigh,
          muse::qtrc("effects/reverb", "High tone"),
          units::percent() },
        { ReverbEffect::WetGain,
          muse::qtrc("effects/reverb", "Wet gain"),
          units::decibels() },
        { ReverbEffect::DryGain,
          muse::qtrc("effects/reverb", "Dry gain"),
          units::decibels() },
        { ReverbEffect::StereoWidth,
          muse::qtrc("effects/reverb", "Stereo width"),
          units::percent() },
        { ReverbEffect::WetOnly,
          muse::qtrc("effects/reverb", "Wet only"),
          units::none() },
    };
}
}
