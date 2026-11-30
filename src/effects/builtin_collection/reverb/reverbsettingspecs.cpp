/*
 * Audacity: A Digital Audio Editor
 */
#include "reverbsettingspecs.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<ReverbSettings> > ReverbSettingSpecs::specs()
{
    return {
        { ReverbEffect::RoomSize,
          muse::qtrc("effects/reverb", "Room size"),
          //: Percent sign, used as a unit suffix
          muse::qtrc("global", "%") },
        { ReverbEffect::PreDelay,
          muse::qtrc("effects/reverb", "Pre-delay"),
          muse::qtrc("effects/reverb", "ms") },
        { ReverbEffect::Reverberance,
          muse::qtrc("effects/reverb", "Reverberance"),
          muse::qtrc("global", "%") },
        { ReverbEffect::HfDamping,
          muse::qtrc("effects/reverb", "Damping"),
          muse::qtrc("global", "%") },
        { ReverbEffect::ToneLow,
          muse::qtrc("effects/reverb", "Low tone"),
          muse::qtrc("global", "%") },
        { ReverbEffect::ToneHigh,
          muse::qtrc("effects/reverb", "High tone"),
          muse::qtrc("global", "%") },
        { ReverbEffect::WetGain,
          muse::qtrc("effects/reverb", "Wet gain"),
          muse::qtrc("global", "dB") },
        { ReverbEffect::DryGain,
          muse::qtrc("effects/reverb", "Dry gain"),
          muse::qtrc("global", "dB") },
        { ReverbEffect::StereoWidth,
          muse::qtrc("effects/reverb", "Stereo width"),
          muse::qtrc("global", "%") },
        { ReverbEffect::WetOnly,
          muse::qtrc("effects/reverb", "Wet only"),
          QString() },
    };
}
}
