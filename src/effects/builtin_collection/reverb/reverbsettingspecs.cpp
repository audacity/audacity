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
          units::percent().m_symbol },
        { ReverbEffect::PreDelay,
          muse::qtrc("effects/reverb", "Pre-delay"),
          units::milliseconds().m_symbol },
        { ReverbEffect::Reverberance,
          muse::qtrc("effects/reverb", "Reverberance"),
          units::percent().m_symbol },
        { ReverbEffect::HfDamping,
          muse::qtrc("effects/reverb", "Damping"),
          units::percent().m_symbol },
        { ReverbEffect::ToneLow,
          muse::qtrc("effects/reverb", "Low tone"),
          units::percent().m_symbol },
        { ReverbEffect::ToneHigh,
          muse::qtrc("effects/reverb", "High tone"),
          units::percent().m_symbol },
        { ReverbEffect::WetGain,
          muse::qtrc("effects/reverb", "Wet gain"),
          units::decibels().m_symbol },
        { ReverbEffect::DryGain,
          muse::qtrc("effects/reverb", "Dry gain"),
          units::decibels().m_symbol },
        { ReverbEffect::StereoWidth,
          muse::qtrc("effects/reverb", "Stereo width"),
          units::percent().m_symbol },
        { ReverbEffect::WetOnly,
          muse::qtrc("effects/reverb", "Wet only"),
          units::none().m_symbol },
    };
}
}
