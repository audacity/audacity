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
          //: Label of the Reverb effect knob that sets the size of the simulated room, in percent
          muse::qtrc("effects/reverb", "Room size"),
          units::percent() },
        { ReverbEffect::PreDelay,
          //: Label of the Reverb effect knob that sets the time before the reverberation starts, in milliseconds
          muse::qtrc("effects/reverb", "Pre-delay"),
          units::milliseconds() },
        { ReverbEffect::Reverberance,
          //: Label of the Reverb effect knob that sets how long the reverberation lasts, in percent
          muse::qtrc("effects/reverb", "Reverberance"),
          units::percent() },
        { ReverbEffect::HfDamping,
          //: Label of the Reverb effect knob that sets how quickly the high frequencies of the reverberation fade out, in percent
          muse::qtrc("effects/reverb", "Damping"),
          units::percent() },
        { ReverbEffect::ToneLow,
          //: Label of the Reverb effect knob that sets how much of the low frequencies the reverberation keeps, in percent
          muse::qtrc("effects/reverb", "Low tone"),
          units::percent() },
        { ReverbEffect::ToneHigh,
          //: Label of the Reverb effect knob that sets how much of the high frequencies the reverberation keeps, in percent
          muse::qtrc("effects/reverb", "High tone"),
          units::percent() },
        { ReverbEffect::WetGain,
          //: Label of the Reverb effect knob that sets the volume of the reverberation (the "wet" sound), in decibels
          muse::qtrc("effects/reverb", "Wet gain"),
          units::decibels() },
        { ReverbEffect::DryGain,
          //: Label of the Reverb effect knob that sets the volume of the original sound (the "dry" sound), in decibels
          muse::qtrc("effects/reverb", "Dry gain"),
          units::decibels() },
        { ReverbEffect::StereoWidth,
          //: Label of the Reverb effect knob that sets how wide the reverberation sounds in stereo, in percent
          muse::qtrc("effects/reverb", "Stereo width"),
          units::percent() },
        { ReverbEffect::WetOnly,
          //: Label of the Reverb effect checkbox that outputs only the reverberation, without the original sound
          muse::qtrc("effects/reverb", "Wet only"),
          units::none() },
    };
}
}
