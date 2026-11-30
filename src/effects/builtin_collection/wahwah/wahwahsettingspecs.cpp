/*
 * Audacity: A Digital Audio Editor
 */
#include "wahwahsettingspecs.h"
#include "wahwaheffect.h"

#include "../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<EffectWahwahSettings> > WahWahSettingSpecs::specs()
{
    return {
        { WahWahEffect::Freq,
          //: Label of the Wahwah effect knob that sets the speed of the low-frequency oscillator (LFO), in hertz
          muse::qtrc("effects/wahwah", "LFO frequency"),
          units::hertz().m_symbol },
        { WahWahEffect::Phase,
          //: Label of the Wahwah effect knob that sets the start position of the low-frequency oscillator (LFO) cycle, in degrees
          muse::qtrc("effects/wahwah", "LFO start phase"),
          units::degrees().m_symbol },
        { WahWahEffect::Depth,
          //: Label of the Wahwah effect knob that sets how far the filter frequency moves, in percent
          muse::qtrc("effects/wahwah", "Depth"),
          units::percent().m_symbol },
        { WahWahEffect::Res,
          //: Label of the Wahwah effect knob that sets how sharp the filter peak is. Higher values give a stronger "wah" sound.
          muse::qtrc("effects/wahwah", "Resonance"),
          units::none().m_symbol },
        { WahWahEffect::FreqOfs,
          //: Label of the Wahwah effect knob that moves the whole filter sweep up or down in frequency, in percent
          muse::qtrc("effects/wahwah", "Wah frequency offset"),
          units::percent().m_symbol },
        { WahWahEffect::OutGain,
          //: Label of the Wahwah effect knob that sets the volume of the result, in decibels
          muse::qtrc("effects/wahwah", "Output gain"),
          units::decibels().m_symbol },
    };
}
}
