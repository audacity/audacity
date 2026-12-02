/*
 * Audacity: A Digital Audio Editor
 */
#include "echosettingspecs.h"
#include "echoeffect.h"

#include "../common/measureunits.h"

#include "framework/global/translation.h"

namespace au::effects {
std::vector<SettingSpec<EchoSettings> > EchoSettingSpecs::specs()
{
    return {
        { EchoEffect::Delay,
          //: Label of the Echo effect control that sets the time between the original sound and each echo, in seconds
          muse::qtrc("effects/echo", "Delay time"),
          units::seconds().m_symbol },
        { EchoEffect::Decay,
          //: Label of the Echo effect control that sets how much quieter each echo is than the previous one. A factor, not a time.
          muse::qtrc("effects/echo", "Decay factor"),
          units::none().m_symbol },
    };
}
}
