/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../common/settingspecmodel.h"
#include "au3-builtin-effects/WahWahBase.h"

#include <vector>

namespace au::effects {
struct WahWahSettingSpecs
{
    using Settings = EffectWahwahSettings;

    static std::vector<SettingSpec<Settings> > specs();
};
}
