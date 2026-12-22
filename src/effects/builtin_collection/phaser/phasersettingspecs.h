/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../common/settingspecmodel.h"
#include "au3-builtin-effects/PhaserBase.h"

#include <vector>

namespace au::effects {
struct PhaserSettingSpecs
{
    using Settings = EffectPhaserSettings;

    static std::vector<SettingSpec<Settings> > specs();
};
}
