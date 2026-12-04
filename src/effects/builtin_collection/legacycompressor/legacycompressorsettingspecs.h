/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../common/settingspecmodel.h"
#include "au3-builtin-effects/LegacyCompressorBase.h"

#include <vector>

namespace au::effects {
struct LegacyCompressorSettingSpecs
{
    using Settings = LegacyCompressorSettings;

    static std::vector<SettingSpec<Settings> > specs();
};
}
