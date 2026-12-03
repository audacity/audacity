/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../common/settingspecmodel.h"
#include "slidingstretcheffect.h"

#include <vector>

namespace au::effects {
struct SlidingStretchSettingSpecs
{
    using Settings = SlidingStretchEffectParams;

    static std::vector<SettingSpec<Settings> > specs();
};
}
