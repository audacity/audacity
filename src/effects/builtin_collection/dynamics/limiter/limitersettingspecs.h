/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../../common/settingspecmodel.h"
#include "limitereffect.h"

#include <vector>

namespace au::effects {
struct LimiterSettingSpecs
{
    using Settings = LimiterSettings;

    static std::vector<SettingSpec<Settings> > specs();
};
}
