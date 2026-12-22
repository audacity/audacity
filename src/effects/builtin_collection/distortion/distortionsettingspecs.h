/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../common/settingspecmodel.h"
#include "au3-builtin-effects/DistortionBase.h"

#include <vector>

namespace au::effects {
struct DistortionSettingSpecs
{
    using Settings = EffectDistortionSettings;

    //! Only the settings that the given table type uses, with the labels of that type
    static std::vector<SettingSpec<Settings> > specs(int tableType);
};
}
