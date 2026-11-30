/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../common/settingspecmodel.h"
#include "au3-builtin-effects/EchoBase.h"

#include <vector>

namespace au::effects {
struct EchoSettingSpecs
{
    using Settings = EchoSettings;

    static std::vector<SettingSpec<Settings> > specs();
};
}
