/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <optional>
#include <string>

#include "framework/global/modularity/imoduleinterface.h"
#include "framework/rcommand/commandtypes.h"

#include "macromanagertypes.h"

namespace au::macromanager {
class IMacroArgUiRegister : MODULE_CONTEXT_INTERFACE
{
    INTERFACE_ID(IMacroArgUiRegister)

public:
    virtual ~IMacroArgUiRegister() = default;

    virtual void reg(const muse::rcommand::Command& command, const CommandUi& ui) = 0;
    virtual std::optional<ArgUi> argUi(const muse::rcommand::Command& command, const std::string& argKey) const = 0;
};
}
