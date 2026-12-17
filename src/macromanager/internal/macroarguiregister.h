/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <unordered_map>

#include "macromanager/imacroarguiregister.h"

namespace au::macromanager {
class MacroArgUiRegister : public IMacroArgUiRegister
{
public:
    void reg(const muse::rcommand::Command& command, const CommandUi& ui) override;
    std::optional<ArgUi> argUi(const muse::rcommand::Command& command, const std::string& argKey) const override;

private:
    std::unordered_map<muse::rcommand::Command, CommandUi> m_commands;
};
}
