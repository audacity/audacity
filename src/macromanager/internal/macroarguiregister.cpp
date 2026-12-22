/*
* Audacity: A Digital Audio Editor
*/
#include "macroarguiregister.h"

using namespace au::macromanager;

void MacroArgUiRegister::reg(const muse::rcommand::Command& command, const CommandUi& ui)
{
    m_commands.insert_or_assign(command, ui);
}

std::optional<ArgUi> MacroArgUiRegister::argUi(const muse::rcommand::Command& command, const std::string& argKey) const
{
    const auto commandIt = m_commands.find(command);
    if (commandIt == m_commands.end()) {
        return std::nullopt;
    }

    const auto argIt = commandIt->second.args.find(argKey);
    if (argIt == commandIt->second.args.end()) {
        return std::nullopt;
    }

    return argIt->second;
}
