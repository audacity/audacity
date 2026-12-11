/*
 * Audacity: A Digital Audio Editor
 */
#include "spectrogramcommandsregister.h"

#include "framework/global/types/translatablestring.h"

#include "../spectrogramcommands.h"

namespace au::spectrogram {
namespace {
using muse::rcommand::Arg;
using muse::rcommand::Availability;
using muse::rcommand::CommandInfo;
using muse::rcommand::DataType;
using muse::rcommand::Decoration;
using muse::rcommand::InputSchema;

const std::vector<CommandInfo> s_commandInfos = {
    CommandInfo{
        TRACK_SPECTROGRAM_SETTINGS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        muse::TranslatableString("command", "Spectrogram settings…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        muse::TranslatableString("command_description", "Spectrogram settings"),
        InputSchema({
                    { TRACK_SPECTROGRAM_SETTINGS_TRACK_ID_PARAM, Arg(DataType::Int, u"Id of the track") },
                }),
        Decoration(),
        Availability::Internal
    },
};
}

std::string SpectrogramCommandsRegister::moduleName() const
{
    return "spectrogram";
}

const std::vector<muse::rcommand::Command>& SpectrogramCommandsRegister::commandList() const
{
    static std::vector<muse::rcommand::Command> commands;
    if (commands.empty()) {
        commands.reserve(s_commandInfos.size());
        for (const auto& info : s_commandInfos) {
            commands.push_back(info.command);
        }
    }
    return commands;
}

const std::vector<CommandInfo>& SpectrogramCommandsRegister::commandInfoList() const
{
    return s_commandInfos;
}
}
