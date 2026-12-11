/*
* Audacity: A Digital Audio Editor
*/
#include "recordcommandsregister.h"

#include "framework/ui/view/iconcodes.h"
#include "framework/global/types/translatablestring.h"

#include "../recordcommands.h"

using namespace au::record;
using namespace muse;
using namespace muse::rcommand;
using namespace muse::ui;

namespace {
const std::vector<CommandInfo> s_commandInfos = {
    CommandInfo{
        RECORD_START_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Record"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Record"),
        InputSchema(),
        Decoration(IconCode::Code::RECORD_FILL),
        Availability::All
    },
    CommandInfo{
        RECORD_ON_NEW_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Record on new track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Record on new track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        RECORD_SECOND_CHOICE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short.
        //: Records the other way than Record: on a new track, or on the current track when "Record on a new track" is turned on
        TranslatableString("command", "Record (second choice)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description",
                           "Record on a new track, or on the current track when “Record on a new track” is turned on in Preferences"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        RECORD_PAUSE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Pause"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Pause recording"),
        InputSchema(),
        Decoration(IconCode::Code::PAUSE_FILL),
        Availability::All
    },
    CommandInfo{
        RECORD_STOP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Stop"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Stop record"),
        InputSchema(),
        Decoration(IconCode::Code::STOP_FILL),
        Availability::All
    },
    CommandInfo{
        RECORD_LEVEL_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Record level"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set record level"),
        InputSchema(),
        Decoration(IconCode::Code::MICROPHONE),
        Availability::Internal
    },
    CommandInfo{
        RECORD_TOGGLE_MIC_METERING_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Show mic metering"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Show mic metering"),
        InputSchema(),
        Decoration(rcommand::Checkable::Yes),
        Availability::UI
    },
    CommandInfo{
        RECORD_TOGGLE_INPUT_MONITORING_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Turn on input monitoring"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Turn on input monitoring"),
        InputSchema(),
        Decoration(rcommand::Checkable::Yes),
        Availability::UI
    },
    CommandInfo{
        RECORD_LEAD_IN_RECORDING_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Lead-in Recording"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Start lead-in recording"),
        InputSchema(),
        Decoration(IconCode::Code::RECORD_FILL),
        Availability::UI
    },
    CommandInfo{
        RECORD_TIMED_RECORDING_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Timed recording"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set up a timed recording"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        RECORD_TOGGLE_SOUND_ACTIVATED_RECORDING_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Turn on sound activated recording"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Turn on sound activated recording"),
        InputSchema(),
        Decoration(rcommand::Checkable::Yes),
        Availability::UI
    },
    CommandInfo{
        RECORD_SET_SOUND_ACTIVATION_LEVEL_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Set sound activation level…"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set sound activation level"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
};
}

std::string RecordCommandsRegister::moduleName() const
{
    return "record";
}

const std::vector<Command>& RecordCommandsRegister::commandList() const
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

const std::vector<CommandInfo>& RecordCommandsRegister::commandInfoList() const
{
    return s_commandInfos;
}
