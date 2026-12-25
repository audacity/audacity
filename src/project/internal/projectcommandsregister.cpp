/*
* Audacity: A Digital Audio Editor
*/
#include "projectcommandsregister.h"

#include "framework/ui/view/iconcodes.h"
#include "framework/global/types/translatablestring.h"

#include "../projectcommands.h"

using namespace au::project;
using namespace muse;
using namespace muse::rcommand;
using namespace muse::ui;

namespace {
const std::vector<CommandInfo> commandInfos = {
    CommandInfo{
        PROJECT_NEW_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&New…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "New project"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PROJECT_OPEN_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Open…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Open project or file"),
        InputSchema({
                { PROJECT_URL_PARAM, Arg(DataType::String, "URL of the project or media file to open; asks for a file when omitted",
                                         Presence::Optional) },
                { PROJECT_DISPLAY_NAME_PARAM, Arg(DataType::String, "Display name override for the opened project", Presence::Optional) },
            }),
        Decoration(),
        Availability::UI | Availability::MCP
    },
    makeCommandInfo<OpenFileCommand>(),
    CommandInfo{
        PROJECT_OPEN_CLOUD_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Open"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Open cloud project"),
        InputSchema({
                { PROJECT_ID_PARAM, Arg(DataType::String, u"Cloud project id") },
                { PROJECT_SNAPSHOT_ID_PARAM, Arg(DataType::String, u"Cloud project snapshot id") },
            }),
        Decoration(),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        PROJECT_CLEAR_RECENT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Clear recent files"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Clear recent files"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PROJECT_IMPORT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Import…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Import files"),
        InputSchema({
                { PROJECT_FILES_PARAM,
                  Arg(DataType::List, "Paths of the media files to import; asks for files when omitted", Presence::Optional) },
            }),
        Decoration(),
        Availability::UI | Availability::MCP
    },
    CommandInfo{
        PROJECT_IMPORT_MIDI_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Import MIDI…"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Import MIDI files"),
        InputSchema({
                { PROJECT_FILES_PARAM,
                  Arg(DataType::List, "Paths of the MIDI files to import; asks for files when omitted", Presence::Optional) },
            }),
        Decoration(),
        Availability::UI
    },
    makeCommandInfo<ImportFileCommand>(),
    CommandInfo{
        PROJECT_IMPORT_STARTUP_MEDIA_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Import startup media"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Import media files into a new project"),
        InputSchema({
                { PROJECT_FILES_PARAM, Arg(DataType::List, u"Paths of the media files to import") },
                { PROJECT_REMOVE_AFTER_IMPORT_PARAM, Arg(DataType::Bool, u"Remove the files after importing them") },
            }),
        Decoration(),
        Availability::Internal
    },
    CommandInfo{
        PROJECT_SAVE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Save"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Save"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PROJECT_SAVE_AS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Save &as…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Save project as"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PROJECT_SAVE_TO_CLOUD_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Save to clo&ud…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Save project to cloud"),
        InputSchema(),
        Decoration(IconCode::Code::CLOUD_FILE),
        Availability::UI
    },
    CommandInfo{
        PROJECT_CLOSE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Close project"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Close project"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PROJECT_SHARE_AUDIO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Share audio"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Share audio"),
        InputSchema(),
        Decoration(IconCode::Code::SHARE_AUDIO),
        Availability::UI
    },
    CommandInfo{
        PROJECT_OPEN_CLOUD_AUDIO_FILE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Open"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Open cloud audio file"),
        InputSchema({
                { PROJECT_AUDIO_ID_PARAM, Arg(DataType::String, u"Cloud audio file id") },
            }),
        Decoration(),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        PROJECT_UPDATE_CLOUD_AUDIO_PREVIEW_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Update cloud audio preview"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Update cloud audio preview"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PROJECT_UPDATE_CLOUD_AUDIO_PREVIEW_FOR_PROJECT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Update audio preview"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Update audio preview"),
        InputSchema({
                { PROJECT_ID_PARAM, Arg(DataType::String, u"Cloud project id") },
            }),
        Decoration(),
        Availability::Internal
    },
    CommandInfo{
        PROJECT_EXPORT_AUDIO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Export audio…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Export audio"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PROJECT_EXPORT_LABELS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Export labels"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Export labels"),
        InputSchema({
                { PROJECT_TRACK_ID_PARAM, Arg(DataType::Int, u"Label track id; exports all label tracks when omitted") },
            }),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PROJECT_EXPORT_MIDI_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Export MIDI…"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Export MIDI"),
        InputSchema({
                { PROJECT_TRACK_ID_PARAM,
                  Arg(DataType::Int, "MIDI track id; exports the selected or first MIDI track when omitted", Presence::Optional) },
            }),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PROJECT_OPEN_METADATA_DIALOG_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Show metadata editor"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Show metadata editor"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PROJECT_OPEN_CUSTOM_FFMPEG_OPTIONS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Custom FFmpeg options"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Open the custom FFmpeg export options"),
        InputSchema(),
        Decoration(),
        Availability::Internal
    },
    CommandInfo{
        PROJECT_OPEN_CUSTOM_MAPPING_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Custom channel mapping"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Open the custom export channel mapping"),
        InputSchema(),
        Decoration(),
        Availability::Internal
    },
};
}

std::string ProjectCommandsRegister::moduleName() const
{
    return "project";
}

const std::vector<Command>& ProjectCommandsRegister::commandList() const
{
    static std::vector<Command> commands;
    if (commands.empty()) {
        commands.reserve(commandInfos.size());
        for (const auto& info : commandInfos) {
            commands.push_back(info.command);
        }
    }
    return commands;
}

const std::vector<CommandInfo>& ProjectCommandsRegister::commandInfoList() const
{
    return commandInfos;
}
