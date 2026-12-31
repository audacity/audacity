/*
* Audacity: A Digital Audio Editor
*/
#include "playbackcommandsregister.h"

#include "framework/ui/view/iconcodes.h"
#include "framework/global/types/translatablestring.h"

#include "../playbackcommands.h"

using namespace au::playback;
using namespace muse;
using namespace muse::rcommand;
using namespace muse::ui;

namespace {
const std::vector<CommandInfo> s_commandInfos = {
    CommandInfo{
        PLAYBACK_TOGGLE_PLAY_PAUSE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Play/Pause"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play/Pause"),
        InputSchema(),
        Decoration(IconCode::Code::PLAY_FILL),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_TOGGLE_PLAY_STOP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Play/Stop"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play/Stop"),
        InputSchema(),
        Decoration(IconCode::Code::PLAY_FILL),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_TOGGLE_PLAY_STOP_AND_SET_CURSOR_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Play/Stop and set cursor"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play/Stop and set cursor"),
        InputSchema(),
        Decoration(IconCode::Code::PLAY_FILL),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_PLAY_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Play selection"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play selection"),
        InputSchema(),
        Decoration(IconCode::Code::PLAY_FILL),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_PLAY_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Play tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play the given tracks"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_PAUSE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Pause"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Pause playback"),
        InputSchema(),
        Decoration(IconCode::Code::PAUSE_FILL),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_STOP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Stop"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Stop playback"),
        InputSchema(),
        Decoration(IconCode::Code::STOP_FILL),
        Availability::All
    },
    makeCommandInfo<PlayFromStartCommand>(),
    CommandInfo{
        PLAYBACK_REWIND_START_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Rewind to start"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Rewind to start"),
        InputSchema(),
        Decoration(IconCode::Code::REWIND_START_FILL),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_REWIND_END_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Rewind to end"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Rewind to end"),
        InputSchema(),
        Decoration(IconCode::Code::REWIND_END_FILL),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_SEEK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Seek"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Seek to a given time"),
        InputSchema({
                { PLAYBACK_SEEK_TIME_PARAM, Arg(DataType::Float,
                                                //: Command param label: shown next to the field in the command params dialog
                                                TranslatableString("command_param", "Time"),
                                                TranslatableString::untranslatable("Time in seconds")) },
                { PLAYBACK_SEEK_TRIGGER_PLAY_PARAM, Arg(DataType::Bool, u"Start playback from the new position") },
            }),
        Decoration(),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        PLAYBACK_CHANGE_PLAY_REGION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change play region"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change the playback region"),
        InputSchema({
                { PLAYBACK_CHANGE_PLAY_REGION_START_PARAM, Arg(DataType::Float, u"Region start in seconds") },
                { PLAYBACK_CHANGE_PLAY_REGION_END_PARAM, Arg(DataType::Float, u"Region end in seconds") },
            }),
        Decoration(),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        PLAYBACK_CHANGE_AUDIO_API_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change audio host"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change audio host"),
        InputSchema({
                { PLAYBACK_CHANGE_AUDIO_API_INDEX_PARAM, Arg(DataType::Int, u"Index in the list of available audio hosts") },
            }),
        Decoration(rcommand::Checkable::Yes),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        PLAYBACK_CHANGE_PLAYBACK_DEVICE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change playback device"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change playback device"),
        InputSchema({
                { PLAYBACK_CHANGE_PLAYBACK_DEVICE_INDEX_PARAM, Arg(DataType::Int, u"Index in the list of available output devices") },
                { PLAYBACK_CHANGE_PLAYBACK_DEVICE_IS_DEFAULT_PARAM, Arg(DataType::Bool, u"Use the system default device") },
            }),
        Decoration(rcommand::Checkable::Yes),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        PLAYBACK_CHANGE_RECORDING_DEVICE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change recording device"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change recording device"),
        InputSchema({
                { PLAYBACK_CHANGE_RECORDING_DEVICE_INDEX_PARAM, Arg(DataType::Int, u"Index in the list of available input devices") },
                { PLAYBACK_CHANGE_RECORDING_DEVICE_IS_DEFAULT_PARAM, Arg(DataType::Bool, u"Use the system default device") },
            }),
        Decoration(rcommand::Checkable::Yes),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        PLAYBACK_CHANGE_INPUT_CHANNELS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change input channels"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change input channels"),
        InputSchema({
                { PLAYBACK_CHANGE_INPUT_CHANNELS_INDEX_PARAM, Arg(DataType::Int, u"Number of input channels") },
            }),
        Decoration(rcommand::Checkable::Yes),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        PLAYBACK_RESCAN_DEVICES_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Rescan audio devices"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Rescan audio devices"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_TOGGLE_PLAY_REPEATS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Play repeats"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play repeats"),
        InputSchema(),
        Decoration(IconCode::Code::PLAY_REPEATS, rcommand::Checkable::Yes),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_TOGGLE_AUTOMATIC_PAN_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Pan automatically"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Pan automatically during playback"),
        InputSchema(),
        Decoration(IconCode::Code::PAN_SCORE, rcommand::Checkable::Yes),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_TOGGLE_LOOP_REGION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Loop playback"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Toggle ‘Loop playback’"),
        InputSchema(),
        Decoration(IconCode::Code::LOOP, rcommand::Checkable::Yes),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_CLEAR_LOOP_REGION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Clear loop region"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Clear loop region"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_SET_LOOP_REGION_TO_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Set loop region to selection"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set loop region to selection"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_SET_SELECTION_TO_LOOP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Set selection to loop"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set selection to loop"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_SET_LOOP_REGION_IN_OUT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Set loop region in out"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set loop region in out"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_TOGGLE_SELECTION_FOLLOWS_LOOP_REGION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Creating a loop also selects audio"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Creating a loop also selects audio"),
        InputSchema(),
        Decoration(rcommand::Checkable::Yes),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_TOGGLE_SELECTION_PLAYHEAD_LOCK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Toggle selection playhead lock"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description",
                           "When on, the cursor follows the playhead, so playback resumes from where it last stopped"),
        InputSchema(),
        Decoration(IconCode::Code::PLAYHEAD, rcommand::Checkable::Yes),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_TOGGLE_MUTE_FOCUSED_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Mute/unmute focused track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Mute/unmute focused track"),
        InputSchema(),
        Decoration(IconCode::Code::MUTE),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_TOGGLE_SOLO_FOCUSED_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Solo/unsolo focused track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Solo/unsolo focused track"),
        InputSchema(),
        Decoration(IconCode::Code::SOLO),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_MUTE_ALL_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Mute all tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Mute all tracks"),
        InputSchema(),
        Decoration(IconCode::Code::MUTE),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_UNMUTE_ALL_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Unmute all tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Unmute all tracks"),
        InputSchema(),
        Decoration(IconCode::Code::MUTE),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_MUTE_SELECTED_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Mute selected tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Mute selected tracks"),
        InputSchema(),
        Decoration(IconCode::Code::MUTE),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_UNMUTE_SELECTED_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Unmute selected tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Unmute selected tracks"),
        InputSchema(),
        Decoration(IconCode::Code::MUTE),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_SOLO_SELECTED_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Solo selected tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Solo selected tracks"),
        InputSchema(),
        Decoration(IconCode::Code::SOLO),
        Availability::All
    },
    CommandInfo{
        PLAYBACK_UNSOLO_SELECTED_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Unsolo selected tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Unsolo selected tracks"),
        InputSchema(),
        Decoration(IconCode::Code::SOLO),
        Availability::All
    },
    makeCommandInfo<SetSelectedTracksVolumeCommand>(),
    makeCommandInfo<SetSelectedTracksPanCommand>(),
    makeCommandInfo<PanSelectedTracksLeftCommand>(),
    makeCommandInfo<PanSelectedTracksCenterCommand>(),
    makeCommandInfo<PanSelectedTracksRightCommand>(),
    CommandInfo{
        PLAYBACK_LEVEL_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Playback level"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set playback level"),
        InputSchema(),
        Decoration(IconCode::Code::AUDIO),
        Availability::Internal
    },
    CommandInfo{
        PLAYBACK_METRONOME_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Metronome"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Toggle metronome playback"),
        InputSchema(),
        Decoration(IconCode::Code::METRONOME, rcommand::Checkable::Yes),
        Availability::Internal
    },
    CommandInfo{
        PLAYBACK_TIME_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Timecode"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set playback time"),
        InputSchema(),
        Decoration(IconCode::Code::CLOCK),
        Availability::Internal
    },
    CommandInfo{
        PLAYBACK_INCREASE_SPEED_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Increase playback speed"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play at the next faster speed"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_DECREASE_SPEED_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Decrease playback speed"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Play at the next slower speed"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_TOGGLE_NORMAL_SPEED_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Toggle normal playback speed"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Switch between the normal speed and the last speed that was set"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        PLAYBACK_BPM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Tempo"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set playback tempo"),
        InputSchema(),
        Decoration(IconCode::Code::BPM),
        Availability::Internal
    },
    CommandInfo{
        PLAYBACK_SPEED_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Speed"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set playback speed"),
        InputSchema(),
        Decoration(),
        Availability::Internal
    },
    CommandInfo{
        PLAYBACK_TIME_SIGNATURE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Time signature"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set playback time signature"),
        InputSchema(),
        Decoration(IconCode::Code::TIME_SIGNATURE),
        Availability::Internal
    },
};
}

std::string PlaybackCommandsRegister::moduleName() const
{
    return "playback";
}

const std::vector<Command>& PlaybackCommandsRegister::commandList() const
{
    static std::vector<Command> commands;
    if (commands.empty()) {
        commands.reserve(s_commandInfos.size());
        for (const auto& info : s_commandInfos) {
            commands.push_back(info.command);
        }
    }
    return commands;
}

const std::vector<CommandInfo>& PlaybackCommandsRegister::commandInfoList() const
{
    return s_commandInfos;
}
