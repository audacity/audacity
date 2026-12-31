/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "framework/rcommand/commandtypes.h"
#include "framework/rcommand/typedcommand.h"

namespace au::playback {
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_PLAY_PAUSE_COMMAND("command://playback/toggle-play-pause");
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_PLAY_STOP_COMMAND("command://playback/toggle-play-stop");
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_PLAY_STOP_AND_SET_CURSOR_COMMAND(
    "command://playback/toggle-play-stop-and-set-cursor");
inline static const muse::rcommand::Command PLAYBACK_PLAY_SELECTION_COMMAND("command://playback/play-selection");
inline static const muse::rcommand::Command PLAYBACK_PLAY_TRACKS_COMMAND("command://playback/play-tracks");
inline static const muse::rcommand::Command PLAYBACK_PAUSE_COMMAND("command://playback/pause");
inline static const muse::rcommand::Command PLAYBACK_STOP_COMMAND("command://playback/stop");
inline static const muse::rcommand::Command PLAYBACK_REWIND_START_COMMAND("command://playback/rewind-start");
inline static const muse::rcommand::Command PLAYBACK_REWIND_END_COMMAND("command://playback/rewind-end");
inline static const muse::rcommand::Command PLAYBACK_SEEK_COMMAND("command://playback/seek");
inline static const std::string PLAYBACK_SEEK_TIME_PARAM("seekTime");
inline static const std::string PLAYBACK_SEEK_TRIGGER_PLAY_PARAM("triggerPlay");
inline static const muse::rcommand::Command PLAYBACK_CHANGE_PLAY_REGION_COMMAND("command://playback/play-region-change");
inline static const std::string PLAYBACK_CHANGE_PLAY_REGION_START_PARAM("start");
inline static const std::string PLAYBACK_CHANGE_PLAY_REGION_END_PARAM("end");

inline static const muse::rcommand::Command PLAYBACK_CHANGE_AUDIO_API_COMMAND("command://playback/change-api");
inline static const std::string PLAYBACK_CHANGE_AUDIO_API_INDEX_PARAM("api_index");
inline static const muse::rcommand::Command PLAYBACK_CHANGE_PLAYBACK_DEVICE_COMMAND("command://playback/change-playback-device");
inline static const std::string PLAYBACK_CHANGE_PLAYBACK_DEVICE_INDEX_PARAM("device_index");
inline static const std::string PLAYBACK_CHANGE_PLAYBACK_DEVICE_IS_DEFAULT_PARAM("is_default_device");
inline static const muse::rcommand::Command PLAYBACK_CHANGE_RECORDING_DEVICE_COMMAND("command://playback/change-recording-device");
inline static const std::string PLAYBACK_CHANGE_RECORDING_DEVICE_INDEX_PARAM("device_index");
inline static const std::string PLAYBACK_CHANGE_RECORDING_DEVICE_IS_DEFAULT_PARAM("is_default_device");
inline static const muse::rcommand::Command PLAYBACK_CHANGE_INPUT_CHANNELS_COMMAND("command://playback/change-input-channels");
inline static const std::string PLAYBACK_CHANGE_INPUT_CHANNELS_INDEX_PARAM("input-channels_index");
inline static const muse::rcommand::Command PLAYBACK_RESCAN_DEVICES_COMMAND("command://playback/rescan-devices");

inline static const muse::rcommand::Command PLAYBACK_TOGGLE_PLAY_REPEATS_COMMAND("command://playback/toggle-play-repeats");
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_AUTOMATIC_PAN_COMMAND("command://playback/toggle-automatic-pan");

inline static const muse::rcommand::Command PLAYBACK_TOGGLE_LOOP_REGION_COMMAND("command://playback/toggle-loop-region");
inline static const muse::rcommand::Command PLAYBACK_CLEAR_LOOP_REGION_COMMAND("command://playback/clear-loop-region");
inline static const muse::rcommand::Command PLAYBACK_SET_LOOP_REGION_TO_SELECTION_COMMAND(
    "command://playback/set-loop-region-to-selection");
inline static const muse::rcommand::Command PLAYBACK_SET_SELECTION_TO_LOOP_COMMAND("command://playback/set-selection-to-loop");
inline static const muse::rcommand::Command PLAYBACK_SET_LOOP_REGION_IN_OUT_COMMAND("command://playback/set-loop-region-in-out");
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_SELECTION_FOLLOWS_LOOP_REGION_COMMAND(
    "command://playback/toggle-selection-follows-loop-region");
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_SELECTION_PLAYHEAD_LOCK_COMMAND(
    "command://playback/toggle-selection-playhead-lock");

inline static const muse::rcommand::Command PLAYBACK_TOGGLE_MUTE_FOCUSED_TRACK_COMMAND("command://playback/toggle-mute-focused-track");
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_SOLO_FOCUSED_TRACK_COMMAND("command://playback/toggle-solo-focused-track");
inline static const muse::rcommand::Command PLAYBACK_MUTE_ALL_TRACKS_COMMAND("command://playback/mute-all-tracks");
inline static const muse::rcommand::Command PLAYBACK_UNMUTE_ALL_TRACKS_COMMAND("command://playback/unmute-all-tracks");
inline static const muse::rcommand::Command PLAYBACK_MUTE_SELECTED_TRACKS_COMMAND("command://playback/mute-selected-tracks");
inline static const muse::rcommand::Command PLAYBACK_UNMUTE_SELECTED_TRACKS_COMMAND("command://playback/unmute-selected-tracks");
inline static const muse::rcommand::Command PLAYBACK_SOLO_SELECTED_TRACKS_COMMAND("command://playback/solo-selected-tracks");
inline static const muse::rcommand::Command PLAYBACK_UNSOLO_SELECTED_TRACKS_COMMAND("command://playback/unsolo-selected-tracks");
inline static const std::string PLAYBACK_VOLUME_PARAM("volume");
inline static const std::string PLAYBACK_PAN_PARAM("pan");

inline static const muse::rcommand::Command PLAYBACK_INCREASE_SPEED_COMMAND("command://playback/increase-speed");
inline static const muse::rcommand::Command PLAYBACK_DECREASE_SPEED_COMMAND("command://playback/decrease-speed");
inline static const muse::rcommand::Command PLAYBACK_TOGGLE_NORMAL_SPEED_COMMAND("command://playback/toggle-normal-speed");

inline static const muse::rcommand::Command PLAYBACK_LEVEL_COMMAND("command://playback/level");
inline static const muse::rcommand::Command PLAYBACK_METRONOME_COMMAND("command://playback/metronome");
inline static const muse::rcommand::Command PLAYBACK_TIME_COMMAND("command://playback/time");
inline static const muse::rcommand::Command PLAYBACK_BPM_COMMAND("command://playback/bpm");
inline static const muse::rcommand::Command PLAYBACK_SPEED_COMMAND("command://playback/speed");
inline static const muse::rcommand::Command PLAYBACK_TIME_SIGNATURE_COMMAND("command://playback/time-signature");

struct PlayFromStartCommand {
    cprop_decl id = muse::rcommand::Command("command://playback/play-from-start");
    //: Command title: shown as a menu item or a button label; keep it short
    cprop_decl title = muse::MnemonicString(muse::TranslatableString("command", "Play from start"));
    //: Command description: shown as a tooltip; can be a full sentence
    cprop_decl description = muse::TranslatableString("command_description", "Play the project from the start");
};

struct SetSelectedTracksVolumeCommand {
    cprop_decl id = muse::rcommand::Command("command://playback/set-selected-tracks-volume");
    //: Command title: shown as a menu item or a button label; keep it short
    cprop_decl title = muse::MnemonicString(muse::TranslatableString("command", "Set volume"));
    //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
    cprop_decl description = muse::TranslatableString("command_description", "Set volume of selected tracks");
    cprop_decl availabilities = muse::rcommand::Availability::Internal | muse::rcommand::Availability::API;

    double volume = 0.0;

    cprop_decl input = std::tuple {
        muse::rcommand::Field{ PLAYBACK_VOLUME_PARAM, &SetSelectedTracksVolumeCommand::volume,
                               //: Command param label: shown next to the field in the command params dialog
                               muse::TranslatableString("command_param", "Volume (dB)"),
                               muse::TranslatableString::untranslatable("Track volume in dB, from -60 (silent) to 12"),
                               -60.0, 12.0 },
    };
};

struct SetSelectedTracksPanCommand {
    cprop_decl id = muse::rcommand::Command("command://playback/set-selected-tracks-pan");
    //: Command title: shown as a menu item or a button label; keep it short
    cprop_decl title = muse::MnemonicString(muse::TranslatableString("command", "Set pan"));
    //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
    cprop_decl description = muse::TranslatableString("command_description", "Set pan of selected tracks");
    cprop_decl availabilities = muse::rcommand::Availability::Internal | muse::rcommand::Availability::API;

    double pan = 0.0;

    cprop_decl input = std::tuple {
        muse::rcommand::Field{ PLAYBACK_PAN_PARAM, &SetSelectedTracksPanCommand::pan,
                               //: Command param label: shown next to the field in the command params dialog
                               muse::TranslatableString("command_param", "Pan"),
                               muse::TranslatableString::untranslatable("Track pan, from -100 (left) to 100 (right)"),
                               -100.0, 100.0 },
    };
};

struct PanSelectedTracksLeftCommand {
    cprop_decl id = muse::rcommand::Command("command://playback/pan-selected-tracks-left");
    //: Command title: shown as a menu item or a button label; keep it short
    cprop_decl title = muse::MnemonicString(muse::TranslatableString("command", "Pan left"));
    //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
    cprop_decl description = muse::TranslatableString("command_description", "Pan selected tracks fully left");

    cprop_decl redirect = SetSelectedTracksPanCommand { .pan = -100.0 };
};

struct PanSelectedTracksCenterCommand {
    cprop_decl id = muse::rcommand::Command("command://playback/pan-selected-tracks-center");
    //: Command title: shown as a menu item or a button label; keep it short
    cprop_decl title = muse::MnemonicString(muse::TranslatableString("command", "Pan center"));
    //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
    cprop_decl description = muse::TranslatableString("command_description", "Pan selected tracks to the center");

    cprop_decl redirect = SetSelectedTracksPanCommand { .pan = 0.0 };
};

struct PanSelectedTracksRightCommand {
    cprop_decl id = muse::rcommand::Command("command://playback/pan-selected-tracks-right");
    //: Command title: shown as a menu item or a button label; keep it short
    cprop_decl title = muse::MnemonicString(muse::TranslatableString("command", "Pan right"));
    //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
    cprop_decl description = muse::TranslatableString("command_description", "Pan selected tracks fully right");

    cprop_decl redirect = SetSelectedTracksPanCommand { .pan = 100.0 };
};
}
