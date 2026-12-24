/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "framework/rcommand/commandtypes.h"

namespace au::projectscene {
inline static const muse::rcommand::Command PROJECTSCENE_MINUTES_SECONDS_RULER_COMMAND("command://projectscene/minutes-seconds-ruler");
inline static const muse::rcommand::Command PROJECTSCENE_BEATS_MEASURES_RULER_COMMAND("command://projectscene/beats-measures-ruler");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_VERTICAL_RULERS_COMMAND("command://projectscene/toggle-vertical-rulers");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_RMS_IN_WAVEFORM_COMMAND("command://projectscene/toggle-rms-in-waveform");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_CLIPPING_IN_WAVEFORM_COMMAND(
    "command://projectscene/toggle-clipping-in-waveform");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_UPDATE_DISPLAY_WHILE_PLAYING_COMMAND(
    "command://projectscene/toggle-update-display-while-playing");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_PINNED_PLAY_HEAD_COMMAND("command://projectscene/toggle-pinned-play-head");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_PLAYBACK_ON_RULER_CLICK_COMMAND(
    "command://projectscene/toggle-playback-on-ruler-click");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_TRACK_HALF_WAVE_COMMAND("command://projectscene/toggle-track-half-wave");
inline static const std::string PROJECTSCENE_TOGGLE_TRACK_HALF_WAVE_TRACK_ID_PARAM("trackId");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_CLIP_GAIN_AUTOMATION_COMMAND(
    "command://projectscene/toggle-clip-gain-automation");
inline static const muse::rcommand::Command PROJECTSCENE_CLIP_PITCH_AND_SPEED_COMMAND("command://projectscene/clip-pitch-and-speed");
inline static const std::string PROJECTSCENE_CLIP_PITCH_AND_SPEED_TRACK_ID_PARAM("trackId");
inline static const std::string PROJECTSCENE_CLIP_PITCH_AND_SPEED_CLIP_ID_PARAM("clipId");
inline static const muse::rcommand::Command PROJECTSCENE_CLIP_EDIT_FADES_COMMAND("command://projectscene/clip-edit-fades");
inline static const muse::rcommand::Command PROJECTSCENE_OPEN_LABEL_EDITOR_COMMAND("command://projectscene/open-label-editor");
inline static const muse::rcommand::Command PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_COMMAND("command://projectscene/open-midi-piano-roll");
inline static const std::string PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_TRACK_ID_PARAM("trackId");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_MIDI_PIANO_ROLL_COMMAND("command://projectscene/toggle-midi-piano-roll");
inline static const std::string PROJECTSCENE_PIANO_ROLL_DOCK_NAME("pianoRollPanel");
inline static const muse::rcommand::Command PROJECTSCENE_IMPORT_SOUNDFONT_COMMAND("command://projectscene/import-soundfont");
inline static const muse::rcommand::Command PROJECTSCENE_OPEN_CUSTOM_TONE_DIALOG_COMMAND("command://projectscene/open-custom-tone-dialog");

inline static const muse::rcommand::Command PROJECTSCENE_ZOOM_IN_COMMAND("command://projectscene/zoom-in");
inline static const muse::rcommand::Command PROJECTSCENE_ZOOM_OUT_COMMAND("command://projectscene/zoom-out");
inline static const muse::rcommand::Command PROJECTSCENE_ZOOM_DEFAULT_COMMAND("command://projectscene/zoom-default");
inline static const muse::rcommand::Command PROJECTSCENE_ZOOM_TO_SELECTION_COMMAND("command://projectscene/zoom-to-selection");
inline static const muse::rcommand::Command PROJECTSCENE_ZOOM_TO_FIT_PROJECT_COMMAND("command://projectscene/zoom-to-fit-project");
inline static const muse::rcommand::Command PROJECTSCENE_ZOOM_TOGGLE_COMMAND("command://projectscene/zoom-toggle");

inline static const muse::rcommand::Command PROJECTSCENE_INCREASE_TRACK_HEIGHT_COMMAND("command://projectscene/increase-track-height");
inline static const muse::rcommand::Command PROJECTSCENE_DECREASE_TRACK_HEIGHT_COMMAND("command://projectscene/decrease-track-height");
inline static const muse::rcommand::Command PROJECTSCENE_INCREASE_ALL_TRACK_HEIGHTS_COMMAND(
    "command://projectscene/increase-all-track-heights");
inline static const muse::rcommand::Command PROJECTSCENE_DECREASE_ALL_TRACK_HEIGHTS_COMMAND(
    "command://projectscene/decrease-all-track-heights");
inline static const muse::rcommand::Command PROJECTSCENE_COLLAPSE_TRACKS_COMMAND("command://projectscene/collapse-tracks");
inline static const muse::rcommand::Command PROJECTSCENE_EXPAND_TRACKS_COMMAND("command://projectscene/expand-tracks");
inline static const muse::rcommand::Command PROJECTSCENE_COLLAPSE_ALL_TRACKS_COMMAND("command://projectscene/collapse-all-tracks");
inline static const muse::rcommand::Command PROJECTSCENE_EXPAND_ALL_TRACKS_COMMAND("command://projectscene/expand-all-tracks");
inline static const muse::rcommand::Command PROJECTSCENE_FIT_TRACKS_TO_HEIGHT_COMMAND("command://projectscene/fit-tracks-to-height");
inline static const muse::rcommand::Command PROJECTSCENE_FIT_ALL_TRACKS_TO_HEIGHT_COMMAND("command://projectscene/fit-all-tracks-to-height");
inline static const muse::rcommand::Command PROJECTSCENE_RESET_TRACK_HEIGHT_COMMAND("command://projectscene/reset-track-height");
inline static const muse::rcommand::Command PROJECTSCENE_RESET_ALL_TRACK_HEIGHTS_COMMAND("command://projectscene/reset-all-track-heights");
inline static const muse::rcommand::Command PROJECTSCENE_INCREASE_SELECTED_TRACK_HEIGHTS_COMMAND(
    "command://projectscene/increase-selected-track-heights");
inline static const muse::rcommand::Command PROJECTSCENE_DECREASE_SELECTED_TRACK_HEIGHTS_COMMAND(
    "command://projectscene/decrease-selected-track-heights");
inline static const muse::rcommand::Command PROJECTSCENE_COLLAPSE_SELECTED_TRACKS_COMMAND("command://projectscene/collapse-selected-tracks");
inline static const muse::rcommand::Command PROJECTSCENE_EXPAND_SELECTED_TRACKS_COMMAND("command://projectscene/expand-selected-tracks");
inline static const muse::rcommand::Command PROJECTSCENE_FIT_SELECTED_TRACKS_TO_HEIGHT_COMMAND(
    "command://projectscene/fit-selected-tracks-to-height");
inline static const muse::rcommand::Command PROJECTSCENE_RESET_SELECTED_TRACK_HEIGHTS_COMMAND(
    "command://projectscene/reset-selected-track-heights");
//! The track to act on, with the selected tracks if it is selected; the focused track by default
inline static const std::string PROJECTSCENE_TRACK_HEIGHT_TRACK_ID_PARAM("trackId");

inline static const muse::rcommand::Command PROJECTSCENE_TIMELINE_PAGE_LEFT_COMMAND("command://projectscene/timeline-page-left");
inline static const muse::rcommand::Command PROJECTSCENE_TIMELINE_PAGE_RIGHT_COMMAND("command://projectscene/timeline-page-right");
inline static const muse::rcommand::Command PROJECTSCENE_CENTER_VIEW_ON_PLAYHEAD_COMMAND("command://projectscene/center-view-on-playhead");
inline static const std::string PROJECTSCENE_CENTER_VIEW_ON_PLAYHEAD_ONLY_IF_NOT_VISIBLE_PARAM("only_if_playhead_not_visible");
inline static const muse::rcommand::Command PROJECTSCENE_TIMELINE_CONTEXT_MENU_COMMAND("command://projectscene/timeline-context-menu");

inline static const muse::rcommand::Command PROJECTSCENE_PLAY_POSITION_DECREASE_COMMAND("command://projectscene/play-position-decrease");
inline static const muse::rcommand::Command PROJECTSCENE_PLAY_POSITION_INCREASE_COMMAND("command://projectscene/play-position-increase");
inline static const muse::rcommand::Command PROJECTSCENE_SELECTION_EXTEND_LEFT_COMMAND("command://projectscene/selection-extend-left");
inline static const muse::rcommand::Command PROJECTSCENE_SELECTION_EXTEND_RIGHT_COMMAND("command://projectscene/selection-extend-right");
inline static const muse::rcommand::Command PROJECTSCENE_SELECTION_CONTRACT_LEFT_COMMAND("command://projectscene/selection-contract-left");
inline static const muse::rcommand::Command PROJECTSCENE_SELECTION_CONTRACT_RIGHT_COMMAND("command://projectscene/selection-contract-right");
inline static const muse::rcommand::Command PROJECTSCENE_CURSOR_TO_SELECTION_START_COMMAND(
    "command://projectscene/cursor-to-selection-start");
inline static const muse::rcommand::Command PROJECTSCENE_CURSOR_TO_SELECTION_END_COMMAND("command://projectscene/cursor-to-selection-end");
inline static const muse::rcommand::Command PROJECTSCENE_CURSOR_TO_TRACK_START_COMMAND("command://projectscene/cursor-to-track-start");
inline static const muse::rcommand::Command PROJECTSCENE_CURSOR_TO_TRACK_END_COMMAND("command://projectscene/cursor-to-track-end");

inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_EFFECTS_PANEL_COMMAND("command://projectscene/toggle-effects-panel");
inline static const muse::rcommand::Command PROJECTSCENE_AUDIO_SETUP_COMMAND("command://projectscene/audio-setup");
inline static const muse::rcommand::Command PROJECTSCENE_TOGGLE_SPLIT_TOOL_COMMAND("command://projectscene/toggle-split-tool");
inline static const muse::rcommand::Command PROJECTSCENE_SNAP_COMMAND("command://projectscene/snap");
inline static const muse::rcommand::Command PROJECTSCENE_REALTIME_EFFECT_MOVE_UP_COMMAND("command://projectscene/realtime-effect-move-up");
inline static const muse::rcommand::Command PROJECTSCENE_REALTIME_EFFECT_MOVE_DOWN_COMMAND(
    "command://projectscene/realtime-effect-move-down");
}
