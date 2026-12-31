/*
* Audacity: A Digital Audio Editor
*/
#include "trackeditcommandsregister.h"

#include "framework/ui/view/iconcodes.h"
#include "framework/global/types/translatablestring.h"

#include "../trackeditcommands.h"

using namespace au::trackedit;
using namespace muse;
using namespace muse::rcommand;
using namespace muse::ui;

namespace {
const std::vector<CommandInfo> commandInfos = {
    CommandInfo{
        TRACKEDIT_UNDO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Undo"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Undo"),
        InputSchema(),
        Decoration(IconCode::Code::UNDO),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_REDO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Redo"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Redo"),
        InputSchema(),
        Decoration(IconCode::Code::REDO),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CANCEL_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cancel"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cancel the current interaction or clear the selection"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_PASTE_INSERT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Paste (pushes clips on selected track)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Paste (pushes clips on selected track)"),
        InputSchema(),
        Decoration(IconCode::Code::PASTE),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_PASTE_OVERLAP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Paste (overlaps other clips)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Paste (overlaps other clips)"),
        InputSchema(),
        Decoration(IconCode::Code::PASTE),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_PASTE_INSERT_ALL_TRACKS_RIPPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Paste (preserves synchronization on all tracks)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Paste (preserves synchronization on all tracks)"),
        InputSchema(),
        Decoration(IconCode::Code::PASTE),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CLIP_CUT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cut clip"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cut the given clip into the clipboard"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(IconCode::Code::CUT),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_CLIP_COPY_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Copy clip"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Copy the given clip into the clipboard"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(IconCode::Code::COPY),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_CLIP_DELETE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Delete clip"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete the given clip"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(IconCode::Code::DELETE_TANK),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_CLIP_SPLIT_CUT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split cut clip"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cut the given clip into the clipboard and leave a gap"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(IconCode::Code::CUT),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_CLIP_SPLIT_DELETE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split delete clip"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete the given clip and leave a gap"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(IconCode::Code::DELETE_TANK),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_CLIP_PITCH_SPEED_OPEN_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Open pitch and speed dialog"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Open pitch and speed dialog"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_CLIP_RENDER_PITCH_SPEED_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Render pitch and speed"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Render pitch and speed"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_CLIP_RESET_PITCH_SPEED_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Reset pitch and speed"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Reset pitch and speed"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_STRETCH_CLIP_TO_MATCH_TEMPO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Stretch with tempo changes"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Stretch with tempo changes"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
                { TRACKEDIT_CLIP_ID_PARAM, Arg(DataType::Int, u"Clip id") },
            }),
        Decoration(Checkable::Yes),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_TRACK_SPLIT_AT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split tracks at"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Split the given tracks at the given positions"),
        InputSchema({
                { TRACKEDIT_TRACK_IDS_PARAM, Arg(DataType::List, u"Track ids") },
                { TRACKEDIT_PIVOTS_PARAM, Arg(DataType::List, u"Split positions in seconds") },
            }),
        Decoration(IconCode::Code::SPLIT_TOOL),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_NEW_MONO_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "New mono track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "New mono track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_NEW_STEREO_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "New stereo track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "New stereo track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_NEW_LABEL_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "New label track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "New label track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_NEW_BUS_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "New bus"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "New bus, which tracks can output to instead of the master"),
        InputSchema(),
        Decoration()
    },
    CommandInfo{
        TRACKEDIT_TRACK_DUPLICATE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Duplicate"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Duplicate track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_MOVE_UP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move track up"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move track up"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_MOVE_DOWN_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move track down"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move track down"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_MOVE_TOP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move track to top"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move track to top"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_MOVE_BOTTOM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move track to bottom"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move track to bottom"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_SWAP_CHANNELS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Swap stereo channels"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Swap stereo channels"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_SPLIT_STEREO_TO_LR_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split stereo to L/R mono"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Split stereo to L/R mono"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_SPLIT_STEREO_TO_CENTER_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split stereo to center mono"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Split stereo to center mono"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_MIX_STEREO_DOWN_TO_MONO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Mix stereo down to mono"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Mix the two channels of the selected stereo tracks into one"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_CHANGE_RATE_CUSTOM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Other…"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set a custom track sample rate"),
        InputSchema(),
        Decoration(Checkable::Yes),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_MAKE_STEREO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Make stereo track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Make stereo track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_RESAMPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Resample track…"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Resample track"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_MIX_AND_RENDER_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Mix and render"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Mix and render selected tracks"),
        InputSchema({
                { TRACKEDIT_MIX_AND_RENDER_TO_NEW_TRACK_PARAM,
                  Arg(DataType::Bool, u"Keep the original tracks and add the mix as a new track") },
            }),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRIM_AUDIO_OUTSIDE_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Trim"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Trim audio outside selection"),
        InputSchema(),
        Decoration(IconCode::Code::TRIM_AUDIO_OUTSIDE_SELECTION),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SILENCE_AUDIO_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Silence"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Silence audio selection"),
        InputSchema(),
        Decoration(IconCode::Code::SILENCE_AUDIO_SELECTION),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_GROUP_ITEMS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Group"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Group the selected clips and labels"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_UNGROUP_ITEMS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Ungroup"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Ungroup the selected clips and labels"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SELECT_ALL_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Select all"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Select all"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CLEAR_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Clear selection"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Clear selection"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SELECT_ALL_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Select all tracks"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Select all tracks"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SELECT_LEFT_OF_PLAYBACK_POSITION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Left of playback position"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Select left of playback position"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SELECT_RIGHT_OF_PLAYBACK_POSITION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Right of playback position"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Select right of playback position"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SELECT_TRACK_START_TO_CURSOR_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Track start to cursor"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Select from the track start to the cursor"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SELECT_CURSOR_TO_TRACK_END_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cursor to track end"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Select from the cursor to the track end"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SELECT_TRACK_START_TO_END_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Track start to end"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Select from the track start to the track end"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SET_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Set selection"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Set the time selection"),
        InputSchema({
                { TRACKEDIT_START_PARAM, Arg(DataType::Float,
                                             //: Command param label: shown next to the field in the command params dialog
                                             TranslatableString("command_param", "Start"),
                                             TranslatableString::untranslatable("Selection start in seconds")) },
                { TRACKEDIT_END_PARAM, Arg(DataType::Float,
                                           //: Command param label: shown next to the field in the command params dialog
                                           TranslatableString("command_param", "End"),
                                           TranslatableString::untranslatable("Selection end in seconds")) },
            }),
        Decoration(),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        TRACKEDIT_SELECT_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Select track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Select the track at the given index"),
        InputSchema({
                { TRACKEDIT_TRACK_INDEX_PARAM, Arg(DataType::Int, u"Track index") },
            }),
        Decoration(),
        Availability::Internal | Availability::API
    },
    makeCommandInfo<SelectTimeCommand>(),
    makeCommandInfo<SelectTracksCommand>(),
    makeCommandInfo<SelectCommand>(),
    makeCommandInfo<SelectNextClipCommand>(),
    makeCommandInfo<SelectPreviousClipCommand>(),
    makeCommandInfo<SelectNextLabelCommand>(),
    makeCommandInfo<SelectPreviousLabelCommand>(),
    makeCommandInfo<RenameSelectedTracksCommand>(),
    makeCommandInfo<RenameSelectedLabelsCommand>(),
    makeCommandInfo<AddLabelWithTextCommand>(),
    CommandInfo{
        TRACKEDIT_ZERO_CROSS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "At zero crossings"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Move cursor to nearest zero crossings"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CLIP_CHANGE_COLOR_AUTO_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Same as track color"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Set clip color same as track"),
        InputSchema(),
        Decoration(Checkable::Yes),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        TRACKEDIT_CLIP_CHANGE_COLOR_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change clip color"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change clip color"),
        InputSchema({
                { TRACKEDIT_COLOR_INDEX_PARAM, Arg(DataType::Int, u"Color index") },
            }),
        Decoration(IconCode::Code::FRETBOARD_MARKER_CIRCLE_FILLED, Checkable::Yes),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        TRACKEDIT_TRACK_CHANGE_COLOR_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change track color"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change track color"),
        InputSchema({
                { TRACKEDIT_COLOR_INDEX_PARAM, Arg(DataType::Int, u"Color index") },
            }),
        Decoration(IconCode::Code::FRETBOARD_MARKER_CIRCLE_FILLED, Checkable::Yes),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        TRACKEDIT_TRACK_CHANGE_FORMAT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change track format"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change track format"),
        InputSchema({
                { TRACKEDIT_FORMAT_PARAM, Arg(DataType::Int, u"Track format") },
            }),
        Decoration(Checkable::Yes),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        TRACKEDIT_TRACK_CHANGE_RATE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Change track sample rate"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Change track sample rate"),
        InputSchema({
                { TRACKEDIT_RATE_PARAM, Arg(DataType::Int, u"Sample rate in Hz") },
            }),
        Decoration(Checkable::Yes),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        TRACKEDIT_TRACK_RESAMPLE_RATE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Resample track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Resample the selected tracks to a new sample rate"),
        InputSchema({
                { TRACKEDIT_RATE_PARAM, Arg(DataType::Int,
                                            //: Command parameter label: shown in the command parameters dialog and in the macro step summary
                                            TranslatableString("command_param", "Sample rate in Hz"),
                                            TranslatableString("command_param", "Sample rate in Hz"),
                                            Presence::Required, std::nullopt, Val(1)) },
            }),
        Decoration(),
        Availability::Internal | Availability::API
    },
    CommandInfo{
        TRACKEDIT_GLOBAL_VIEW_SPECTROGRAM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Toggle spectral view"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Toggle spectral view"),
        InputSchema(),
        Decoration(IconCode::Code::SPECTROGRAM),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_WAVEFORM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Waveform"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Show track as waveform"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
            }),
        Decoration(IconCode::Code::WAVEFORM, Checkable::Yes),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_SPECTROGRAM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Spectrogram"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Show track as spectrogram"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
            }),
        Decoration(IconCode::Code::SPECTROGRAM, Checkable::Yes),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_MULTI_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Multi-view"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Show track as multi-view"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
            }),
        Decoration(IconCode::Code::WAVEFORM_MULTIVIEW, Checkable::Yes),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_LABEL_ADD_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Add label"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Add label"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_RENAME_ITEM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Rename item (clip/label)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Rename item (clip/label)"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_MOVE_LEFT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move item left"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move item left"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_MOVE_RIGHT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move item right"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move item right"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_MOVE_UP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move item up"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move item up"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_MOVE_DOWN_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Move item down"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Move item down"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_EXTEND_LEFT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Extend item left"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Extend item left"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_EXTEND_RIGHT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Extend item right"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Extend item right"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_REDUCE_LEFT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Reduce item left"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Reduce item left"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_TRACK_VIEW_ITEM_REDUCE_RIGHT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Reduce item right"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Reduce item right"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACKEDIT_MERGE_SELECTED_ON_TRACKS_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Merge selected clips"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Merge selected clips"),
        InputSchema({
                { TRACKEDIT_TRACK_IDS_PARAM, Arg(DataType::List, u"Track ids") },
                { TRACKEDIT_START_PARAM, Arg(DataType::Float, u"Range start in seconds") },
                { TRACKEDIT_END_PARAM, Arg(DataType::Float, u"Range end in seconds") },
            }),
        Decoration(),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_DUPLICATE_SELECTED_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Duplicate selected"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Duplicate selected range"),
        InputSchema({
                { TRACKEDIT_TRACK_IDS_PARAM, Arg(DataType::List, u"Track ids") },
                { TRACKEDIT_START_PARAM, Arg(DataType::Float, u"Range start in seconds") },
                { TRACKEDIT_END_PARAM, Arg(DataType::Float, u"Range end in seconds") },
            }),
        Decoration(),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_TRACK_DELETE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Delete"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_COPY_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Copy"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Copy"),
        InputSchema(),
        Decoration(IconCode::Code::COPY),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CUT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cut"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cut"),
        InputSchema(),
        Decoration(IconCode::Code::CUT),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_DELETE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "De&lete"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete"),
        InputSchema(),
        Decoration(IconCode::Code::DELETE_TANK),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_PASTE_DEFAULT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "&Paste"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Paste"),
        InputSchema(),
        Decoration(IconCode::Code::PASTE),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SPLIT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Split"),
        InputSchema(),
        Decoration(IconCode::Code::SPLIT_TOOL),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_SPLIT_INTO_NEW_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split into new track"),
        //: Command description: the name of the command outside menus, for example on the shortcuts page and in the macro editor. Also shown as a tooltip. Keep it short.
        TranslatableString("command_description", "Split selection into new track"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_JOIN_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Join selected clips"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Join selected clips"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_DISJOIN_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split clips at silences"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Split clips at silences"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_DUPLICATE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Duplicate"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Duplicate"),
        InputSchema(),
        Decoration(),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_TRACK_SPLIT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Split track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Split the given track at the playback position"),
        InputSchema({
                { TRACKEDIT_TRACK_ID_PARAM, Arg(DataType::Int, u"Track id") },
            }),
        Decoration(IconCode::Code::SPLIT_TOOL),
        Availability::Internal | Availability::MCP
    },
    CommandInfo{
        TRACKEDIT_CUT_LEAVE_GAP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cut and leave gap"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cut and leave gap"),
        InputSchema(),
        Decoration(IconCode::Code::CUT),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CUT_PER_CLIP_RIPPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cut and close gap (per clip)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cut and close gap (per clip)"),
        InputSchema(),
        Decoration(IconCode::Code::CUT),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CUT_PER_TRACK_RIPPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cut and close gap (per track)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cut and close gap (per track)"),
        InputSchema(),
        Decoration(IconCode::Code::CUT),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_CUT_ALL_TRACKS_RIPPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Cut and close gap (all tracks)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Cut and close gap (all tracks)"),
        InputSchema(),
        Decoration(IconCode::Code::CUT),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_DELETE_LEAVE_GAP_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Delete and leave gap"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete and leave gap"),
        InputSchema(),
        Decoration(IconCode::Code::DELETE_TANK),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_DELETE_PER_CLIP_RIPPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Delete and close gap (per clip)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete and close gap (per clip)"),
        InputSchema(),
        Decoration(IconCode::Code::DELETE_TANK),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_DELETE_PER_TRACK_RIPPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Delete and close gap (per track)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete and close gap (per track)"),
        InputSchema(),
        Decoration(IconCode::Code::DELETE_TANK),
        Availability::All
    },
    CommandInfo{
        TRACKEDIT_DELETE_ALL_TRACKS_RIPPLE_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Delete and close gap (all tracks)"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Delete and close gap (all tracks)"),
        InputSchema(),
        Decoration(IconCode::Code::DELETE_TANK),
        Availability::All
    },
    // Track navigation: keyboard focus and selection within the track view, handled by TrackNavigationController
    CommandInfo{
        TRACK_NAVIGATION_NEXT_PANEL_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Next panel"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Next panel"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_PREV_PANEL_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Previous panel"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Previous panel"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_FIRST_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "First track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "First track"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_LAST_TRACK_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Last track"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Last track"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_ABOVE_ITEM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Above item"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Above item"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_BELOW_ITEM_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Below item"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Below item"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_REPLACE_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Select track/track item"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Select track/track item"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_TOGGLE_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Add track or track item to selection"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Add track or track item to selection"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_RANGE_SELECTION_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Track range selection"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Track range selection"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_EXTEND_TRACK_SELECTION_PREV_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Multi track selection previous"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Multi track selection previous"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_EXTEND_TRACK_SELECTION_NEXT_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Multi track selection next"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Multi track selection next"),
        InputSchema(),
        Decoration(),
        Availability::UI
    },
    CommandInfo{
        TRACK_NAVIGATION_ITEM_CONTEXT_MENU_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Open item context menu"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Open the context menu of the focused track item"),
        InputSchema(),
        Decoration(),
        Availability::Internal
    },
    CommandInfo{
        TRACK_NAVIGATION_RULER_CONTEXT_MENU_COMMAND,
        //: Command title: shown as a menu item or a button label; keep it short
        TranslatableString("command", "Open ruler context menu"),
        //: Command description: shown as a tooltip; can be a full sentence
        TranslatableString("command_description", "Open the context menu of the focused ruler"),
        InputSchema(),
        Decoration(),
        Availability::Internal
    },
};
}

std::string TrackeditCommandsRegister::moduleName() const
{
    return "trackedit";
}

const std::vector<Command>& TrackeditCommandsRegister::commandList() const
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

const std::vector<CommandInfo>& TrackeditCommandsRegister::commandInfoList() const
{
    return commandInfos;
}
