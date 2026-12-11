/*
* Audacity: A Digital Audio Editor
*/
#include "trackeditcommandsstate.h"

#include <algorithm>
#include <limits>

#include "framework/global/async/async.h"
#include "framework/global/containers.h"
#include "framework/global/log.h"

#include "../trackeditcommands.h"
#include "../trackeditutils.h"

using namespace au::trackedit;
using namespace muse;
using namespace muse::rcommand;

namespace {
const std::vector<Command> commandsDisabledDuringRecording {
    TRACKEDIT_UNDO_COMMAND,
    TRACKEDIT_REDO_COMMAND,
    TRACKEDIT_PASTE_OVERLAP_COMMAND,
    TRACKEDIT_PASTE_INSERT_COMMAND,
    TRACKEDIT_PASTE_INSERT_ALL_TRACKS_RIPPLE_COMMAND,
    TRACKEDIT_CLIP_CUT_COMMAND,
    TRACKEDIT_CLIP_DELETE_COMMAND,
    TRACKEDIT_CLIP_SPLIT_CUT_COMMAND,
    TRACKEDIT_CLIP_SPLIT_DELETE_COMMAND,
    TRACKEDIT_CLIP_RENDER_PITCH_SPEED_COMMAND,
    TRACKEDIT_CLIP_RESET_PITCH_SPEED_COMMAND,
    TRACKEDIT_STRETCH_CLIP_TO_MATCH_TEMPO_COMMAND,
    TRACKEDIT_CLIP_CHANGE_STRETCH_METHOD_COMMAND,
    TRACKEDIT_TRACK_SPLIT_AT_COMMAND,
    TRACKEDIT_NEW_MONO_TRACK_COMMAND,
    TRACKEDIT_NEW_STEREO_TRACK_COMMAND,
    TRACKEDIT_NEW_LABEL_TRACK_COMMAND,
    TRACKEDIT_TRACK_DUPLICATE_COMMAND,
    TRACKEDIT_TRACK_SWAP_CHANNELS_COMMAND,
    TRACKEDIT_TRACK_SPLIT_STEREO_TO_LR_COMMAND,
    TRACKEDIT_TRACK_SPLIT_STEREO_TO_CENTER_COMMAND,
    TRACKEDIT_TRACK_MIX_STEREO_DOWN_TO_MONO_COMMAND,
    TRACKEDIT_TRACK_CHANGE_RATE_CUSTOM_COMMAND,
    TRACKEDIT_TRACK_MAKE_STEREO_COMMAND,
    TRACKEDIT_TRACK_RESAMPLE_COMMAND,
    TRACKEDIT_TRACK_RESAMPLE_RATE_COMMAND,
    TRACKEDIT_MIX_AND_RENDER_COMMAND,
    TRACKEDIT_TRIM_AUDIO_OUTSIDE_SELECTION_COMMAND,
    TRACKEDIT_SILENCE_AUDIO_SELECTION_COMMAND,
    TRACKEDIT_GROUP_ITEMS_COMMAND,
    TRACKEDIT_UNGROUP_ITEMS_COMMAND,
    TRACKEDIT_MERGE_SELECTED_ON_TRACKS_COMMAND,
    TRACKEDIT_DUPLICATE_SELECTED_COMMAND,
    TRACKEDIT_TRACK_DELETE_COMMAND,
    TRACKEDIT_CUT_COMMAND,
    TRACKEDIT_CUT_LEAVE_GAP_COMMAND,
    TRACKEDIT_CUT_PER_CLIP_RIPPLE_COMMAND,
    TRACKEDIT_CUT_PER_TRACK_RIPPLE_COMMAND,
    TRACKEDIT_CUT_ALL_TRACKS_RIPPLE_COMMAND,
    TRACKEDIT_DELETE_COMMAND,
    TRACKEDIT_DELETE_LEAVE_GAP_COMMAND,
    TRACKEDIT_DELETE_PER_CLIP_RIPPLE_COMMAND,
    TRACKEDIT_DELETE_PER_TRACK_RIPPLE_COMMAND,
    TRACKEDIT_DELETE_ALL_TRACKS_RIPPLE_COMMAND,
    TRACKEDIT_PASTE_DEFAULT_COMMAND,
    TRACKEDIT_SPLIT_COMMAND,
    TRACKEDIT_SPLIT_INTO_NEW_TRACK_COMMAND,
    TRACKEDIT_JOIN_COMMAND,
    TRACKEDIT_DUPLICATE_COMMAND,
    TRACKEDIT_TRACK_SPLIT_COMMAND,
};

const std::vector<Command> historyCommands {
    TRACKEDIT_UNDO_COMMAND,
    TRACKEDIT_REDO_COMMAND,
    TRACKEDIT_SILENCE_AUDIO_SELECTION_COMMAND,
};

//! Grouping changes the items' group ids, not the selection
const std::vector<Command> groupCommands {
    TRACKEDIT_GROUP_ITEMS_COMMAND,
    TRACKEDIT_UNGROUP_ITEMS_COMMAND,
};

const std::vector<Command> clipsSelectionCommands {
    TRACKEDIT_GROUP_ITEMS_COMMAND,
    TRACKEDIT_UNGROUP_ITEMS_COMMAND,
    TRACKEDIT_JOIN_COMMAND,
    TRACKEDIT_SILENCE_AUDIO_SELECTION_COMMAND,
    TRACKEDIT_RENAME_ITEM_COMMAND,
};

const std::vector<Command> rangeSelectionCommands {
    TRACKEDIT_JOIN_COMMAND,
};

const std::vector<Command> labelsSelectionCommands {
    TRACKEDIT_GROUP_ITEMS_COMMAND,
    TRACKEDIT_UNGROUP_ITEMS_COMMAND,
    TRACKEDIT_RENAME_ITEM_COMMAND,
};

const std::vector<Command> dataSelectionCommands {
    TRACKEDIT_SILENCE_AUDIO_SELECTION_COMMAND,
};

const std::vector<Command> mixAndRenderCommands {
    TRACKEDIT_MIX_AND_RENDER_COMMAND,
};

const std::vector<Command> stereoTracksCommands {
    TRACKEDIT_TRACK_MIX_STEREO_DOWN_TO_MONO_COMMAND,
};

const std::vector<Command> focusCommands {
    TRACKEDIT_GROUP_ITEMS_COMMAND,
    TRACKEDIT_UNGROUP_ITEMS_COMMAND,
    TRACKEDIT_RENAME_ITEM_COMMAND,
};
}

std::string TrackeditCommandsState::moduleName() const
{
    return "trackedit";
}

void TrackeditCommandsState::init()
{
    m_moduleRegister = commandsRegister()->moduleRegister(moduleName());
    IF_ASSERT_FAILED(m_moduleRegister) {
        return;
    }

    globalContext()->currentProjectChanged().onNotify(this, [this]() {
        listenToTrackList();
        updateCommandStates();
    });
    listenToTrackList();

    globalContext()->isRecordingChanged().onNotify(this, [this]() {
        updateCommandStates(commandsDisabledDuringRecording);
    });

    projectHistory()->historyChanged().onReceive(this, [this](auto) {
        updateCommandStates(historyCommands);
        updateCommandStates(mixAndRenderCommands);
        updateCommandStates(stereoTracksCommands);

        //! NOTE Undo/redo can recreate labels under new ids; the selection controller resyncs its keys
        //! in its own history receiver, which may run after this one. Evaluate the group commands once it has.
        muse::async::Async::call(this, [this]() {
            updateCommandStates(groupCommands);
        });
    });

    trackPlaybackControl()->muteOrSoloChanged().onReceive(this, [this](long) {
        updateCommandStates(mixAndRenderCommands);
    });

    selectionController()->clipsSelected().onReceive(this, [this](const ClipKeyList&) {
        updateCommandStates(clipsSelectionCommands);
    });

    selectionController()->labelsSelected().onReceive(this, [this](const LabelKeyList&) {
        updateCommandStates(labelsSelectionCommands);
    });

    selectionController()->clipsIntersectingRangeSelectionChanged().onReceive(this, [this](const ClipKeyList&) {
        updateCommandStates(rangeSelectionCommands);
    });

    selectionController()->selectedTracksChanged().onReceive(this, [this](const TrackIdList&) {
        updateCommandStates(dataSelectionCommands);
        updateCommandStates(mixAndRenderCommands);
        updateCommandStates(stereoTracksCommands);
    });

    selectionController()->dataSelectedStartTimeChanged().onReceive(this, [this](secs_t) {
        updateCommandStates(dataSelectionCommands);
    });

    selectionController()->dataSelectedEndTimeChanged().onReceive(this, [this](secs_t) {
        updateCommandStates(dataSelectionCommands);
    });

    trackNavigationController()->focusChanged().onReceive(this, [this](const TrackFocus&, bool) {
        updateCommandStates(focusCommands);
    });

    updateCommandStates();
}

void TrackeditCommandsState::deinit()
{
    globalContext()->currentProjectChanged().disconnect(this);
    globalContext()->isRecordingChanged().disconnect(this);
    projectHistory()->historyChanged().disconnect(this);
    trackPlaybackControl()->muteOrSoloChanged().disconnect(this);
    selectionController()->clipsSelected().disconnect(this);
    selectionController()->labelsSelected().disconnect(this);
    selectionController()->clipsIntersectingRangeSelectionChanged().disconnect(this);
    selectionController()->selectedTracksChanged().disconnect(this);
    selectionController()->dataSelectedStartTimeChanged().disconnect(this);
    selectionController()->dataSelectedEndTimeChanged().disconnect(this);
    trackNavigationController()->focusChanged().disconnect(this);
}

void TrackeditCommandsState::updateCommandStates(const std::vector<Command>& commands)
{
    IF_ASSERT_FAILED(m_moduleRegister) {
        return;
    }

    const auto& commandList = commands.empty() ? m_moduleRegister->commandList() : commands;

    for (const Command& command : commandList) {
        const CommandState newState = commandState(command);
        if (m_commandStates[command] != newState) {
            m_commandStates[command] = newState;
            m_commandStateChanged.send(command, newState);
        }
    }
}

CommandState TrackeditCommandsState::commandState(const Command& command) const
{
    if (globalContext()->currentProject() == nullptr) {
        return CommandState(false);
    }

    if (globalContext()->isRecording() && muse::contains(commandsDisabledDuringRecording, command)) {
        return CommandState(false);
    }

    if (command == TRACKEDIT_UNDO_COMMAND) {
        return CommandState(projectHistory()->undoAvailable());
    }

    if (command == TRACKEDIT_REDO_COMMAND) {
        return CommandState(projectHistory()->redoAvailable());
    }

    if (command == TRACKEDIT_GROUP_ITEMS_COMMAND) {
        const TrackItemKeyList items = itemsForInteraction();
        return CommandState(items.size() > 1 && !itemsShareOneGroup(items));
    }

    if (command == TRACKEDIT_UNGROUP_ITEMS_COMMAND) {
        return CommandState(anyItemGrouped(itemsForInteraction()));
    }

    if (command == TRACKEDIT_JOIN_COMMAND) {
        return CommandState(canJoin());
    }

    if (command == TRACKEDIT_SILENCE_AUDIO_SELECTION_COMMAND) {
        return CommandState(canSilenceAudio());
    }

    if (command == TRACKEDIT_RENAME_ITEM_COMMAND) {
        return CommandState(clipsForInteraction().size() + labelsForInteraction().size() == 1);
    }

    if (muse::contains(mixAndRenderCommands, command)) {
        return CommandState(hasAudibleAudioTracks());
    }

    if (muse::contains(stereoTracksCommands, command)) {
        return CommandState(hasSelectedStereoTracks());
    }

    return CommandState(true);
}

ClipKeyList TrackeditCommandsState::clipsForInteraction() const
{
    ClipKeyList result = selectionController()->selectedClips();

    const std::optional<TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (!focusedItemKey || muse::contains(result, *focusedItemKey)) {
        return result;
    }

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    const auto track = prj ? prj->track(focusedItemKey->trackId) : std::nullopt;
    if (track && track->type != TrackType::Label) {
        result.insert(result.cbegin(), *focusedItemKey);
    }

    return result;
}

LabelKeyList TrackeditCommandsState::labelsForInteraction() const
{
    LabelKeyList result = selectionController()->selectedLabels();

    const std::optional<TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (!focusedItemKey || muse::contains(result, *focusedItemKey)) {
        return result;
    }

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    const auto track = prj ? prj->track(focusedItemKey->trackId) : std::nullopt;
    if (track && track->type == TrackType::Label) {
        result.insert(result.cbegin(), *focusedItemKey);
    }

    return result;
}

TrackItemKeyList TrackeditCommandsState::itemsForInteraction() const
{
    TrackItemKeyList result = clipsForInteraction();
    muse::join(result, labelsForInteraction());
    return result;
}

bool TrackeditCommandsState::anyItemGrouped(const TrackItemKeyList& items) const
{
    return std::any_of(items.begin(), items.end(), [this](const TrackItemKey& key) {
        return trackeditInteraction()->itemGroupId(key) != -1;
    });
}

bool TrackeditCommandsState::itemsShareOneGroup(const TrackItemKeyList& items) const
{
    if (items.empty()) {
        return false;
    }

    const int64_t groupId = trackeditInteraction()->itemGroupId(items.front());
    if (groupId == -1) {
        return false;
    }

    return std::all_of(items.begin(), items.end(), [this, groupId](const TrackItemKey& key) {
        return trackeditInteraction()->itemGroupId(key) == groupId;
    });
}

bool TrackeditCommandsState::canJoin() const
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        ClipKeyList clips = selectionController()->clipsIntersectingRangeSelection();
        std::sort(clips.begin(), clips.end());

        for (size_t i = 1; i < clips.size(); ++i) {
            if (clips[i].trackId == clips[i - 1].trackId) {
                return true;
            }
        }

        return false;
    }

    const ClipKeyList clipKeys = selectionController()->selectedClips();
    if (clipKeys.size() < 2) {
        return false;
    }

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return false;
    }

    const TrackId trackId = clipKeys.front().trackId;
    for (const ClipKey& key : clipKeys) {
        if (key.trackId != trackId) {
            return false;
        }
    }

    const muse::async::NotifyList<Clip> trackClips = prj->clipList(trackId);

    size_t selectedCount = 0;
    double begin = std::numeric_limits<double>::max();
    double end = std::numeric_limits<double>::lowest();
    for (const Clip& clip : trackClips) {
        if (muse::contains(clipKeys, clip.key)) {
            ++selectedCount;
            begin = std::min(begin, clip.startTime);
            end = std::max(end, clip.endTime);
        }
    }

    if (selectedCount != clipKeys.size()) {
        return false;
    }

    for (const Clip& clip : trackClips) {
        if (!muse::contains(clipKeys, clip.key) && clip.startTime < end && clip.endTime > begin) {
            return false;
        }
    }

    return true;
}

bool TrackeditCommandsState::canSilenceAudio() const
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        return !trackeditInteraction()->tracksDataIsSilent(selectionController()->selectedTracks(),
                                                           selectionController()->dataSelectedStartTime(),
                                                           selectionController()->dataSelectedEndTime());
    }

    for (const auto& clipKey : selectionController()->selectedClips()) {
        const secs_t begin = trackeditInteraction()->clipStartTime(clipKey);
        const secs_t end = trackeditInteraction()->clipEndTime(clipKey);
        if (!trackeditInteraction()->tracksDataIsSilent({ clipKey.trackId }, begin, end)) {
            return true;
        }
    }

    return false;
}

bool TrackeditCommandsState::hasAudibleAudioTracks() const
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return false;
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    return !utils::audibleAudioTracks(*prj, selectedTracks.empty() ? prj->trackIdList() : selectedTracks).empty();
}

bool TrackeditCommandsState::hasSelectedStereoTracks() const
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return false;
    }

    for (const TrackId& trackId : selectionController()->selectedTracks()) {
        const std::optional<Track> track = prj->track(trackId);
        if (track && track->type == TrackType::Stereo) {
            return true;
        }
    }
    return false;
}

void TrackeditCommandsState::listenToTrackList()
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return;
    }

    const auto updateMixAndRender = [this](const Track&) {
        updateCommandStates(mixAndRenderCommands);
        updateCommandStates(stereoTracksCommands);
    };
    prj->trackAdded().onReceive(this, updateMixAndRender, muse::async::Asyncable::Mode::SetReplace);
    prj->trackRemoved().onReceive(this, updateMixAndRender, muse::async::Asyncable::Mode::SetReplace);
    prj->trackChanged().onReceive(this, updateMixAndRender, muse::async::Asyncable::Mode::SetReplace);
}

async::Channel<Command, CommandState> TrackeditCommandsState::commandStateChanged() const
{
    return m_commandStateChanged;
}
