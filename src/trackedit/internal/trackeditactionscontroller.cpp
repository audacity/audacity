/*
* Audacity: A Digital Audio Editor
*/
#include "trackeditactionscontroller.h"

#include "global/containers.h"

#include <algorithm>
#include <functional>
#include <iterator>
#include <limits>
#include <optional>
#include <ranges>
#include <tuple>
#include <type_traits>

#include "framework/global/translation.h"
#include "framework/global/defer.h"

#include "effects/effects_base/effectscommands.h"
#include "playback/playbackcommands.h"
#include "projectscene/projectscenecommands.h"

#include "../trackeditcommands.h"
#include "../trackeditutils.h"

using namespace muse;
using namespace au::trackedit;
using namespace muse::rcommand;

namespace {
muse::UriQuery makePlaybackPosUri()
{
    muse::UriQuery uri("audacity://trackedit/custom_time");
    uri.addParam("title", muse::Val(muse::trc("trackedit", "Playback position")));
    return uri;
}

template<typename Op, typename ... Args>
Ret applyOp(const Op& op, Args&&... args)
{
    if constexpr (std::is_void_v<std::invoke_result_t<const Op&, Args...> >) {
        op(std::forward<Args>(args)...);
        return make_ok();
    } else {
        return op(std::forward<Args>(args)...);
    }
}

template<typename Op>
ICommandDispatcher::CallBackRet apply(Op op)
{
    return [op]() -> Ret {
        return applyOp(op);
    };
}

template<typename Op>
ICommandDispatcher::CallBackParamsRet applyToClip(Op op)
{
    return [op](const Params& params) -> Ret {
        if (!params.contains(TRACKEDIT_TRACK_ID_PARAM) || !params.contains(TRACKEDIT_CLIP_ID_PARAM)) {
            return make_ret(Ret::Code::BadArgs);
        }

        const ClipKey clipKey(params.at(TRACKEDIT_TRACK_ID_PARAM).toInt64(), params.at(TRACKEDIT_CLIP_ID_PARAM).toInt64());
        if (!clipKey.isValid()) {
            return make_ret(Ret::Code::BadArgs);
        }

        return applyOp(op, clipKey);
    };
}

template<typename Op>
ICommandDispatcher::CallBackParamsRet applyToTrack(Op op)
{
    return [op](const Params& params) -> Ret {
        if (!params.contains(TRACKEDIT_TRACK_ID_PARAM)) {
            return make_ret(Ret::Code::BadArgs);
        }

        return applyOp(op, TrackId(params.at(TRACKEDIT_TRACK_ID_PARAM).toInt64()));
    };
}

TrackIdList trackIdsFromParams(const Params& params)
{
    TrackIdList tracksIds;
    for (const Val& trackId : params.at(TRACKEDIT_TRACK_IDS_PARAM).toList()) {
        tracksIds.push_back(trackId.toInt64());
    }
    return tracksIds;
}

template<typename Op>
ICommandDispatcher::CallBackParamsRet applyToTrackRange(Op op)
{
    return [op](const Params& params) -> Ret {
        if (!params.contains(TRACKEDIT_TRACK_IDS_PARAM) || !params.contains(TRACKEDIT_START_PARAM)
            || !params.contains(TRACKEDIT_END_PARAM)) {
            return make_ret(Ret::Code::BadArgs);
        }

        return applyOp(op, trackIdsFromParams(params), secs_t(params.at(TRACKEDIT_START_PARAM).toDouble()),
                       secs_t(params.at(TRACKEDIT_END_PARAM).toDouble()));
    };
}
}

constexpr double MIN_CLIP_WIDTH = 3.0;

void TrackeditActionsController::init()
{
    auto cd = commandDispatcher();
    cd->onRequest(this, TRACKEDIT_COPY_COMMAND, [this]() { return doGlobalCopy(); });
    cd->onRequest(this, TRACKEDIT_CUT_COMMAND, [this]() { return doGlobalCut(); });
    cd->onRequest(this, TRACKEDIT_DELETE_COMMAND, [this]() { return doGlobalDelete(); });
    cd->onRequest(this, TRACKEDIT_PASTE_DEFAULT_COMMAND, [this]() { return pasteDefault(); });

    cd->onRequest(this, TRACKEDIT_SPLIT_COMMAND, [this]() { return doGlobalSplit(); });
    cd->onRequest(this, TRACKEDIT_SPLIT_INTO_NEW_TRACK_COMMAND, [this]() { return doGlobalSplitIntoNewTrack(); });
    cd->onRequest(this, TRACKEDIT_JOIN_COMMAND, [this]() { return doGlobalJoin(); });
    cd->onRequest(this, TRACKEDIT_DISJOIN_COMMAND, [this]() { return doGlobalDisjoin(); });
    cd->onRequest(this, TRACKEDIT_DUPLICATE_COMMAND, [this]() { return doGlobalDuplicate(); });
    cd->onRequest(this, TRACKEDIT_TRACK_SPLIT_COMMAND, applyToTrack([this](const TrackId& trackId) { return trackSplit(trackId); }));

    cd->onRequest(this, TRACKEDIT_CUT_LEAVE_GAP_COMMAND, [this]() { return doGlobalCutLeaveGap(); });
    cd->onRequest(this, TRACKEDIT_CUT_PER_CLIP_RIPPLE_COMMAND, [this]() { return doGlobalCutPerClipRipple(); });
    cd->onRequest(this, TRACKEDIT_CUT_PER_TRACK_RIPPLE_COMMAND, [this]() { return doGlobalCutPerTrackRipple(); });
    cd->onRequest(this, TRACKEDIT_CUT_ALL_TRACKS_RIPPLE_COMMAND, [this]() { return doGlobalCutAllTracksRipple(); });
    cd->onRequest(this, TRACKEDIT_DELETE_LEAVE_GAP_COMMAND, [this]() { return doGlobalDeleteLeaveGap(); });
    cd->onRequest(this, TRACKEDIT_DELETE_PER_CLIP_RIPPLE_COMMAND, [this]() { return doGlobalDeletePerClipRipple(); });
    cd->onRequest(this, TRACKEDIT_DELETE_PER_TRACK_RIPPLE_COMMAND, [this]() { return doGlobalDeletePerTrackRipple(); });
    cd->onRequest(this, TRACKEDIT_DELETE_ALL_TRACKS_RIPPLE_COMMAND, [this]() { return doGlobalDeleteAllTracksRipple(); });

    cd->onRequest(this, TRACKEDIT_UNDO_COMMAND, apply([this]() { return trackeditInteraction()->undo(); }));
    cd->onRequest(this, TRACKEDIT_REDO_COMMAND, apply([this]() { return trackeditInteraction()->redo(); }));
    cd->onRequest(this, TRACKEDIT_CANCEL_COMMAND, [this]() { return doGlobalCancel(); });

    cd->onRequest(this, TRACKEDIT_PASTE_OVERLAP_COMMAND, [this]() { return pasteOverlap(); });
    cd->onRequest(this, TRACKEDIT_PASTE_INSERT_COMMAND, [this]() { return pasteInsert(); });
    cd->onRequest(this, TRACKEDIT_PASTE_INSERT_ALL_TRACKS_RIPPLE_COMMAND, [this]() { return pasteInsertRipple(); });

    cd->onRequest(this, TRACKEDIT_CLIP_CUT_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        trackeditInteraction()->clearClipboard();
        return trackeditInteraction()->cutClipIntoClipboard(clipKey);
    }));
    cd->onRequest(this, TRACKEDIT_CLIP_COPY_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        trackeditInteraction()->clearClipboard();
        return trackeditInteraction()->copyClipIntoClipboard(clipKey);
    }));
    cd->onRequest(this, TRACKEDIT_CLIP_DELETE_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        selectionController()->resetSelectedClips();
        return trackeditInteraction()->removeClip(clipKey);
    }));
    cd->onRequest(this, TRACKEDIT_CLIP_SPLIT_CUT_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        trackeditInteraction()->clearClipboard();
        return trackeditInteraction()->clipSplitCut(clipKey);
    }));
    cd->onRequest(this, TRACKEDIT_CLIP_SPLIT_DELETE_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        return trackeditInteraction()->clipSplitDelete(clipKey);
    }));
    cd->onRequest(this, TRACKEDIT_CLIP_PITCH_SPEED_OPEN_COMMAND, [this]() { return openClipPitchAndSpeed(); });
    cd->onRequest(this, TRACKEDIT_CLIP_RENDER_PITCH_SPEED_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        return trackeditInteraction()->renderClipPitchAndSpeed(clipKey);
    }));
    cd->onRequest(this, TRACKEDIT_CLIP_RESET_PITCH_SPEED_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        return trackeditInteraction()->resetClipPitchAndSpeed(clipKey);
    }));
    cd->onRequest(this, TRACKEDIT_STRETCH_CLIP_TO_MATCH_TEMPO_COMMAND, applyToClip([this](const ClipKey& clipKey) {
        return trackeditInteraction()->toggleStretchToMatchProjectTempo(clipKey);
    }));

    cd->onRequest(this, TRACKEDIT_TRACK_SPLIT_AT_COMMAND, [this](const Params& params) {
        if (!params.contains(TRACKEDIT_TRACK_IDS_PARAM) || !params.contains(TRACKEDIT_PIVOTS_PARAM)) {
            return make_ret(Ret::Code::BadArgs);
        }

        std::vector<secs_t> pivots;
        for (const Val& pivot : params.at(TRACKEDIT_PIVOTS_PARAM).toList()) {
            pivots.push_back(pivot.toDouble());
        }
        return tracksSplitAt(trackIdsFromParams(params), pivots);
    });

    cd->onRequest(this, TRACKEDIT_MERGE_SELECTED_ON_TRACKS_COMMAND,
                  applyToTrackRange([this](const TrackIdList& tracksIds, secs_t begin, secs_t end) {
        return mergeSelectedOnTrack(tracksIds, begin, end);
    }));
    cd->onRequest(this, TRACKEDIT_DUPLICATE_SELECTED_COMMAND,
                  applyToTrackRange([this](const TrackIdList& tracksIds, secs_t begin, secs_t end) {
        return duplicateSelected(tracksIds, begin, end);
    }));
    cd->onRequest(this, TRACKEDIT_TRACK_DELETE_COMMAND, [this]() { return deleteTracks(); });

    cd->onRequest(this, TRACKEDIT_NEW_MONO_TRACK_COMMAND, apply([this]() { return trackeditInteraction()->newMonoTrack(); }));
    cd->onRequest(this, TRACKEDIT_NEW_STEREO_TRACK_COMMAND, apply([this]() { return trackeditInteraction()->newStereoTrack(); }));
    cd->onRequest(this, TRACKEDIT_NEW_LABEL_TRACK_COMMAND, apply([this]() { return trackeditInteraction()->newLabelTrack().ret; }));
    cd->onRequest(this, TRACKEDIT_NEW_MIDI_TRACK_COMMAND, apply([this]() { return trackeditInteraction()->newMidiTrack().ret; }));

    cd->onRequest(this, TRACKEDIT_TRACK_DUPLICATE_COMMAND, [this]() { return duplicateTracks(); });
    cd->onRequest(this, TRACKEDIT_TRACK_MOVE_UP_COMMAND, [this]() { return moveTracksUp(); });
    cd->onRequest(this, TRACKEDIT_TRACK_MOVE_DOWN_COMMAND, [this]() { return moveTracksDown(); });
    cd->onRequest(this, TRACKEDIT_TRACK_MOVE_TOP_COMMAND, [this]() { return moveTracksToTop(); });
    cd->onRequest(this, TRACKEDIT_TRACK_MOVE_BOTTOM_COMMAND, [this]() { return moveTracksToBottom(); });
    cd->onRequest(this, TRACKEDIT_TRACK_SWAP_CHANNELS_COMMAND, [this]() { return swapStereoChannels(); });
    cd->onRequest(this, TRACKEDIT_TRACK_SPLIT_STEREO_TO_LR_COMMAND, [this]() { return splitStereoToLR(); });
    cd->onRequest(this, TRACKEDIT_TRACK_SPLIT_STEREO_TO_CENTER_COMMAND, [this]() { return splitStereoToCenter(); });
    cd->onRequest(this, TRACKEDIT_TRACK_MIX_STEREO_DOWN_TO_MONO_COMMAND, [this]() { return mixStereoDownToMono(); });
    cd->onRequest(this, TRACKEDIT_TRACK_CHANGE_RATE_CUSTOM_COMMAND, [this]() { return setCustomTrackRate(); });
    cd->onRequest(this, TRACKEDIT_TRACK_MAKE_STEREO_COMMAND, [this]() { return makeStereoTrack(); });
    cd->onRequest(this, TRACKEDIT_TRACK_RESAMPLE_COMMAND, [this]() { return resampleTracks(); });
    cd->onRequest(this, TRACKEDIT_MIX_AND_RENDER_COMMAND, [this](const Params& params) {
        return mixAndRender(params.at(TRACKEDIT_MIX_AND_RENDER_TO_NEW_TRACK_PARAM, Val(false)).toBool());
    });

    cd->onRequest(this, TRACKEDIT_TRIM_AUDIO_OUTSIDE_SELECTION_COMMAND, [this]() { return trimAudioOutsideSelection(); });
    cd->onRequest(this, TRACKEDIT_SILENCE_AUDIO_SELECTION_COMMAND, [this]() { return doGlobalSilence(); });

    cd->onRequest(this, TRACKEDIT_GROUP_ITEMS_COMMAND, [this]() { return groupItems(); });
    cd->onRequest(this, TRACKEDIT_UNGROUP_ITEMS_COMMAND, [this]() { return ungroupItems(); });

    cd->onRequest(this, TRACKEDIT_SELECT_ALL_COMMAND, apply([this]() { selectionController()->setSelectedAllAudioData(); }));
    cd->onRequest(this, TRACKEDIT_CLEAR_SELECTION_COMMAND, [this]() { return selectNone(); });
    cd->onRequest(this, TRACKEDIT_SELECT_ALL_TRACKS_COMMAND, [this]() { return selectAllTracks(); });
    cd->onRequest(this, TRACKEDIT_SELECT_LEFT_OF_PLAYBACK_POSITION_COMMAND, [this]() { return selectLeftOfPlaybackPos(); });
    cd->onRequest(this, TRACKEDIT_SELECT_RIGHT_OF_PLAYBACK_POSITION_COMMAND, [this]() { return selectRightOfPlaybackPos(); });
    cd->onRequest(this, TRACKEDIT_SELECT_TRACK_START_TO_CURSOR_COMMAND, [this]() { return selectTrackStartToCursor(); });
    cd->onRequest(this, TRACKEDIT_SELECT_CURSOR_TO_TRACK_END_COMMAND, [this]() { return selectCursorToTrackEnd(); });
    cd->onRequest(this, TRACKEDIT_SELECT_TRACK_START_TO_END_COMMAND, [this]() { return selectTrackStartToEnd(); });
    cd->onRequest(this, TRACKEDIT_SET_SELECTION_COMMAND, [this](const Params& params) { return setSelection(params); });
    cd->onRequest(this, TRACKEDIT_SELECT_TRACK_COMMAND, [this](const Params& params) { return selectTrackByIndex(params); });
    cd->onRequest<SelectTimeCommand>(this, [this](const SelectTimeCommand& command) { return selectTime(command); });
    cd->onRequest<SelectTracksCommand>(this, [this](const SelectTracksCommand& command) { return selectTracks(command); });
    cd->onRequest<SelectCommand>(this, [this](const SelectCommand& command) { return select(command); });
    cd->onRequest<SelectNextClipCommand>(this, [this]() { return selectAdjacentClip(ItemStep::Next); });
    cd->onRequest<SelectPreviousClipCommand>(this, [this]() { return selectAdjacentClip(ItemStep::Previous); });
    cd->onRequest<SelectNextLabelCommand>(this, [this]() { return selectAdjacentLabel(ItemStep::Next); });
    cd->onRequest<SelectPreviousLabelCommand>(this, [this]() { return selectAdjacentLabel(ItemStep::Previous); });
    cd->onRequest<RenameSelectedTracksCommand>(this, [this](const RenameSelectedTracksCommand& command) {
        return renameSelectedTracks(command);
    });
    cd->onRequest<RenameSelectedLabelsCommand>(this, [this](const RenameSelectedLabelsCommand& command) {
        return renameSelectedLabels(command);
    });
    cd->onRequest<AddLabelWithTextCommand>(this, [this](const AddLabelWithTextCommand& command) {
        return addLabelWithText(command);
    });
    cd->onRequest(this, TRACKEDIT_ZERO_CROSS_COMMAND, [this]() { return moveCursorToClosestZeroCrossing(); });

    cd->onRequest(this, TRACKEDIT_CLIP_CHANGE_COLOR_AUTO_COMMAND, [this](const Params& params) {
        return setClipColor(params);
    });
    cd->onRequest(this, TRACKEDIT_CLIP_CHANGE_COLOR_COMMAND, [this](const Params& params) {
        return setClipColor(params);
    });
    cd->onRequest(this, TRACKEDIT_TRACK_CHANGE_COLOR_COMMAND, [this](const Params& params) { return setTrackColor(params); });
    cd->onRequest(this, TRACKEDIT_TRACK_CHANGE_FORMAT_COMMAND, [this](const Params& params) { return setTrackFormat(params); });
    cd->onRequest(this, TRACKEDIT_TRACK_CHANGE_RATE_COMMAND, [this](const Params& params) { return setTrackRate(params); });
    cd->onRequest(this, TRACKEDIT_TRACK_RESAMPLE_RATE_COMMAND, [this](const Params& params) { return resampleTracksToRate(params); });

    cd->onRequest(this, TRACKEDIT_GLOBAL_VIEW_SPECTROGRAM_COMMAND, [this]() { return toggleGlobalSpectrogramView(); });
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_WAVEFORM_COMMAND, applyToTrack([this](const TrackId& trackId) {
        return changeTrackView(trackId, TrackViewType::Waveform);
    }));
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_SPECTROGRAM_COMMAND, applyToTrack([this](const TrackId& trackId) {
        return changeTrackView(trackId, TrackViewType::Spectrogram);
    }));
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_MULTI_COMMAND, applyToTrack([this](const TrackId& trackId) {
        return changeTrackView(trackId, TrackViewType::WaveformAndSpectrogram);
    }));

    cd->onRequest(this, TRACKEDIT_LABEL_ADD_COMMAND, [this]() { return addLabel(); });
    cd->onRequest(this, TRACKEDIT_RENAME_ITEM_COMMAND, [this]() { return renameSelectedItem(); });

    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_MOVE_LEFT_COMMAND, apply([this]() { moveFocusedItem(-calculateStepSize(), 0); }));
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_MOVE_RIGHT_COMMAND, apply([this]() { moveFocusedItem(calculateStepSize(), 0); }));
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_MOVE_UP_COMMAND, apply([this]() { moveFocusedItem(0.0, -1); }));
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_MOVE_DOWN_COMMAND, apply([this]() { moveFocusedItem(0.0, 1); }));
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_EXTEND_LEFT_COMMAND, [this]() { return extendFocusedItemBoundaryLeft(); });
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_EXTEND_RIGHT_COMMAND, [this]() { return extendFocusedItemBoundaryRight(); });
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_REDUCE_LEFT_COMMAND, [this]() { return reduceFocusedItemBoundaryLeft(); });
    cd->onRequest(this, TRACKEDIT_TRACK_VIEW_ITEM_REDUCE_RIGHT_COMMAND, [this]() { return reduceFocusedItemBoundaryRight(); });
}

bool TrackeditActionsController::isFocusedItemClip() const
{
    const std::optional<TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (!focusedItemKey) {
        return false;
    }

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    return prj ? prj->track(focusedItemKey->trackId)->type != TrackType::Label : false;
}

ClipKeyList TrackeditActionsController::clipsForInteraction() const
{
    ClipKeyList result = selectionController()->selectedClips();

    const std::optional<TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (focusedItemKey && !muse::contains(result, *focusedItemKey)) {
        if (isFocusedItemClip()) {
            result.insert(result.cbegin(), *focusedItemKey);
        }
    }

    return result;
}

bool TrackeditActionsController::isFocusedItemLabel() const
{
    const std::optional<TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (!focusedItemKey) {
        return false;
    }

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    return prj ? prj->track(focusedItemKey->trackId)->type == TrackType::Label : false;
}

TrackItemKeyList TrackeditActionsController::itemsForInteraction() const
{
    TrackItemKeyList result = clipsForInteraction();
    muse::join(result, labelsForInteraction());
    return result;
}

TrackIdList TrackeditActionsController::tracksForInteraction() const
{
    const TrackIdList selected = selectionController()->selectedTracks();
    if (!selected.empty()) {
        return selected;
    }

    const TrackId focused = trackNavigationController()->focusedTrack();
    if (focused == INVALID_TRACK) {
        return {};
    }

    return { focused };
}

LabelKeyList TrackeditActionsController::labelsForInteraction() const
{
    LabelKeyList result = selectionController()->selectedLabels();

    const std::optional<TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (focusedItemKey && !muse::contains(result, *focusedItemKey)) {
        if (isFocusedItemLabel()) {
            result.insert(result.cbegin(), *focusedItemKey);
        }
    }

    return result;
}

muse::Ret TrackeditActionsController::doGlobalCopy()
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        return rangeSelectionCopy();
    }

    if (!clipsForInteraction().empty()) {
        return multiClipCopy();
    }

    if (!labelsForInteraction().empty()) {
        return labelCopyMulti();
    }

    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalCut()
{
    const bool isTrackSelected = selectionController()->timeSelectionIsEmpty() && !selectionController()->selectedTracks().empty()
                                 && !selectionController()->hasSelectedClips() && !selectionController()->hasSelectedLabels();

    const bool wasSet = configuration()->deleteBehavior() != DeleteBehavior::NotSet;

    if (!isTrackSelected) {
        if (!wasSet && !m_deleteBehaviorOnboardingScenario.showOnboardingDialog()) {
            return make_ret(Ret::Code::Cancel);
        }

        muse::Defer showFollowup([this, wasSet]() {
            if (!wasSet) {
                m_deleteBehaviorOnboardingScenario.showFollowupDialog();
            }
        });

        const DeleteBehavior deleteBehavior = configuration()->deleteBehavior();
        IF_ASSERT_FAILED(deleteBehavior != DeleteBehavior::NotSet) {
            return make_ret(Ret::Code::NotSupported);
        }

        if (deleteBehavior != DeleteBehavior::NotSet && deleteBehavior != DeleteBehavior::LeaveGap) {
            switch (configuration()->closeGapBehavior()) {
            case CloseGapBehavior::ClipRipple:
                return doGlobalCutPerClipRipple();
            case CloseGapBehavior::TrackRipple:
                return doGlobalCutPerTrackRipple();
            case CloseGapBehavior::AllTracksRipple:
                return doGlobalCutAllTracksRipple();
            default:
                LOGE() << "Unexpected close gap behavior: " << static_cast<int>(configuration()->closeGapBehavior());
                assert(false);
                return make_ret(Ret::Code::NotSupported);
            }
        }
    }

    if (!selectionController()->timeSelectionIsEmpty()) {
        auto selectedTracks = selectionController()->selectedTracks();
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        const Ret ret = splitCutSelected(selectedTracks, selectedStartTime, selectedEndTime);
        if (!ret) {
            return ret;
        }

        frequencySelectionController()->resetFrequencySelection();
        return make_ok();
    }

    if (!clipsForInteraction().empty()) {
        return multiClipCut(false);
    }

    if (!labelsForInteraction().empty()) {
        return labelCutMulti(false);
    }

    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalCutLeaveGap()
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        auto selectedTracks = selectionController()->selectedTracks();
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        const Ret ret = splitCutSelected(selectedTracks, selectedStartTime, selectedEndTime);
        if (!ret) {
            return ret;
        }

        frequencySelectionController()->resetFrequencySelection();
        return make_ok();
    }

    if (!clipsForInteraction().empty()) {
        return multiClipCut(false);
    }

    if (!labelsForInteraction().empty()) {
        return labelCutMulti(false);
    }

    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalCutPerClipRipple()
{
    const bool moveClips = false;
    if (!selectionController()->timeSelectionIsEmpty()) {
        return rangeSelectionCut(moveClips);
    }

    if (!clipsForInteraction().empty()) {
        return multiClipCut(moveClips);
    }

    if (!labelsForInteraction().empty()) {
        return labelCutMulti(moveClips);
    }

    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalCutPerTrackRipple()
{
    const bool moveClips = true;
    if (!selectionController()->timeSelectionIsEmpty()) {
        return rangeSelectionCut(moveClips);
    }

    if (!clipsForInteraction().empty()) {
        return multiClipCut(moveClips);
    }

    if (!labelsForInteraction().empty()) {
        return labelCutMulti(moveClips);
    }

    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalCutAllTracksRipple()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto tracks = project->trackeditProject()->trackIdList();

    if (!selectionController()->timeSelectionIsEmpty()) {
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        trackeditInteraction()->clearClipboard();
        const bool cut = trackeditInteraction()->cutItemDataIntoClipboard(tracks, selectedStartTime, selectedEndTime, true,
                                                                          true /*isRangeSelection*/);
        if (!cut) {
            return Ret(false);
        }

        selectionController()->resetDataSelection();
        return make_ok();
    }

    const std::vector<TimeSpan> spans = selectedItemsSpans();
    if (spans.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackeditInteraction()->clearClipboard();
    const ItemKeys items = selectionController()->selectedItems();
    const bool cut = trackeditInteraction()->cutItemsRemovingTracksDataInSpans(items.clips, items.labels, tracks, spans);
    if (!cut) {
        return Ret(false);
    }

    selectionController()->resetSelectedClips();
    selectionController()->resetSelectedLabels();
    return make_ok();
}

muse::Ret TrackeditActionsController::doGlobalDelete()
{
    const bool isTrackSelected = selectionController()->timeSelectionIsEmpty() && !selectionController()->selectedTracks().empty()
                                 && !selectionController()->hasSelectedClips() && !selectionController()->hasSelectedLabels();

    const bool wasSet = configuration()->deleteBehavior() != DeleteBehavior::NotSet;

    if (!isTrackSelected) {
        if (!wasSet && !m_deleteBehaviorOnboardingScenario.showOnboardingDialog()) {
            return make_ret(Ret::Code::Cancel);
        }

        muse::Defer showFollowup([this, wasSet]() {
            if (!wasSet) {
                m_deleteBehaviorOnboardingScenario.showFollowupDialog();
            }
        });

        const DeleteBehavior deleteBehavior = configuration()->deleteBehavior();
        IF_ASSERT_FAILED(deleteBehavior != DeleteBehavior::NotSet) {
            return make_ret(Ret::Code::NotSupported);
        }

        if (deleteBehavior != DeleteBehavior::LeaveGap) {
            switch (configuration()->closeGapBehavior()) {
            case CloseGapBehavior::ClipRipple:
                return doGlobalDeletePerClipRipple();
            case CloseGapBehavior::TrackRipple:
                return doGlobalDeletePerTrackRipple();
            case CloseGapBehavior::AllTracksRipple:
                return doGlobalDeleteAllTracksRipple();
            default:
                LOGE() << "Unexpected close gap behavior: " << static_cast<int>(configuration()->closeGapBehavior());
                assert(false);
                return make_ret(Ret::Code::NotSupported);
            }
        }
    }

    const auto frequencySelection = frequencySelectionController()->frequencySelection();
    if (frequencySelectionController()->showsSpectrogram(frequencySelection.trackId) && frequencySelection.isValid()) {
        using namespace spectrogram;
        if (const std::optional<SpectralEffect> effect = spectralEffectsRegister()->spectralEffect(SpectralEffectId::DeleteSelection)) {
            commandDispatcher()->dispatch(effects::makeEffectOpenCommand(effect->effectId));
            return make_ok();
        }
    }

    if (!selectionController()->timeSelectionIsEmpty()) {
        auto selectedTracks = selectionController()->selectedTracks();
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        const Ret ret = splitDeleteSelected(selectedTracks, selectedStartTime, selectedEndTime);
        if (!ret) {
            return ret;
        }

        frequencySelectionController()->resetFrequencySelection();
        return make_ok();
    }

    if (!clipsForInteraction().empty()) {
        return multiClipDelete(false);
    }

    if (!labelsForInteraction().empty()) {
        return labelDeleteMulti(false);
    }

    if (!selectionController()->selectedTracks().empty()) {
        return deleteTracks();
    }

    //: Title of an error dialog shown when an action requires selected audio
    interactive()->errorSync(muse::trc("trackedit", "No audio selected"),
                             //: Message of an error dialog shown when an action requires selected audio
                             muse::trc("trackedit", "Select the audio to delete and try again."));
    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalCancel()
{
    const bool interactionOngoing = projectHistory()->interactionOngoing();
    trackeditInteraction()->notifyAboutCancelDragEdit();

    // Cancel the drag without clearing the selection restored by rollback.
    if (interactionOngoing) {
        return make_ok();
    }

    const std::optional<TrackItemKey> focusedItem = trackNavigationController()->focus().itemKey();
    const ClipKeyList selectedClips = selectionController()->selectedClips();
    const LabelKeyList selectedLabels = selectionController()->selectedLabels();

    const TrackId currentTrack = currentFocusedOrSelectedTrack();

    //! [Stage 1] A clip/label is focused: drop the navigation focus, then step out of the current
    //! item: onto the selection if the focus is not part of it, otherwise back onto the track.
    if (focusedItem) {
        trackNavigationController()->resetNavigation();

        if (stepFocusOutOfSelection(selectedClips, *focusedItem, currentTrack,
                                    [this]() { selectionController()->resetSelectedClips(); })) {
            return make_ok();
        }
        if (stepFocusOutOfSelection(selectedLabels, *focusedItem, currentTrack,
                                    [this]() { selectionController()->resetSelectedLabels(); })) {
            return make_ok();
        }

        focusTrack(currentTrack);
        return make_ok();
    }

    //! [Stage 2] No item is focused: reset the active selection and move the focus back to the track.
    if (!selectedClips.empty()) {
        selectionController()->resetSelectedClips();
    } else if (!selectedLabels.empty()) {
        selectionController()->resetSelectedLabels();
    } else if (!selectionController()->timeSelectionIsEmpty()) {
        selectionController()->resetTimeSelection();
    } else {
        return make_ok();
    }

    focusTrack(currentTrack);
    return make_ok();
}

void TrackeditActionsController::focusTrack(const TrackId& trackId)
{
    if (trackId != INVALID_TRACK) {
        trackNavigationController()->setFocus(TrackFocus::track(trackId), false /*highlight*/);
    }
}

bool TrackeditActionsController::stepFocusOutOfSelection(const TrackItemKeyList& selectedItems,
                                                         const TrackItemKey& focusedItem, const TrackId& currentTrack,
                                                         const std::function<void()>& resetSelection)
{
    if (selectedItems.empty()) {
        return false;
    }

    //! NOTE: if the focus sits on one of the selected items, cancel that selection and fall back to
    //! the track; otherwise step the focus onto the selection
    if (muse::contains(selectedItems, focusedItem)) {
        resetSelection();
        focusTrack(currentTrack);
    } else {
        trackNavigationController()->setFocus(TrackFocus::item(selectedItems.front()), false /*highlight*/);
    }

    return true;
}

TrackId TrackeditActionsController::currentFocusedOrSelectedTrack() const
{
    const TrackId focusedTrack = trackNavigationController()->focus().trackId;
    if (focusedTrack != INVALID_TRACK) {
        return focusedTrack;
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    if (!selectedTracks.empty()) {
        return selectedTracks.front();
    }

    const ClipKeyList selectedClips = selectionController()->selectedClipsInTrackOrder();
    if (!selectedClips.empty()) {
        return selectedClips.front().trackId;
    }

    const LabelKeyList selectedLabels = selectionController()->selectedLabelsInTrackOrder();
    if (!selectedLabels.empty()) {
        return selectedLabels.front().trackId;
    }

    return INVALID_TRACK;
}

std::vector<TimeSpan> TrackeditActionsController::selectedItemsSpans() const
{
    std::vector<TimeSpan> spans;

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return spans;
    }

    const ItemKeys items = selectionController()->selectedItems();
    for (const ClipKey& key : items.clips) {
        const Clip clip = prj->clip(key);
        if (clip.isValid()) {
            spans.emplace_back(clip.startTime, clip.endTime);
        }
    }
    for (const LabelKey& key : items.labels) {
        const Label label = prj->label(key);
        if (label.isValid()) {
            spans.emplace_back(label.startTime, label.endTime);
        }
    }

    return spans;
}

muse::Ret TrackeditActionsController::doGlobalDeleteLeaveGap()
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        auto selectedTracks = selectionController()->selectedTracks();
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        const Ret ret = splitDeleteSelected(selectedTracks, selectedStartTime, selectedEndTime);
        if (!ret) {
            return ret;
        }

        frequencySelectionController()->resetFrequencySelection();
        return make_ok();
    }

    if (!clipsForInteraction().empty()) {
        return multiClipDelete(false);
    }

    if (!labelsForInteraction().empty()) {
        return labelDeleteMulti(false);
    }

    interactive()->errorSync(muse::trc("trackedit", "No audio selected"),
                             muse::trc("trackedit", "Select the audio to delete and try again."));
    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalDeletePerClipRipple()
{
    const bool moveClips = false;

    if (!selectionController()->timeSelectionIsEmpty()) {
        return rangeSelectionDelete(moveClips);
    }

    if (!clipsForInteraction().empty()) {
        return multiClipDelete(moveClips);
    }

    if (!labelsForInteraction().empty()) {
        return labelDeleteMulti(moveClips);
    }

    interactive()->errorSync(muse::trc("trackedit", "No audio selected"),
                             muse::trc("trackedit", "Select the audio to delete and try again."));
    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalDeletePerTrackRipple()
{
    const bool moveClips = true;

    if (!selectionController()->timeSelectionIsEmpty()) {
        return rangeSelectionDelete(moveClips);
    }

    if (!clipsForInteraction().empty()) {
        return multiClipDelete(moveClips);
    }

    if (!labelsForInteraction().empty()) {
        return labelDeleteMulti(moveClips);
    }

    interactive()->errorSync(muse::trc("trackedit", "No audio selected"),
                             muse::trc("trackedit", "Select the audio to delete and try again."));
    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalDeleteAllTracksRipple()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto tracks = project->trackeditProject()->trackIdList();

    if (!selectionController()->timeSelectionIsEmpty()) {
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        const bool removed = trackeditInteraction()->removeTracksData(tracks, selectedStartTime, selectedEndTime, true);
        if (!removed) {
            return Ret(false);
        }

        selectionController()->resetDataSelection();
        return make_ok();
    }

    const std::vector<TimeSpan> spans = selectedItemsSpans();
    if (!spans.empty()) {
        const bool removed = trackeditInteraction()->removeTracksDataInSpans(tracks, spans, true);
        if (!removed) {
            return Ret(false);
        }

        selectionController()->resetDataSelection();
        return make_ok();
    }

    interactive()->errorSync(muse::trc("trackedit", "No audio selected"),
                             muse::trc("trackedit", "Select the audio to delete and try again."));
    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::doGlobalSplit()
{
    TrackIdList tracksIdsToSplit = selectionController()->selectedTracks();

    if (tracksIdsToSplit.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    std::vector<secs_t> pivots;
    if (!selectionController()->timeSelectionIsEmpty()) {
        pivots.push_back(selectionController()->dataSelectedStartTime());
        pivots.push_back(selectionController()->dataSelectedEndTime());
    } else {
        pivots.push_back(playbackState()->playbackPosition());
    }

    return tracksSplitAt(tracksIdsToSplit, pivots);
}

muse::Ret TrackeditActionsController::doGlobalSplitIntoNewTrack()
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        TrackIdList selectedTracks = selectionController()->selectedTracks();
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();
        return splitRangeSelectionIntoNewTracks(selectedTracks, selectedStartTime, selectedEndTime);
    }

    ClipKeyList selectedClips = clipsForInteraction();
    if (selectedClips.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return splitClipsIntoNewTracks(selectedClips);
}

muse::Ret TrackeditActionsController::doGlobalJoin()
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        auto selectedTracks = selectionController()->selectedTracks();
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        return mergeSelectedOnTrack(selectedTracks, selectedStartTime, selectedEndTime);
    }

    const std::optional<ContiguousClipsSpan> span = contiguousSelectedClipsSpan();
    if (!span) {
        return make_ret(Ret::Code::NotSupported);
    }

    return mergeSelectedOnTrack(TrackIdList { span->trackId }, span->begin, span->end);
}

std::optional<TrackeditActionsController::ContiguousClipsSpan> TrackeditActionsController::contiguousSelectedClipsSpan() const
{
    const ClipKeyList clipKeys = selectionController()->selectedClips();
    if (clipKeys.size() < 2) {
        return std::nullopt;
    }

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return std::nullopt;
    }

    const TrackId trackId = clipKeys.front().trackId;
    for (const ClipKey& key : clipKeys) {
        if (key.trackId != trackId) {
            return std::nullopt;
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
        return std::nullopt;
    }

    for (const Clip& clip : trackClips) {
        if (!muse::contains(clipKeys, clip.key) && clip.startTime < end && clip.endTime > begin) {
            return std::nullopt;
        }
    }

    return ContiguousClipsSpan { trackId, begin, end };
}

muse::Ret TrackeditActionsController::doGlobalDisjoin()
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        TrackIdList selectedTracks = selectionController()->selectedTracks();
        secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
        secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

        return splitRangeSelectionAtSilences(selectedTracks, selectedStartTime, selectedEndTime);
    }

    ClipKeyList selectedClips = clipsForInteraction();
    if (selectedClips.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }
    return splitClipsAtSilences(selectedClips);
}

muse::Ret TrackeditActionsController::doGlobalDuplicate()
{
    const auto selectedTracks = selectionController()->selectedTracks();

    if (selectedTracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const auto selectedClips = clipsForInteraction();
    if (!selectedClips.empty()) {
        return duplicateClips(selectedClips);
    }

    secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
    secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

    //If no range is selected, duplicate all content of the selected tracks
    //Otherwise, duplicate only the selected range
    if (selectedStartTime == selectedEndTime) {
        return duplicateTracks();
    }

    return duplicateSelected(selectedTracks, selectedStartTime, selectedEndTime);
}

muse::Ret TrackeditActionsController::multiClipDelete(bool moveClips)
{
    ClipKeyList selectedClips = clipsForInteraction();
    if (selectedClips.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    selectionController()->resetSelectedClips();

    return Ret(trackeditInteraction()->removeClips(selectedClips, moveClips));
}

muse::Ret TrackeditActionsController::labelDeleteMulti(bool moveLabels)
{
    LabelKeyList selectedLabelKeys = labelsForInteraction();
    if (selectedLabelKeys.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    selectionController()->resetSelectedLabels();

    return Ret(trackeditInteraction()->removeLabels(selectedLabelKeys, moveLabels));
}

muse::Ret TrackeditActionsController::labelCutMulti(bool moveLabels)
{
    auto selectedLabelKeys = labelsForInteraction();
    if (selectedLabelKeys.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackeditInteraction()->clearClipboard();
    labelCopyMulti();
    selectionController()->resetSelectedLabels();

    return Ret(trackeditInteraction()->removeLabels(selectedLabelKeys, moveLabels));
}

muse::Ret TrackeditActionsController::labelCopyMulti()
{
    return Ret(trackeditInteraction()->copyItems({}, labelsForInteraction()));
}

muse::Ret TrackeditActionsController::multiClipCut(bool moveClips)
{
    const ClipKeyList clips = clipsForInteraction();
    const LabelKeyList labels = labelsForInteraction();
    if (clips.empty() && labels.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->cutItems(clips, labels, moveClips));
}

muse::Ret TrackeditActionsController::rangeSelectionCut(bool moveClips)
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto selectedTracks = selectionController()->selectedTracks();
    secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
    secs_t selectedEndTime = selectionController()->dataSelectedEndTime();

    trackeditInteraction()->clearClipboard();
    const bool cut = trackeditInteraction()->cutItemDataIntoClipboard(selectedTracks, selectedStartTime, selectedEndTime, moveClips,
                                                                      true /*isRangeSelection*/);
    if (!cut) {
        return Ret(false);
    }

    selectionController()->resetDataSelection();
    return make_ok();
}

muse::Ret TrackeditActionsController::multiClipCopy()
{
    return Ret(trackeditInteraction()->copyItems(clipsForInteraction(), labelsForInteraction()));
}

muse::Ret TrackeditActionsController::rangeSelectionCopy()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto selectedTracks = selectionController()->selectedTracks();
    secs_t selectedStartTime = selectionController()->dataSelectedStartTime();
    secs_t selectedEndTime = selectionController()->dataSelectedEndTime();
    auto tracks = project->trackeditProject()->trackList();

    trackeditInteraction()->clearClipboard();

    bool copied = true;
    for (const auto& track : tracks) {
        if (std::find(selectedTracks.begin(), selectedTracks.end(), track.id) == selectedTracks.end()) {
            continue;
        }

        copied = trackeditInteraction()->copyContinuousTrackDataIntoClipboard(track.id, selectedStartTime, selectedEndTime) && copied;
    }

    return Ret(copied);
}

muse::Ret TrackeditActionsController::rangeSelectionDelete(bool moveClips)
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto selectedTracks = selectionController()->selectedTracks();
    auto selectedStartTime = selectionController()->dataSelectedStartTime();
    auto selectedEndTime = selectionController()->dataSelectedEndTime();

    if (selectedTracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const bool removed = trackeditInteraction()->removeTracksData(selectedTracks, selectedStartTime, selectedEndTime, moveClips);
    if (!removed) {
        return Ret(false);
    }

    selectionController()->resetDataSelection();
    return make_ok();
}

muse::Ret TrackeditActionsController::pasteDefault()
{
    switch (configuration()->pasteBehavior()) {
    case PasteBehavior::PasteOverlap:
        return pasteOverlap();
    case PasteBehavior::PasteInsert:
        switch (configuration()->pasteInsertBehavior()) {
        case PasteInsertBehavior::PasteInsert:
            return pasteInsert();
        case PasteInsertBehavior::PasteInsertRipple:
            return pasteInsertRipple();
        }
        break;
    }

    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::pasteOverlap()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto tracks = project->trackeditProject()->trackList();
    const double selectedStartTime = playbackState()->playbackPosition();

    if (selectedStartTime < 0) {
        return make_ret(Ret::Code::NotSupported);
    }

    const Ret ret = trackeditInteraction()->pasteFromClipboard(selectedStartTime, false);
    if (!ret && !ret.text().empty()) {
        interactive()->error(muse::trc("trackedit", "Paste error"), ret.text());
    }
    return ret;
}

muse::Ret TrackeditActionsController::pasteInsert()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto tracks = project->trackeditProject()->trackList();
    const double selectedStartTime = playbackState()->playbackPosition();

    if (selectedStartTime < 0) {
        return make_ret(Ret::Code::NotSupported);
    }

    const Ret ret = trackeditInteraction()->pasteFromClipboard(selectedStartTime, true);
    if (!ret && !ret.text().empty()) {
        interactive()->error(muse::trc("trackedit", "Paste error"), ret.text());
    }
    return ret;
}

muse::Ret TrackeditActionsController::pasteInsertRipple()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto tracks = project->trackeditProject()->trackList();
    const double selectedStartTime = playbackState()->playbackPosition();

    if (selectedStartTime < 0) {
        return make_ret(Ret::Code::NotSupported);
    }

    const Ret ret = trackeditInteraction()->pasteFromClipboard(selectedStartTime, false, true);
    if (!ret && !ret.text().empty()) {
        interactive()->error(muse::trc("trackedit", "Paste error"), ret.text());
    }
    return ret;
}

muse::Ret TrackeditActionsController::trackSplit(const TrackId& trackId)
{
    if (trackId == INVALID_TRACK) {
        return make_ret(Ret::Code::BadArgs);
    }

    return tracksSplitAt({ trackId }, { playbackState()->playbackPosition() });
}

muse::Ret TrackeditActionsController::tracksSplitAt(const TrackIdList& tracksIds, const std::vector<secs_t>& pivots)
{
    const auto prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    TrackIdList tracksIdsToSplit = tracksIds;
    muse::remove_if(tracksIdsToSplit, [&prj](const TrackId& trackId) {
        const std::optional<Track> track = prj->track(trackId);
        return !track.has_value() || track->type == TrackType::Label;
    });

    if (tracksIdsToSplit.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->splitTracksAt(tracksIdsToSplit, pivots));
}

muse::Ret TrackeditActionsController::splitClipsAtSilences(const ClipKeyList& clipKeys)
{
    if (clipKeys.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->splitClipsAtSilences(clipKeys));
}

muse::Ret TrackeditActionsController::splitRangeSelectionAtSilences(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->splitRangeSelectionAtSilences(tracksIds, begin, end));
}

muse::Ret TrackeditActionsController::splitRangeSelectionIntoNewTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->splitRangeSelectionIntoNewTracks(tracksIds, begin, end));
}

muse::Ret TrackeditActionsController::splitClipsIntoNewTracks(const ClipKeyList& clipKeys)
{
    if (clipKeys.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->splitClipsIntoNewTracks(clipKeys));
}

muse::Ret TrackeditActionsController::mergeSelectedOnTrack(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->mergeSelectedOnTracks(tracksIds, begin, end));
}

muse::Ret TrackeditActionsController::duplicateSelected(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->duplicateSelectedOnTracks(tracksIds, begin, end));
}

muse::Ret TrackeditActionsController::duplicateClips(const ClipKeyList& clipKeys)
{
    return Ret(trackeditInteraction()->duplicateClips(clipKeys));
}

muse::Ret TrackeditActionsController::splitCutSelected(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackeditInteraction()->clearClipboard();
    const bool cut = trackeditInteraction()->splitCutSelectedOnTracks(tracksIds, begin, end);
    if (!cut) {
        return Ret(false);
    }

    selectionController()->resetDataSelection();
    return make_ok();
}

muse::Ret TrackeditActionsController::splitDeleteSelected(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const bool deleted = trackeditInteraction()->splitDeleteSelectedOnTracks(tracksIds, begin, end);
    if (!deleted) {
        return Ret(false);
    }

    selectionController()->resetDataSelection();
    return make_ok();
}

muse::Ret TrackeditActionsController::deleteTracks()
{
    TrackIdList trackIds = selectionController()->selectedTracks();

    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->deleteTracks(trackIds));
}

muse::Ret TrackeditActionsController::duplicateTracks()
{
    TrackIdList trackIds = selectionController()->selectedTracks();

    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->duplicateTracks(trackIds));
}

muse::Ret TrackeditActionsController::moveTracksUp()
{
    TrackIdList trackIds = selectionController()->selectedTracks();

    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackeditInteraction()->moveTracks(trackIds, TrackMoveDirection::Up);
    return make_ok();
}

muse::Ret TrackeditActionsController::moveTracksDown()
{
    TrackIdList trackIds = selectionController()->selectedTracks();

    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackeditInteraction()->moveTracks(trackIds, TrackMoveDirection::Down);
    return make_ok();
}

muse::Ret TrackeditActionsController::moveTracksToTop()
{
    TrackIdList trackIds = selectionController()->selectedTracks();

    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackeditInteraction()->moveTracks(trackIds, TrackMoveDirection::Top);
    return make_ok();
}

muse::Ret TrackeditActionsController::moveTracksToBottom()
{
    TrackIdList trackIds = selectionController()->selectedTracks();

    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackeditInteraction()->moveTracks(trackIds, TrackMoveDirection::Bottom);
    return make_ok();
}

muse::Ret TrackeditActionsController::swapStereoChannels()
{
    const TrackIdList trackIds = selectionController()->selectedTracks();
    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->swapStereoChannels(trackIds));
}

muse::Ret TrackeditActionsController::mixStereoDownToMono()
{
    const TrackIdList trackIds = selectionController()->selectedTracks();
    if (trackIds.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->mixStereoTracksDownToMono(trackIds));
}

muse::Ret TrackeditActionsController::splitStereoToLR()
{
    const auto project = globalContext()->currentProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    if (selectedTracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    auto tracks = project->trackeditProject()->trackList();
    std::vector<TrackId> tracksIdsToSplit;
    for (const auto& track : tracks) {
        if (std::find(selectedTracks.begin(), selectedTracks.end(), track.id) == selectedTracks.end()) {
            continue;
        }

        tracksIdsToSplit.push_back(track.id);
    }

    return Ret(trackeditInteraction()->splitStereoTracksToLRMono(tracksIdsToSplit));
}

muse::Ret TrackeditActionsController::splitStereoToCenter()
{
    const auto project = globalContext()->currentProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    if (selectedTracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    auto tracks = project->trackeditProject()->trackList();
    std::vector<TrackId> tracksIdsToSplit;
    for (const auto& track : tracks) {
        if (std::find(selectedTracks.begin(), selectedTracks.end(), track.id) == selectedTracks.end()) {
            continue;
        }

        tracksIdsToSplit.push_back(track.id);
    }

    return Ret(trackeditInteraction()->splitStereoTracksToCenterMono(tracksIdsToSplit));
}

muse::Ret TrackeditActionsController::trimAudioOutsideSelection()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto selectedTracks = selectionController()->selectedTracks();
    auto selectedStartTime = selectionController()->dataSelectedStartTime();
    auto selectedEndTime = selectionController()->dataSelectedEndTime();
    auto tracks = project->trackeditProject()->trackList();

    if (selectedStartTime >= selectedEndTime) {
        return make_ret(Ret::Code::NotSupported);
    }

    std::vector<TrackId> tracksIdsToTrim;
    for (const auto& track : tracks) {
        if (std::find(selectedTracks.begin(), selectedTracks.end(), track.id) == selectedTracks.end()) {
            continue;
        }

        tracksIdsToTrim.push_back(track.id);
    }

    if (tracksIdsToTrim.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->trimTracksData(tracksIdsToTrim, selectedStartTime, selectedEndTime));
}

muse::Ret TrackeditActionsController::doGlobalSilence()
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        return silenceAudioSelection();
    }

    ClipKeyList selectedClips = selectionController()->selectedClips();
    if (selectedClips.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->silenceClips(selectedClips));
}

muse::Ret TrackeditActionsController::silenceAudioSelection()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    auto selectedTracks = selectionController()->selectedTracks();
    auto selectedStartTime = selectionController()->dataSelectedStartTime();
    auto selectedEndTime = selectionController()->dataSelectedEndTime();
    auto tracks = project->trackeditProject()->trackList();

    std::vector<TrackId> tracksIdsToSilence;
    for (const auto& track : tracks) {
        if (track.type == TrackType::Label || std::find(selectedTracks.begin(), selectedTracks.end(), track.id) == selectedTracks.end()) {
            continue;
        }

        tracksIdsToSilence.push_back(track.id);
    }

    if (tracksIdsToSilence.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->silenceTracksData(tracksIdsToSilence, selectedStartTime, selectedEndTime));
}

muse::Ret TrackeditActionsController::openClipPitchAndSpeed()
{
    auto selectedClips = clipsForInteraction();

    if (selectedClips.empty() || selectedClips.size() > 1) {
        return make_ret(Ret::Code::NotSupported);
    }

    const ClipKey& clipKey = selectedClips.front();
    commandDispatcher()->dispatch(projectscene::PROJECTSCENE_CLIP_PITCH_AND_SPEED_COMMAND, {
        { projectscene::PROJECTSCENE_CLIP_PITCH_AND_SPEED_TRACK_ID_PARAM, Val(static_cast<int64_t>(clipKey.trackId)) },
        { projectscene::PROJECTSCENE_CLIP_PITCH_AND_SPEED_CLIP_ID_PARAM, Val(static_cast<int64_t>(clipKey.itemId)) },
    });
    return make_ok();
}

muse::Ret TrackeditActionsController::groupItems()
{
    trackeditInteraction()->groupItems(itemsForInteraction());
    return make_ok();
}

muse::Ret TrackeditActionsController::ungroupItems()
{
    trackeditInteraction()->ungroupItems(itemsForInteraction());
    return make_ok();
}

muse::Ret TrackeditActionsController::selectNone()
{
    selectionController()->resetTimeSelection();
    selectionController()->resetDataSelection();
    selectionController()->resetSelectedClips();
    selectionController()->resetSelectedTracks();
    return make_ok();
}

muse::Ret TrackeditActionsController::selectAllTracks()
{
    auto prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    selectionController()->setSelectedTracks(prj->trackIdList());
    return make_ok();
}

muse::Ret TrackeditActionsController::selectLeftOfPlaybackPos()
{
    RetVal<Val> rv = interactive()->openSync(makePlaybackPosUri());
    if (!rv.ret) {
        return rv.ret;
    }

    secs_t playbackTime = playbackState()->playbackPosition();

    if (muse::RealIsEqualOrMore(rv.val.toDouble(), playbackTime)) {
        return make_ret(Ret::Code::NotSupported);
    }

    selectionController()->setDataSelectedStartTime(rv.val.toDouble(), true);
    selectionController()->setDataSelectedEndTime(playbackTime, true);
    return make_ok();
}

muse::Ret TrackeditActionsController::selectRightOfPlaybackPos()
{
    RetVal<Val> rv = interactive()->openSync(makePlaybackPosUri());
    if (!rv.ret) {
        return rv.ret;
    }

    secs_t playbackTime = playbackState()->playbackPosition();
    secs_t rightOfPlaybackValue = rv.val.toDouble();
    if (muse::RealIsEqualOrLess(rightOfPlaybackValue, playbackTime)) {
        return make_ret(Ret::Code::NotSupported);
    }

    //! NOTE: clamp to 2x size of project
    project::IAudacityProjectPtr prj = globalContext()->currentProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    secs_t maxTime = prj->trackeditProject()->totalTime().to_double() * 2;
    rightOfPlaybackValue = std::min(rightOfPlaybackValue, maxTime);

    selectionController()->setDataSelectedStartTime(playbackTime, true);
    selectionController()->setDataSelectedEndTime(rightOfPlaybackValue, true);
    return make_ok();
}

muse::Ret TrackeditActionsController::selectTrackStartToCursor()
{
    std::optional<secs_t> leftmostItemStartTime = selectionController()->selectedTracksStartTime();
    if (leftmostItemStartTime.has_value()) {
        selectionController()->setDataSelectedStartTime(leftmostItemStartTime.value(), true);
    } else {
        selectionController()->setDataSelectedStartTime(0.0, true);
    }

    selectionController()->setDataSelectedEndTime(playbackState()->playbackPosition(), true);
    return make_ok();
}

muse::Ret TrackeditActionsController::selectCursorToTrackEnd()
{
    std::optional<secs_t> rightmostItemEndTime = selectionController()->selectedTracksEndTime();
    if (!rightmostItemEndTime.has_value()) {
        //! NOTE: AU3 behavior
        return selectTrackStartToCursor();
    }

    selectionController()->setDataSelectedStartTime(playbackState()->playbackPosition(), true);
    selectionController()->setDataSelectedEndTime(rightmostItemEndTime.value(), true);
    return make_ok();
}

muse::Ret TrackeditActionsController::selectTrackStartToEnd()
{
    std::optional<secs_t> leftmostItemStartTime = selectionController()->selectedTracksStartTime();
    std::optional<secs_t> rightmostItemEndTime = selectionController()->selectedTracksEndTime();

    if (!leftmostItemStartTime.has_value() || !rightmostItemEndTime.has_value()) {
        return make_ret(Ret::Code::NotSupported);
    }

    selectionController()->setDataSelectedStartTime(leftmostItemStartTime.value(), true);
    selectionController()->setDataSelectedEndTime(rightmostItemEndTime.value(), true);
    return make_ok();
}

muse::Ret TrackeditActionsController::setSelection(const Params& params)
{
    if (!params.contains(TRACKEDIT_START_PARAM) || !params.contains(TRACKEDIT_END_PARAM)) {
        LOGE() << "set-selection missing required 'start' or 'end' param";
        return make_ret(Ret::Code::BadArgs);
    }

    const double startTime = params.at(TRACKEDIT_START_PARAM).toDouble();
    const double endTime = params.at(TRACKEDIT_END_PARAM).toDouble();
    if (startTime < 0.0 || endTime < startTime) {
        LOGE() << "set-selection invalid range: start=" << startTime << " end=" << endTime;
        return make_ret(Ret::Code::BadArgs);
    }

    applyTimeSelection({ startTime, endTime });
    return make_ok();
}

muse::Ret TrackeditActionsController::selectTrackByIndex(const Params& params)
{
    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    if (!params.contains(TRACKEDIT_TRACK_INDEX_PARAM)) {
        LOGE() << "select-track missing required 'trackIndex' param";
        return make_ret(Ret::Code::BadArgs);
    }

    const int trackIndex = params.at(TRACKEDIT_TRACK_INDEX_PARAM).toInt();
    auto ids = prj->trackIdList();
    if (trackIndex < 0 || trackIndex >= static_cast<int>(ids.size())) {
        return make_ret(Ret::Code::BadArgs);
    }

    applyTrackSelection({ ids[trackIndex] }, SelectTracksMode::Set);
    return make_ok();
}

muse::RetVal<TrackeditActionsController::TimeRange> TrackeditActionsController::resolveTimeSelection(double start, double end,
                                                                                                     SelectTimeRelativeTo relativeTo) const
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return RetVal<TimeRange>::make_ret(Ret::Code::NotSupported);
    }

    const double projectEnd = prj->totalTime().to_double();
    const auto [selectionStart, selectionEnd] = selectedRegion();

    double first = start;
    double second = end;
    switch (relativeTo) {
    case SelectTimeRelativeTo::ProjectStart:
        break;
    case SelectTimeRelativeTo::Project:
        second = projectEnd + end;
        break;
    case SelectTimeRelativeTo::ProjectEnd:
        first = projectEnd - start;
        second = projectEnd - end;
        break;
    case SelectTimeRelativeTo::SelectionStart:
        first = selectionStart + start;
        second = selectionStart + end;
        break;
    case SelectTimeRelativeTo::Selection:
        first = selectionStart + start;
        second = selectionEnd + end;
        break;
    case SelectTimeRelativeTo::SelectionEnd:
        first = selectionEnd - start;
        second = selectionEnd - end;
        break;
    }

    const auto [startTime, endTime] = std::minmax({ std::max(first, 0.0), std::max(second, 0.0) });
    return RetVal<TimeRange>::make_ok({ startTime, endTime });
}

muse::RetVal<TrackIdList> TrackeditActionsController::resolveTrackSelection(int first, int count, SelectTracksMode mode) const
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return RetVal<TrackIdList>::make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList ids = prj->trackIdList();
    if (first < 0 || count < 0 || first >= static_cast<int>(ids.size())) {
        LOGE() << "invalid track range, first: " << first << ", count: " << count << ", tracks: " << ids.size();
        return RetVal<TrackIdList>::make_ret(Ret::Code::BadArgs);
    }

    const size_t end = std::min(static_cast<size_t>(first) + static_cast<size_t>(count), ids.size());
    const TrackIdList inRange(ids.begin() + first, ids.begin() + end);
    const TrackIdList current = selectionController()->selectedTracks();
    const auto isInRange = [&inRange](const TrackId& id) { return muse::contains(inRange, id); };
    const auto isCurrent = [&current](const TrackId& id) { return muse::contains(current, id); };

    TrackIdList selected;
    switch (mode) {
    case SelectTracksMode::Set:
        selected = inRange;
        break;
    case SelectTracksMode::Add:
        std::ranges::copy_if(ids, std::back_inserter(selected), [&](const TrackId& id) { return isInRange(id) || isCurrent(id); });
        break;
    case SelectTracksMode::Remove:
        std::ranges::copy_if(current, std::back_inserter(selected), std::not_fn(isInRange));
        break;
    }

    return RetVal<TrackIdList>::make_ok(selected);
}

void TrackeditActionsController::applyTrackSelection(const TrackIdList& tracks, SelectTracksMode mode)
{
    if (mode == SelectTracksMode::Set) {
        selectionController()->resetSelectedClips();
        selectionController()->resetSelectedLabels();
    }

    selectionController()->setSelectedTracks(tracks, true);
}

void TrackeditActionsController::applyTimeSelection(const TimeRange& range)
{
    selectionController()->resetSelectedClips();
    selectionController()->resetSelectedLabels();
    selectionController()->setDataSelectedStartTime(range.first, true);
    selectionController()->setDataSelectedEndTime(range.second, true);
}

muse::Ret TrackeditActionsController::selectTime(const SelectTimeCommand& command)
{
    const RetVal<TimeRange> range = resolveTimeSelection(command.start, command.end, command.relativeTo);
    if (!range.ret) {
        return range.ret;
    }

    applyTimeSelection(range.val);
    return make_ok();
}

muse::Ret TrackeditActionsController::selectTracks(const SelectTracksCommand& command)
{
    const RetVal<TrackIdList> tracks = resolveTrackSelection(command.trackIndex, command.trackCount, command.mode);
    if (!tracks.ret) {
        return tracks.ret;
    }

    applyTrackSelection(tracks.val, command.mode);
    return make_ok();
}

muse::Ret TrackeditActionsController::select(const SelectCommand& command)
{
    const RetVal<TrackIdList> tracks = resolveTrackSelection(command.trackIndex, command.trackCount, command.mode);
    if (!tracks.ret) {
        return tracks.ret;
    }

    const RetVal<TimeRange> range = resolveTimeSelection(command.start, command.end, command.relativeTo);
    if (!range.ret) {
        return range.ret;
    }

    applyTrackSelection(tracks.val, command.mode);
    applyTimeSelection(range.val);
    return make_ok();
}

template<typename Item>
std::vector<Item> TrackeditActionsController::adjacentItems(const std::vector<Item>& searchedItems, const std::vector<Item>& selectedItems,
                                                            const TimeBounds& timeSelection, ItemStep step)
{
    const auto bounds = [](const Item& item) { return TimeBounds { item.startTime, item.endTime }; };
    const bool next = step == ItemStep::Next;

    const auto selectedBounds = selectedItems | std::views::transform(bounds);
    const TimeBounds anchor = selectedItems.empty() ? timeSelection
                              : next ? std::ranges::max(selectedBounds) : std::ranges::min(selectedBounds);

    auto beyondAnchor = searchedItems | std::views::transform(bounds) | std::views::filter([next, &anchor](const TimeBounds& itemBounds) {
        return next ? itemBounds > anchor : itemBounds < anchor;
    });
    if (std::ranges::empty(beyondAnchor)) {
        return {};
    }

    const TimeBounds target = next ? std::ranges::min(beyondAnchor) : std::ranges::max(beyondAnchor);

    std::vector<Item> result;
    std::ranges::copy_if(searchedItems, std::back_inserter(result), [&bounds, &target](const Item& item) {
        return bounds(item) == target;
    });
    return result;
}

TrackeditActionsController::TimeBounds TrackeditActionsController::selectedRegion() const
{
    if (selectionController()->timeSelectionIsEmpty()) {
        const double playhead = playbackState()->playbackPosition().to_double();
        return { playhead, playhead };
    }

    return { selectionController()->dataSelectedStartTime().to_double(), selectionController()->dataSelectedEndTime().to_double() };
}

muse::Ret TrackeditActionsController::selectAdjacentClip(ItemStep step)
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    const ClipKeyList selectedKeys = selectionController()->selectedClips();

    Clips selectedClips;
    Clips searchedClips;
    for (const TrackId& trackId : prj->trackIdList()) {
        const muse::async::NotifyList<Clip> clips = prj->clipList(trackId);
        std::ranges::copy_if(clips, std::back_inserter(selectedClips), [&selectedKeys](const Clip& clip) {
            return muse::contains(selectedKeys, clip.key);
        });
        if (selectedTracks.empty() || muse::contains(selectedTracks, trackId)) {
            std::ranges::copy(clips, std::back_inserter(searchedClips));
        }
    }

    const Clips targets = adjacentItems(searchedClips, selectedClips, selectedRegion(), step);
    if (targets.empty()) {
        LOGE() << "no " << (step == ItemStep::Next ? "next" : "previous") << " clip to select";
        return make_ret(Ret::Code::NotSupported);
    }

    ClipKeyList targetKeys;
    std::ranges::transform(targets, std::back_inserter(targetKeys), &Clip::key);

    selectionController()->resetDataSelection();
    selectionController()->resetSelectedLabels();
    selectionController()->setSelectedClips(targetKeys, true);
    trackNavigationController()->setFocus(TrackFocus::item(targetKeys.front()), false /*highlight*/);
    return make_ok();
}

muse::Ret TrackeditActionsController::selectAdjacentLabel(ItemStep step)
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    const LabelKeyList selectedKeys = selectionController()->selectedLabels();

    Labels selectedLabels;
    Labels searchedLabels;
    for (const TrackId& trackId : prj->trackIdList()) {
        const muse::async::NotifyList<Label> labels = prj->labelList(trackId);
        std::ranges::copy_if(labels, std::back_inserter(selectedLabels), [&selectedKeys](const Label& label) {
            return muse::contains(selectedKeys, label.key);
        });
        if (selectedTracks.empty() || muse::contains(selectedTracks, trackId)) {
            std::ranges::copy(labels, std::back_inserter(searchedLabels));
        }
    }

    const Labels targets = adjacentItems(searchedLabels, selectedLabels, selectedRegion(), step);
    if (targets.empty()) {
        LOGE() << "no " << (step == ItemStep::Next ? "next" : "previous") << " label to select";
        return make_ret(Ret::Code::NotSupported);
    }

    LabelKeyList targetKeys;
    std::ranges::transform(targets, std::back_inserter(targetKeys), &Label::key);

    selectionController()->resetDataSelection();
    selectionController()->resetSelectedClips();
    selectionController()->setSelectedLabels(targetKeys, true);
    trackNavigationController()->setFocus(TrackFocus::item(targetKeys.front()), false);
    return make_ok();
}

muse::Ret TrackeditActionsController::renameSelectedTracks(const RenameSelectedTracksCommand& command)
{
    const TrackIdList tracks = tracksForInteraction();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const muse::String title = muse::String::fromStdString(command.name);
    bool renamed = true;
    for (const TrackId trackId : tracks) {
        renamed = trackeditInteraction()->changeTrackTitle(trackId, title) && renamed;
    }
    return renamed ? make_ok() : Ret(false);
}

muse::Ret TrackeditActionsController::renameSelectedLabels(const RenameSelectedLabelsCommand& command)
{
    const LabelKeyList labels = labelsForInteraction();
    if (labels.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const muse::String title = muse::String::fromStdString(command.name);
    bool renamed = true;
    for (const LabelKey& labelKey : labels) {
        renamed = trackeditInteraction()->changeLabelTitle(labelKey, title) && renamed;
    }
    return renamed ? make_ok() : Ret(false);
}

muse::Ret TrackeditActionsController::moveCursorToClosestZeroCrossing()
{
    secs_t zeroCrossing = trackeditInteraction()->nearestZeroCrossing(playbackState()->playbackPosition());
    zeroCrossing = std::max(zeroCrossing.to_double(), 0.0);

    commandDispatcher()->dispatch(playback::PLAYBACK_SEEK_COMMAND, {
        { playback::PLAYBACK_SEEK_TIME_PARAM, Val(zeroCrossing) },
        { playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM, Val(false) },
    });
    return make_ok();
}

muse::Ret TrackeditActionsController::setClipColor(const Params& params)
{
    auto selectedClips = clipsForInteraction();
    if (selectedClips.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const trackedit::ClipColorIndex colorIndex = params.at(TRACKEDIT_COLOR_INDEX_PARAM, Val(trackedit::CLIP_COLOR_INDEX_NONE)).toInt();

    auto clipKey = selectedClips.front();
    const bool changed = trackeditInteraction()->changeClipColor(clipKey, colorIndex);
    if (!changed) {
        return Ret(false);
    }
    return make_ok();
}

muse::Ret TrackeditActionsController::setTrackColor(const Params& params)
{
    const auto tracks = selectionController()->selectedTracks();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const trackedit::ClipColorIndex colorIndex = params.at(TRACKEDIT_COLOR_INDEX_PARAM, Val(trackedit::CLIP_COLOR_INDEX_NONE)).toInt();

    const bool changed = trackeditInteraction()->changeTracksColor(tracks, colorIndex);
    if (!changed) {
        return Ret(false);
    }
    return make_ok();
}

muse::Ret TrackeditActionsController::setTrackFormat(const Params& params)
{
    const auto tracks = selectionController()->selectedTracks();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    if (!params.contains(TRACKEDIT_FORMAT_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    const int format = params.at(TRACKEDIT_FORMAT_PARAM).toInt();
    const bool changed = trackeditInteraction()->changeTracksFormat(tracks, static_cast<TrackFormat>(format));
    return Ret(changed);
}

muse::Ret TrackeditActionsController::setCustomTrackRate()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList tracks = selectionController()->selectedTracks();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackId focusedTrackId = trackNavigationController()->focusedTrack();
    const std::optional<Track> focused = project->trackeditProject()->track(focusedTrackId);
    if (!focused) {
        return make_ret(Ret::Code::NotSupported);
    }

    muse::UriQuery customRateUri("audacity://trackedit/custom_rate");
    customRateUri.addParam("title", muse::Val(muse::trc("trackedit", "Set rate")));
    customRateUri.addParam("rate", muse::Val(static_cast<int>(focused.value().rate)));

    RetVal<Val> rv = interactive()->openSync(customRateUri);
    if (rv.ret.code() != static_cast<int>(Ret::Code::Ok)) {
        return rv.ret;
    }

    const auto customRate = rv.val.toInt();
    if (customRate <= 0) {
        return make_ret(Ret::Code::BadArgs);
    }

    return Ret(trackeditInteraction()->changeTracksRate(tracks, customRate));
}

muse::Ret TrackeditActionsController::setTrackRate(const Params& params)
{
    const auto tracks = selectionController()->selectedTracks();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    if (!params.contains(TRACKEDIT_RATE_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    const int rate = params.at(TRACKEDIT_RATE_PARAM).toInt();
    const bool changed = trackeditInteraction()->changeTracksRate(tracks, rate);
    return Ret(changed);
}

muse::Ret TrackeditActionsController::resampleTracksToRate(const Params& params)
{
    if (!params.contains(TRACKEDIT_RATE_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    return resampleSelectedTracks(params.at(TRACKEDIT_RATE_PARAM).toInt());
}

muse::Ret TrackeditActionsController::toggleGlobalSpectrogramView()
{
    const auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return make_ret(Ret::Code::NotSupported);
    }

    const auto viewState = project->viewState();
    IF_ASSERT_FAILED(viewState) {
        return make_ret(Ret::Code::NotSupported);
    }

    const bool enablingGlobalSpectrogram = !viewState->globalSpectrogramToggleIsOn();
    if (enablingGlobalSpectrogram && viewState->clipGainAutomationEnabled().val) {
        viewState->setClipGainAutomationEnabled(false);
    }

    viewState->toggleGlobalSpectrogramView();
    return make_ok();
}

muse::Ret TrackeditActionsController::changeTrackView(const TrackId& trackId, TrackViewType trackView)
{
    const auto prj = globalContext()->currentProject();
    IF_ASSERT_FAILED(prj) {
        return make_ret(Ret::Code::NotSupported);
    }
    prj->viewState()->setTrackViewType(trackId, trackView);
    return make_ok();
}

muse::Ret TrackeditActionsController::addLabel()
{
    const muse::RetVal<LabelKey> newLabel = trackeditInteraction()->addLabelToSelection();
    if (!newLabel.ret) {
        return newLabel.ret;
    }

    tracksViewRequestsService()->requestLabelTitleEdit(newLabel.val);
    return make_ok();
}

muse::Ret TrackeditActionsController::addLabelWithText(const AddLabelWithTextCommand& command)
{
    const muse::RetVal<LabelKey> newLabel = trackeditInteraction()->addLabelToSelection();
    if (!newLabel.ret) {
        return newLabel.ret;
    }

    const muse::String title = muse::String::fromStdString(command.text);
    return trackeditInteraction()->changeLabelTitle(newLabel.val, title) ? make_ok() : Ret(false);
}

muse::Ret TrackeditActionsController::renameSelectedItem()
{
    const ClipKeyList clips = clipsForInteraction();
    const LabelKeyList labels = labelsForInteraction();
    if (clips.size() + labels.size() != 1) {
        return make_ret(Ret::Code::NotSupported);
    }

    if (clips.size() == 1 && clips.front().isValid()) {
        tracksViewRequestsService()->requestClipTitleEdit(clips.front());
        return make_ok();
    }

    if (labels.size() == 1 && labels.front().isValid()) {
        tracksViewRequestsService()->requestLabelTitleEdit(labels.front());
        return make_ok();
    }

    return make_ret(Ret::Code::NotSupported);
}

muse::Ret TrackeditActionsController::makeStereoTrack()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    const auto selectedTracks = selectionController()->selectedTracks();
    if (selectedTracks.size() != 1) {
        return make_ret(Ret::Code::NotSupported);
    }

    const std::optional<Track> selectedTrack = project->trackeditProject()->track(selectionController()->selectedTracks().front());
    if (!selectedTrack || selectedTrack->type != TrackType::Mono) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackList tracks = project->trackeditProject()->trackList();
    const auto it = std::find_if(tracks.begin(), tracks.end(),
                                 [&selectedTrack](const Track& track) { return track.id == selectedTrack->id; });

    if (it == tracks.end()) {
        return make_ret(Ret::Code::NotSupported);
    }

    const auto nextTrack = std::next(it);
    if ((nextTrack == tracks.end()) || nextTrack->type != TrackType::Mono) {
        return make_ret(Ret::Code::NotSupported);
    }

    return Ret(trackeditInteraction()->makeStereoTrack(selectedTrack->id, nextTrack->id));
}

muse::Ret TrackeditActionsController::resampleTracks()
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    if (selectedTracks.size() == 0) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackId focusedTrackId = trackNavigationController()->focusedTrack();
    const std::optional<Track> focused = project->trackeditProject()->track(focusedTrackId);
    if (!focused) {
        return make_ret(Ret::Code::NotSupported);
    }

    muse::UriQuery resampleUri("audacity://trackedit/custom_rate");

    muse::ValList availableSampleRates;
    for (const auto& rate : audioDriverController()->sampleRates()) {
        availableSampleRates.push_back(muse::Val(static_cast<int>(rate)));
    }
    resampleUri.addParam("availableRates", muse::Val(availableSampleRates));
    resampleUri.addParam("title", muse::Val(muse::trc("trackedit", "Resample track")));
    resampleUri.addParam("rate", muse::Val(static_cast<int>(focused.value().rate)));

    const RetVal<Val> rv = interactive()->openSync(resampleUri);
    if (rv.ret.code() != static_cast<int>(Ret::Code::Ok)) {
        return rv.ret;
    }

    return resampleSelectedTracks(rv.val.toInt());
}

muse::Ret TrackeditActionsController::resampleSelectedTracks(int rate)
{
    const TrackIdList tracks = selectionController()->selectedTracks();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    if (rate <= 0) {
        return make_ret(Ret::Code::BadArgs);
    }

    return Ret(trackeditInteraction()->resampleTracks(tracks, rate));
}

muse::Ret TrackeditActionsController::mixAndRender(bool toNewTrack)
{
    const ITrackeditProjectPtr project = globalContext()->currentTrackeditProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    const TrackIdList selectedTracks = selectionController()->selectedTracks();
    const TrackIdList tracks = utils::audibleAudioTracks(*project, selectedTracks.empty() ? project->trackIdList() : selectedTracks);
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    return trackeditInteraction()->mixAndRender(tracks, toNewTrack).ret;
}

void TrackeditActionsController::moveFocusedItem(secs_t timePositionOffset, int trackPositionOffset)
{
    tracksViewRequestsService()->requestItemMove(timePositionOffset, trackPositionOffset);
}

muse::Ret TrackeditActionsController::extendFocusedItemBoundaryLeft()
{
    const double stepSize = calculateStepSize();
    static bool completed = true;

    if (!labelsForInteraction().empty()) {
        trackeditInteraction()->stretchLabelsLeft(labelsForInteraction(), -stepSize, completed);
    } else if (!clipsForInteraction().empty()) {
        double minClipDuration = MIN_CLIP_WIDTH / zoomLevel();
        trackeditInteraction()->trimClipsLeft(clipsForInteraction(), -stepSize, minClipDuration, completed, UndoPushType::CONSOLIDATE);
    } else {
        commandDispatcher()->dispatch(projectscene::PROJECTSCENE_SELECTION_EXTEND_LEFT_COMMAND);
    }
    return make_ok();
}

muse::Ret TrackeditActionsController::extendFocusedItemBoundaryRight()
{
    const double stepSize = calculateStepSize();
    static bool completed = true;

    if (!labelsForInteraction().empty()) {
        trackeditInteraction()->stretchLabelsRight(labelsForInteraction(), stepSize, completed);
    } else if (!clipsForInteraction().empty()) {
        double minClipDuration = MIN_CLIP_WIDTH / zoomLevel();
        trackeditInteraction()->trimClipsRight(clipsForInteraction(), -stepSize, minClipDuration, completed, UndoPushType::CONSOLIDATE);
    } else {
        commandDispatcher()->dispatch(projectscene::PROJECTSCENE_SELECTION_EXTEND_RIGHT_COMMAND);
    }
    return make_ok();
}

muse::Ret TrackeditActionsController::reduceFocusedItemBoundaryLeft()
{
    const double stepSize = calculateStepSize();
    static bool completed = true;

    if (!labelsForInteraction().empty()) {
        trackeditInteraction()->stretchLabelsRight(labelsForInteraction(), -stepSize, completed);
    } else if (!clipsForInteraction().empty()) {
        double minClipDuration = MIN_CLIP_WIDTH / zoomLevel();
        trackeditInteraction()->trimClipsRight(clipsForInteraction(), stepSize, minClipDuration, completed, UndoPushType::CONSOLIDATE);
    } else {
        commandDispatcher()->dispatch(projectscene::PROJECTSCENE_SELECTION_CONTRACT_RIGHT_COMMAND);
    }
    return make_ok();
}

muse::Ret TrackeditActionsController::reduceFocusedItemBoundaryRight()
{
    const double stepSize = calculateStepSize();
    static bool completed = true;

    if (!labelsForInteraction().empty()) {
        trackeditInteraction()->stretchLabelsLeft(labelsForInteraction(), stepSize, completed);
    } else if (!clipsForInteraction().empty()) {
        double minClipDuration = MIN_CLIP_WIDTH / zoomLevel();
        trackeditInteraction()->trimClipsLeft(clipsForInteraction(), stepSize, minClipDuration, completed, UndoPushType::CONSOLIDATE);
    } else {
        commandDispatcher()->dispatch(projectscene::PROJECTSCENE_SELECTION_CONTRACT_LEFT_COMMAND);
    }
    return make_ok();
}

double TrackeditActionsController::zoomLevel() const
{
    auto project = globalContext()->currentProject();
    if (!project) {
        return 1.0;
    }

    auto viewState = project->viewState();
    if (!viewState) {
        return 1.0;
    }

    return viewState->zoomState().zoom;
}

double TrackeditActionsController::calculateStepSize() const
{
    double zoom = zoomLevel();
    if (zoom <= 0.0) {
        return 1.0;
    }
    return 10.0 / zoom;
}

au::trackedit::TrackId TrackeditActionsController::resolvePreviousTrackIdForMove(const TrackId& trackId) const
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return INVALID_TRACK;
    }

    std::vector<Track> trackList = prj->trackList();
    TrackId lastLabelTrackId = INVALID_TRACK;
    TrackId lastWaveTrackId = INVALID_TRACK;

    for (const Track& track : trackList) {
        bool isLabelTrack = track.type == TrackType::Label;

        if (track.id == trackId) {
            return track.type == TrackType::Label ? lastLabelTrackId : lastWaveTrackId;
        }

        if (isLabelTrack) {
            lastLabelTrackId = track.id;
        } else {
            lastWaveTrackId = track.id;
        }
    }

    return INVALID_TRACK;
}

au::trackedit::TrackId TrackeditActionsController::resolveNextTrackIdForMove(const TrackId& trackId) const
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return INVALID_TRACK;
    }

    std::vector<Track> trackList = prj->trackList();

    for (size_t i = 0; i < trackList.size(); ++i) {
        const Track& track = trackList[i];

        if (track.id != trackId) {
            continue;
        }

        bool isLabelTrack = track.type == TrackType::Label;

        while (++i < trackList.size()) {
            const Track& nextTrack = trackList[i];
            if (isLabelTrack && nextTrack.type == TrackType::Label) {
                return nextTrack.id;
            } else if (!isLabelTrack && nextTrack.type != TrackType::Label) {
                return nextTrack.id;
            }
        }
    }

    return INVALID_TRACK;
}

au::context::IPlaybackStatePtr TrackeditActionsController::playbackState() const
{
    return globalContext()->playbackState();
}
