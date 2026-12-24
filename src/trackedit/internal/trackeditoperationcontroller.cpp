/*
 * Audacity: A Digital Audio Editor
 */

#include "trackeditoperationcontroller.h"

#include "projectscene/projectscenecommands.h"

#include "trackediterrors.h"
#include "trackeditutils.h"

#include "framework/global/containers.h"
#include "framework/global/defer.h"

#include <unordered_set>

namespace au::trackedit {
TrackeditOperationController::TrackeditOperationController(const muse::modularity::ContextPtr& ctx,
                                                           std::unique_ptr<IUndoManager> undoManager)
    : muse::Contextable(ctx), m_undoManager{std::move(undoManager)} {}

secs_t TrackeditOperationController::clipStartTime(const ClipKey& clipKey) const
{
    return clipsInteraction()->clipStartTime(clipKey);
}

secs_t TrackeditOperationController::clipEndTime(const ClipKey& clipKey) const
{
    return clipsInteraction()->clipEndTime(clipKey);
}

bool TrackeditOperationController::changeClipStartTime(const ClipKey& clipKey, secs_t newStartTime, bool completed)
{
    return clipsInteraction()->changeClipStartTime(clipKey, newStartTime, completed);
}

muse::async::Channel<ClipKey, secs_t /*newStartTime*/, bool /*completed*/> TrackeditOperationController::clipStartTimeChanged() const
{
    return clipsInteraction()->clipStartTimeChanged();
}

bool TrackeditOperationController::trimTracksData(const std::vector<trackedit::TrackId>& tracksIds, secs_t begin, secs_t end)
{
    if (tracksInteraction()->trimTracksData(tracksIds, begin, end)) {
        projectHistory()->pushHistoryState(
            //: History entry. %1 and %2 are positions in seconds
            muse::qtrc("trackedit", "Trim selected audio tracks from %1 seconds to %2 seconds")
            .arg(begin.to_double()).arg(end.to_double()).toStdString(),
            muse::trc("trackedit", "Trim Audio"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::silenceTracksData(const std::vector<trackedit::TrackId>& tracksIds, secs_t begin, secs_t end)
{
    if (tracksInteraction()->silenceTracksData(tracksIds, begin, end)) {
        projectHistory()->pushHistoryState(
            //: History entry. %1 and %2 are positions in seconds
            muse::qtrc("trackedit", "Silenced selected tracks from %1 seconds to %2 seconds")
            .arg(begin.to_double()).arg(end.to_double()).toStdString(),
            muse::trc("trackedit", "Silence"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::silenceClips(const ClipKeyList& clipKeyList)
{
    bool anySilenced = false;
    for (const auto& clipKey : clipKeyList) {
        const secs_t begin = clipsInteraction()->clipStartTime(clipKey);
        const secs_t end = clipsInteraction()->clipEndTime(clipKey);
        if (tracksInteraction()->silenceTracksData({ clipKey.trackId }, begin, end)) {
            anySilenced = true;
        }
    }

    if (anySilenced) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Silenced selected clips"), muse::trc("trackedit", "Silence"));
    }
    return anySilenced;
}

bool TrackeditOperationController::changeTrackTitle(const trackedit::TrackId trackId, const muse::String& title)
{
    if (tracksInteraction()->changeTrackTitle(trackId, title)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Track Title"), muse::trc("trackedit", "Changed Track Title"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::setTrackInstrument(const trackedit::TrackId trackId, const muse::String& instrumentRef)
{
    if (tracksInteraction()->setTrackInstrument(trackId, instrumentRef)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Instrument"), muse::trc("trackedit", "Changed instrument"));
        return true;
    }
    return false;
}
bool TrackeditOperationController::createMidiRegion(const trackedit::TrackId trackId, double startTime, double duration)
{
    if (tracksInteraction()->createMidiRegion(trackId, startTime, duration)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Create MIDI region"), muse::trc("trackedit", "Create MIDI region"));
        return true;
    }
    return false;
}


muse::RetVal<muse::String> TrackeditOperationController::importSoundFont(const std::string& filePath)
{
    return tracksInteraction()->importSoundFont(filePath);
}

muse::RetVal<muse::String> TrackeditOperationController::createCustomTone(const std::string& name, const CustomToneParams& params, const std::string& colorHex)
{
    return tracksInteraction()->createCustomTone(name, params, colorHex);
}

bool TrackeditOperationController::changeClipTitle(const ClipKey& clipKey, const muse::String& newTitle)
{
    if (clipsInteraction()->changeClipTitle(clipKey, newTitle)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Clip Title"), muse::trc("trackedit", "Changed clip title"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::changeClipPitch(const ClipKey& clipKey, int pitch)
{
    if (clipsInteraction()->changeClipPitch(clipKey, pitch)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Pitch Shift"), muse::trc("trackedit", "Changed Pitch Shift"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::resetClipPitch(const ClipKey& clipKey)
{
    if (clipsInteraction()->resetClipPitch(clipKey)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Reset Clip Pitch"), muse::trc("trackedit", "Reset Clip Pitch"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::changeClipSpeed(const ClipKey& clipKey, double speed)
{
    if (clipsInteraction()->changeClipSpeed(clipKey, speed)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed Speed"), muse::trc("trackedit", "Changed Speed"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::resetClipSpeed(const ClipKey& clipKey)
{
    if (clipsInteraction()->resetClipSpeed(clipKey)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Reset Clip Speed"), muse::trc("trackedit", "Reset Clip Speed"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::changeClipColor(const ClipKey& clipKey, ClipColorIndex colorIndex)
{
    return clipsInteraction()->changeClipColor(clipKey, colorIndex);
}

bool TrackeditOperationController::changeClipFadeIn(const ClipKey& clipKey, secs_t duration, bool completed)
{
    if (!clipsInteraction()->changeClipFadeIn(clipKey, duration)) {
        return false;
    }
    if (completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed fade in"),
                                           muse::trc("trackedit", "Changed fade in"));
    }
    return true;
}

bool TrackeditOperationController::changeClipFadeOut(const ClipKey& clipKey, secs_t duration, bool completed)
{
    if (!clipsInteraction()->changeClipFadeOut(clipKey, duration)) {
        return false;
    }
    if (completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed fade out"),
                                           muse::trc("trackedit", "Changed fade out"));
    }
    return true;
}

bool TrackeditOperationController::changeClipFadeInType(const ClipKey& clipKey, FadeType type, bool completed)
{
    if (!clipsInteraction()->changeClipFadeInType(clipKey, type)) {
        return false;
    }
    if (completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed fade in type"),
                                           muse::trc("trackedit", "Changed fade in type"));
    }
    return true;
}

bool TrackeditOperationController::changeClipFadeOutType(const ClipKey& clipKey, FadeType type, bool completed)
{
    if (!clipsInteraction()->changeClipFadeOutType(clipKey, type)) {
        return false;
    }
    if (completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed fade out type"),
                                           muse::trc("trackedit", "Changed fade out type"));
    }
    return true;
}

bool TrackeditOperationController::changeTracksColor(const TrackIdList& tracksIds, ClipColorIndex colorIndex)
{
    if (tracksInteraction()->changeTracksColor(tracksIds, colorIndex)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed track color"), muse::trc("trackedit", "Changed track color"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::changeClipOptimizeForVoice(const ClipKey& clipKey, bool optimize)
{
    return clipsInteraction()->changeClipOptimizeForVoice(clipKey, optimize);
}

bool TrackeditOperationController::resetClipPitchAndSpeed(const ClipKey& clipKey)
{
    const bool pitchOk = clipsInteraction()->resetClipPitch(clipKey);
    const bool speedOk = clipsInteraction()->resetClipSpeed(clipKey);
    if (pitchOk || speedOk) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Reset Clip Pitch and Speed"),
                                           muse::trc("trackedit", "Reset Clip Pitch and Speed"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::renderClipPitchAndSpeed(const ClipKey& clipKey)
{
    if (clipsInteraction()->renderClipPitchAndSpeed(clipKey)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Rendered time-stretched audio"), muse::trc("trackedit", "Render"));
        return true;
    }
    return false;
}

void TrackeditOperationController::clearClipboard()
{
    clipboard()->clearTrackData();
}

muse::Ret TrackeditOperationController::pasteFromClipboard(secs_t begin, bool moveClips, bool moveAllTracks)
{
    auto modifiedState = false;
    muse::Ret ret;
    const auto paths = clipboard()->systemClipboardFilePaths();
    const bool pastingFromSystemClipboard = !paths.empty();

    bool recreateRangeSelection = false;
    secs_t pastedDataEndTime = 0.0;

    if (pastingFromSystemClipboard) {
        ret = importer()->importFromSystemClipboard(paths, begin);
        commandDispatcher()->dispatch(projectscene::PROJECTSCENE_CENTER_VIEW_ON_PLAYHEAD_COMMAND, {
                { projectscene::PROJECTSCENE_CENTER_VIEW_ON_PLAYHEAD_ONLY_IF_NOT_VISIBLE_PARAM, muse::Val(true) },
            });
    } else {
        const std::vector<ITrackDataPtr> trackData = clipboard()->trackDataCopy();
        for (const ITrackDataPtr& data : trackData) {
            pastedDataEndTime = std::max(pastedDataEndTime, data->endTime());
        }
        recreateRangeSelection = clipboard()->isRangeSelectionCopy();

        ret = tracksInteraction()->paste(trackData, begin, moveClips, moveAllTracks,
                                         clipboard()->isMultiSelectionCopy(), modifiedState);
    }

    if (ret) {
        //! NOTE Importing files pushes its own "Import" history state
        if (!pastingFromSystemClipboard) {
            projectHistory()->pushHistoryState(muse::trc("trackedit", "Pasted from the clipboard"), muse::trc("trackedit", "Paste"));
        }

        if (recreateRangeSelection) {
            selectionController()->setDataSelectedStartTime(begin, true);
            selectionController()->setDataSelectedEndTime(begin + pastedDataEndTime, true);
        }
    } else if (modifiedState) {
        projectHistory()->rollbackState();
        globalContext()->currentTrackeditProject()->reload();
    }
    return ret;
}

bool TrackeditOperationController::cutClipIntoClipboard(const ClipKey& clipKey)
{
    clipboard()->clearSystemClipboard();
    ITrackDataPtr data = clipsInteraction()->cutClip(clipKey);
    if (!data) {
        return false;
    }
    clipboard()->addTrackData(std::move(data));
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Cut to the clipboard"), muse::trc("trackedit", "Cut"));
    return true;
}

bool TrackeditOperationController::cutItemDataIntoClipboard(const TrackIdList& tracksIds, secs_t begin, secs_t end, bool moveClips,
                                                            bool isRangeSelection)
{
    clipboard()->clearSystemClipboard();
    std::vector<ITrackDataPtr> tracksData;
    for (const auto& trackId : tracksIds) {
        const auto data = tracksInteraction()->cutTrackData(trackId, begin, end, moveClips);
        if (!data) {
            return false;
        }
        tracksData.push_back(std::move(data));
    }
    for (auto& trackData : tracksData) {
        clipboard()->addTrackData(std::move(trackData));
    }
    clipboard()->setRangeSelectionCopy(isRangeSelection);
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Cut to the clipboard"), muse::trc("trackedit", "Cut"));
    return true;
}

bool TrackeditOperationController::copyClipIntoClipboard(const ClipKey& clipKey)
{
    clipboard()->clearSystemClipboard();
    ITrackDataPtr data = clipsInteraction()->copyClip(clipKey);
    if (!data) {
        return false;
    }
    clipboard()->addTrackData(std::move(data));
    return true;
}

bool TrackeditOperationController::copyNonContinuousTrackDataIntoClipboard(const TrackId trackId, const TrackItemKeyList& itemKeys,
                                                                           secs_t offset)
{
    clipboard()->clearSystemClipboard();
    ITrackDataPtr data = tracksInteraction()->copyNonContinuousTrackData(trackId, itemKeys, offset);
    if (!data) {
        return false;
    }
    clipboard()->addTrackData(std::move(data));
    if (itemKeys.size() > 1) {
        clipboard()->setMultiSelectionCopy(true);
    }
    return true;
}

bool TrackeditOperationController::copyContinuousTrackDataIntoClipboard(const TrackId trackId, secs_t begin, secs_t end)
{
    clipboard()->clearSystemClipboard();
    ITrackDataPtr data = tracksInteraction()->copyContinuousTrackData(trackId, begin, end);
    if (!data) {
        return false;
    }
    clipboard()->addTrackData(std::move(data));
    clipboard()->setRangeSelectionCopy(true);
    return true;
}

bool TrackeditOperationController::removeClip(const ClipKey& clipKey)
{
    if (const std::optional<TimeSpan> span = clipsInteraction()->removeClip(clipKey)) {
        pushProjectHistoryDeleteState(span->start(), span->duration());
        return true;
    }
    return false;
}

bool TrackeditOperationController::removeClips(const ClipKeyList& clipKeyList, bool moveClips)
{
    if (clipsInteraction()->removeClips(clipKeyList, moveClips)) {
        bool hasLabels = isLabelsSelected();
        if (hasLabels) {
            labelsInteraction()->removeLabels(selectedLabels(), moveClips);
        }

        const std::string msg
            = hasLabels ? muse::trc("trackedit", "Remove multiple items") : muse::trc("trackedit", "Remove multiple clips");
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Remove"), msg);
        return true;
    }
    return false;
}

bool TrackeditOperationController::removeTracksData(const TrackIdList& tracksIds, secs_t begin, secs_t end, bool moveClips)
{
    if (tracksInteraction()->removeTracksData(tracksIds, begin, end, moveClips)) {
        //: Undo history entry name; shown after Undo and Redo in the Edit menu
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Delete"), muse::trc("trackedit", "Delete and close gap"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::removeTracksDataInSpans(const TrackIdList& tracksIds, const std::vector<TimeSpan>& spans,
                                                           bool moveClips)
{
    if (!doRemoveTracksDataInSpans(tracksIds, spans, moveClips)) {
        return false;
    }

    //: Undo history entry name; shown after Undo and Redo in the Edit menu
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Delete"), muse::trc("trackedit", "Delete and close gap"));
    return true;
}

bool TrackeditOperationController::doRemoveTracksDataInSpans(const TrackIdList& tracksIds, const std::vector<TimeSpan>& spans,
                                                             bool moveClips)
{
    const std::vector<TimeSpan> merged = utils::mergedTimeSpans(spans);
    if (merged.empty()) {
        return false;
    }

    for (auto span = merged.rbegin(); span != merged.rend(); ++span) {
        if (!tracksInteraction()->removeTracksData(tracksIds, span->start(), span->end(), moveClips)) {
            projectHistory()->rollbackState();
            return false;
        }
    }
    return true;
}

muse::RetVal<ClipKeyList> TrackeditOperationController::moveClips(const ClipKeyList& clipKeyList, secs_t timePositionOffset,
                                                                  int trackPositionOffset)
{
    const auto result = moveItems(clipKeyList, selectedLabels(), timePositionOffset, trackPositionOffset);
    return result.ret ? muse::RetVal<ClipKeyList>::make_ok(result.val.clips) : muse::RetVal<ClipKeyList>::make_ret(result.ret);
}

muse::RetVal<ItemKeys> TrackeditOperationController::moveItems(
    const ClipKeyList& clips, const LabelKeyList& labels, secs_t timeOffset, int trackOffset)
{
    for (const ClipKey& key : clips) {
        timeOffset = std::max(timeOffset, -clipsInteraction()->clipStartTime(key));
    }
    const auto project = globalContext()->currentTrackeditProject();
    for (const LabelKey& key : labels) {
        const Label label = project->label(key);
        if (label.isValid()) {
            timeOffset = std::max(timeOffset, secs_t(-label.startTime));
        }
    }

    //! NOTE The mixdown question opens a dialog, which cancels the drag's mouse grab; that
    //! cancel must not roll the project back underneath the move that is still running
    m_movingItems = true;
    const muse::Defer movingItemsDone([this] { m_movingItems = false; });

    const auto selection = selectionController();

    // Move notifications must not expose selection keys whose items have already changed tracks.
    selection->setSelectedItems({}, false);

    const auto rollback = [&](const muse::Ret& error) {
        projectHistory()->rollbackState();
        project->reload();
        return muse::RetVal<ItemKeys>::make_ret(error);
    };

    ItemKeys moved;
    if (!labels.empty()) {
        const auto result = labelsInteraction()->moveLabels(labels, timeOffset, trackOffset);
        if (!result.ret) {
            return rollback(result.ret);
        }
        moved.labels = result.val;
    }
    if (!clips.empty()) {
        const auto result = clipsInteraction()->moveClips(clips, timeOffset, trackOffset);
        if (!result.ret) {
            return rollback(result.ret);
        }
        moved.clips = result.val;
    }

    selection->setSelectedItems(ItemKeys { moved.clips, moved.labels }, true);

    std::string description;
    std::string action;
    if (!clips.empty() && !labels.empty()) {
        description = muse::trc("trackedit", "Items moved");
        action = muse::trc("trackedit", "Move items");
    } else if (!clips.empty()) {
        description = muse::trc("trackedit", "Clip moved");
        action = muse::trc("trackedit", "Move clip");
    } else {
        description = muse::trc("trackedit", "Label moved");
        action = muse::trc("trackedit", "Move label");
    }
    projectHistory()->pushHistoryState(description, action);
    return muse::RetVal<ItemKeys>::make_ok(moved);
}

bool TrackeditOperationController::moveRangeSelection(secs_t timePositionOffset, bool completed)
{
    const ItemKeys items = withWholeGroups({ selectionController()->clipsIntersectingRangeSelection(),
                                             selectionController()->labelsIntersectingRangeSelection() });
    if (items.empty()) {
        return false;
    }

    const secs_t offset = clampRangeMoveOffset(items, timePositionOffset);

    clipsInteraction()->changeClipsStartTime(items.clips, offset, completed);

    if (!items.labels.empty()) {
        labelsInteraction()->moveLabels(items.labels, offset, 0);
    }

    selectionController()->setDataSelectedStartTime(
        selectionController()->dataSelectedStartTime() + offset, false);
    selectionController()->setDataSelectedEndTime(
        selectionController()->dataSelectedEndTime() + offset, false);

    if (completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Items moved"), muse::trc("trackedit", "Move items"));
    }

    return true;
}

ItemKeys TrackeditOperationController::rangeSelectionMoveItems() const
{
    return withWholeGroups({ selectionController()->clipsIntersectingRangeSelection(),
                             selectionController()->labelsIntersectingRangeSelection() });
}

ItemKeys TrackeditOperationController::withWholeGroups(const ItemKeys& items) const
{
    std::unordered_set<int64_t> groupIds;
    for (const ClipKey& clipKey : items.clips) {
        groupIds.insert(clipsInteraction()->clipGroupId(clipKey));
    }
    for (const LabelKey& labelKey : items.labels) {
        groupIds.insert(labelsInteraction()->labelGroupId(labelKey));
    }
    groupIds.erase(NO_GROUP_ID);

    ItemKeys result = items;
    for (const int64_t groupId : groupIds) {
        const ItemKeys group = itemsInGroup(groupId);
        for (const ClipKey& clipKey : group.clips) {
            if (!muse::contains(result.clips, clipKey)) {
                result.clips.push_back(clipKey);
            }
        }
        for (const LabelKey& labelKey : group.labels) {
            if (!muse::contains(result.labels, labelKey)) {
                result.labels.push_back(labelKey);
            }
        }
    }

    return result;
}

secs_t TrackeditOperationController::clampRangeMoveOffset(const ItemKeys& items, secs_t offset) const
{
    for (const ClipKey& clipKey : items.clips) {
        const secs_t startTime = clipsInteraction()->clipStartTime(clipKey);
        if (startTime + offset < 0.0) {
            offset = -startTime;
        }
    }

    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    for (const LabelKey& labelKey : items.labels) {
        const Label label = prj->label(labelKey);
        if (label.isValid() && label.startTime + offset < 0.0) {
            offset = -label.startTime;
        }
    }

    const secs_t dataSelStart = selectionController()->dataSelectedStartTime();
    if (dataSelStart + offset < 0.0) {
        offset = -dataSelStart;
    }

    return offset;
}

void TrackeditOperationController::cancelItemDragEdit()
{
    if (m_movingItems || !projectHistory()->interactionOngoing()) {
        return;
    }
    labelsInteraction()->resetLabelStretchState();
    m_boundaryEditChanged = false;
    projectHistory()->rollbackState();
    globalContext()->currentTrackeditProject()->reload();
}

bool TrackeditOperationController::splitTracksAt(const TrackIdList& tracksIds, std::vector<secs_t> pivots)
{
    if (tracksInteraction()->splitTracksAt(tracksIds, pivots)) {
        //: Undo history entry name; shown after Undo and Redo in the Edit menu
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Split"), muse::trc("trackedit", "Split"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::splitClipsAtSilences(const ClipKeyList& clipKeyList)
{
    if (clipsInteraction()->splitClipsAtSilences(clipKeyList)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Split clips at silence"), muse::trc("trackedit", "Split at silence"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::splitRangeSelectionAtSilences(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksInteraction()->splitRangeSelectionAtSilences(tracksIds, begin, end)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Split clips at silence"), muse::trc("trackedit", "Split at silence"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::splitRangeSelectionIntoNewTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksInteraction()->splitRangeSelectionIntoNewTracks(tracksIds, begin, end)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Split into new track"), muse::trc("trackedit", "Split into new track"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::splitClipsIntoNewTracks(const ClipKeyList& clipKeyList)
{
    if (clipsInteraction()->splitClipsIntoNewTracks(clipKeyList)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Split into new track"), muse::trc("trackedit", "Split into new track"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::mergeSelectedOnTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksInteraction()->mergeSelectedOnTracks(tracksIds, begin, end)) {
        const secs_t duration = end - begin;
        pushProjectHistoryJoinState(begin, duration);
        return true;
    }
    return false;
}

bool TrackeditOperationController::duplicateSelectedOnTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end)
{
    if (tracksInteraction()->duplicateSelectedOnTracks(tracksIds, begin, end)) {
        pushProjectHistoryDuplicateState();
        return true;
    }
    return false;
}

bool TrackeditOperationController::duplicateClip(const ClipKey& clipKey)
{
    return clipsInteraction()->duplicateClip(clipKey);
}

bool TrackeditOperationController::duplicateClips(const ClipKeyList& clipKeyList)
{
    if (clipsInteraction()->duplicateClips(clipKeyList)) {
        pushProjectHistoryDuplicateState();
        return true;
    }
    return false;
}

bool TrackeditOperationController::clipSplitCut(const ClipKey& clipKey)
{
    ITrackDataPtr data = clipsInteraction()->clipSplitCut(clipKey);
    if (!data) {
        return false;
    }
    clipboard()->addTrackData(std::move(data));
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Split-cut to the clipboard"), muse::trc("trackedit", "Split cut"));
    return true;
}

bool TrackeditOperationController::clipSplitDelete(const ClipKey& clipKey)
{
    if (clipsInteraction()->clipSplitDelete(clipKey)) {
        pushProjectHistorySplitDeleteState();
        return true;
    }
    return false;
}

bool TrackeditOperationController::splitCutSelectedOnTracks(const TrackIdList tracksIds, secs_t begin, secs_t end)
{
    std::vector<ITrackDataPtr> tracksData = tracksInteraction()->splitCutSelectedOnTracks(tracksIds, begin, end);
    if (tracksData.empty()) {
        return false;
    }
    for (auto& trackData : tracksData) {
        clipboard()->addTrackData(std::move(trackData));
    }
    clipboard()->setRangeSelectionCopy(true);
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Split-cut to the clipboard"), muse::trc("trackedit", "Split cut"));
    return true;
}

bool TrackeditOperationController::splitDeleteSelectedOnTracks(const TrackIdList tracksIds, secs_t begin, secs_t end)
{
    if (tracksInteraction()->splitDeleteSelectedOnTracks(tracksIds, begin, end)) {
        pushProjectHistorySplitDeleteState();
        return true;
    }
    return false;
}

bool TrackeditOperationController::accumulateBoundaryEdit(bool changed, bool completed)
{
    m_boundaryEditChanged = m_boundaryEditChanged || changed;
    const bool gestureChanged = m_boundaryEditChanged;
    if (completed) {
        m_boundaryEditChanged = false;
    }
    return gestureChanged;
}

bool TrackeditOperationController::trimClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                                                 UndoPushType type)
{
    const auto labelKeys = selectedLabels();
    deltaSec = clampShrinkDeltaToLabels(deltaSec, labelKeys);

    const std::optional<secs_t> edgeMovementDelta = clipsInteraction()->trimClipsLeft(clipKeyList, deltaSec, minClipDuration, completed);
    const bool changed = edgeMovementDelta.has_value();

    bool hasLabels = isLabelsSelected();
    if (hasLabels && (changed || completed)) {
        labelsInteraction()->stretchLabelsLeft(labelKeys, edgeMovementDelta.value_or(0.0), completed);
    }

    const bool gestureChanged = accumulateBoundaryEdit(changed, completed);
    if (completed && gestureChanged) {
        std::string msg = hasLabels ? muse::trc("trackedit", "Trim items left") : muse::trc("trackedit", "Trim clip left");
        //: Undo history entry name; shown after Undo and Redo in the Edit menu
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Trim"), msg, type);
    }
    return gestureChanged;
}

bool TrackeditOperationController::trimClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                                                  UndoPushType type)
{
    const auto labelKeys = selectedLabels();
    deltaSec = clampShrinkDeltaToLabels(deltaSec, labelKeys);

    const std::optional<secs_t> edgeMovementDelta = clipsInteraction()->trimClipsRight(clipKeyList, deltaSec, minClipDuration, completed);
    const bool changed = edgeMovementDelta.has_value();

    bool hasLabels = isLabelsSelected();
    if (hasLabels && (changed || completed)) {
        labelsInteraction()->stretchLabelsRight(labelKeys, edgeMovementDelta.value_or(0.0), completed);
    }

    const bool gestureChanged = accumulateBoundaryEdit(changed, completed);
    if (completed && gestureChanged) {
        std::string msg = hasLabels ? muse::trc("trackedit", "Trim items right") : muse::trc("trackedit", "Trim clip right");
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Trim"), msg, type);
    }
    return gestureChanged;
}

bool TrackeditOperationController::stretchClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                                                    UndoPushType type)
{
    const auto labelKeys = selectedLabels();
    deltaSec = clampShrinkDeltaToLabels(deltaSec, labelKeys);

    const std::optional<secs_t> edgeMovementDelta = clipsInteraction()->stretchClipsLeft(clipKeyList, deltaSec, minClipDuration, completed);
    const bool changed = edgeMovementDelta.has_value();

    bool hasLabels = isLabelsSelected();
    if (hasLabels && (changed || completed)) {
        labelsInteraction()->stretchLabelsLeft(labelKeys, edgeMovementDelta.value_or(0.0), completed);
    }

    const bool gestureChanged = accumulateBoundaryEdit(changed, completed);
    if (completed && gestureChanged) {
        auto [longDesc, msg] = stretchHistoryDescriptions(clipKeyList, hasLabels, true);
        projectHistory()->pushHistoryState(longDesc, msg, type);
    }

    return gestureChanged;
}

bool TrackeditOperationController::stretchClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration,
                                                     bool completed,
                                                     UndoPushType type)
{
    const auto labelKeys = selectedLabels();
    deltaSec = clampShrinkDeltaToLabels(deltaSec, labelKeys);

    const std::optional<secs_t> edgeMovementDelta
        = clipsInteraction()->stretchClipsRight(clipKeyList, deltaSec, minClipDuration, completed);
    const bool changed = edgeMovementDelta.has_value();

    bool hasLabels = isLabelsSelected();
    if (hasLabels && (changed || completed)) {
        labelsInteraction()->stretchLabelsRight(labelKeys, edgeMovementDelta.value_or(0.0), completed);
    }

    const bool gestureChanged = accumulateBoundaryEdit(changed, completed);
    if (completed && gestureChanged) {
        auto [longDesc, msg] = stretchHistoryDescriptions(clipKeyList, hasLabels, false);
        projectHistory()->pushHistoryState(longDesc, msg, type);
    }

    return gestureChanged;
}

std::pair<std::string, std::string> TrackeditOperationController::stretchHistoryDescriptions(
    const ClipKeyList& clipKeyList, bool hasLabels, bool isLeft) const
{
    if (!hasLabels && clipKeyList.size() == 1) {
        const double speed = globalContext()->currentTrackeditProject()->clip(clipKeyList[0]).speed;
        const int speedPct = static_cast<int>(100.0 / speed + 0.5);
        return { muse::trc("trackedit", "Changed Speed"),
                 muse::qtrc("trackedit", "Changed speed to: %1%").arg(speedPct).toStdString() };
    }
    if (isLeft) {
        return { muse::trc("trackedit", "Stretch Left"),
                 hasLabels ? muse::trc("trackedit", "Stretch items left") : muse::trc("trackedit", "Stretch clips left") };
    }
    return { muse::trc("trackedit", "Stretch Right"),
             hasLabels ? muse::trc("trackedit", "Stretch items right") : muse::trc("trackedit", "Stretch clips right") };
}

secs_t TrackeditOperationController::clipDuration(const ClipKey& clipKey) const
{
    return clipsInteraction()->clipDuration(clipKey);
}

double TrackeditOperationController::nearestZeroCrossing(double t0) const
{
    return tracksInteraction()->nearestZeroCrossing(t0);
}

muse::Ret TrackeditOperationController::makeRoomForClip(const ClipKey& clipKey)
{
    return clipsInteraction()->makeRoomForClip(clipKey);
}

bool TrackeditOperationController::newMonoTrack()
{
    if (tracksInteraction()->newMonoTrack()) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Created new mono track"), muse::trc("trackedit", "New mono track"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::newStereoTrack()
{
    if (tracksInteraction()->newStereoTrack()) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Created new stereo track"), muse::trc("trackedit", "New stereo track"));
        return true;
    }
    return false;
}

muse::RetVal<TrackId> TrackeditOperationController::newLabelTrack(const muse::String& title)
{
    auto track = tracksInteraction()->newLabelTrack(title);
    if (track.ret.success()) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Created label track"), muse::trc("trackedit", "New label track"));
    }
    return track;
}

muse::RetVal<TrackId> TrackeditOperationController::newMidiTrack(const muse::String& title)
{
    auto track = tracksInteraction()->newMidiTrack(title);
    if (track.ret.success()) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Created MIDI track"), muse::trc("trackedit", "New MIDI track"));
    }
    return track;
}

muse::RetVal<TrackId> TrackeditOperationController::importMidiTrack(const std::string& filePath)
{
    auto track = tracksInteraction()->importMidiTrack(filePath);
    if (track.ret.success()) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Imported MIDI"), muse::trc("trackedit", "Import MIDI"));
    }
    return track;
}

muse::Ret TrackeditOperationController::exportMidiTrack(TrackId trackId, const std::string& filePath)
{
    return tracksInteraction()->exportMidiTrack(trackId, filePath);
}

muse::RetVal<NoteKeyList> TrackeditOperationController::addNotes(TrackId trackId, const Notes& notes)
{
    auto retVal = notesInteraction()->addNotes(trackId, notes);
    if (retVal.ret && !retVal.val.empty()) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Added MIDI notes"), muse::trc("trackedit", "Add notes"));
    }
    return retVal;
}

bool TrackeditOperationController::setNotes(const Notes& notes, bool consolidate)
{
    const bool success = notesInteraction()->setNotes(notes);
    if (success) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Edited MIDI notes"), muse::trc("trackedit", "Edit notes"),
                                           consolidate ? UndoPushType::CONSOLIDATE : UndoPushType::NONE);
    }
    return success;
}

bool TrackeditOperationController::removeNotes(const NoteKeyList& noteKeys)
{
    const bool success = notesInteraction()->removeNotes(noteKeys);
    if (success) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Removed MIDI notes"), muse::trc("trackedit", "Remove notes"));
    }
    return success;
}

bool TrackeditOperationController::deleteTracks(const TrackIdList& trackIds)
{
    if (tracksInteraction()->deleteTracks(trackIds)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Delete track"), muse::trc("trackedit", "Delete track"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::duplicateTracks(const TrackIdList& trackIds)
{
    if (tracksInteraction()->duplicateTracks(trackIds)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Duplicate track"), muse::trc("trackedit", "Duplicate track"));
        return true;
    }
    return false;
}

void TrackeditOperationController::moveTracks(const TrackIdList& trackIds, TrackMoveDirection direction)
{
    if (tracksInteraction()->moveTracks(trackIds, direction)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Move track"), muse::trc("trackedit", "Move track"));
    }
}

void TrackeditOperationController::moveTracksTo(const TrackIdList& trackIds, int pos)
{
    if (tracksInteraction()->moveTracksTo(trackIds, pos)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Move track"), muse::trc("trackedit", "Move track"));
    }
}

ClipKeyList TrackeditOperationController::clipsOnTrack(const TrackId trackId)
{
    return clipsInteraction()->clipsOnTrack(trackId);
}

bool TrackeditOperationController::undo()
{
    return m_undoManager->undo();
}

bool TrackeditOperationController::canUndo()
{
    return m_undoManager->canUndo();
}

bool TrackeditOperationController::redo()
{
    return m_undoManager->redo();
}

bool TrackeditOperationController::canRedo()
{
    return m_undoManager->canRedo();
}

bool TrackeditOperationController::undoRedoToIndex(size_t index)
{
    return m_undoManager->undoRedoToIndex(index);
}

void TrackeditOperationController::notifyAboutCancelDragEdit()
{
    m_cancelDragEditRequested.notify();
}

muse::async::Notification TrackeditOperationController::cancelDragEditRequested() const
{
    return m_cancelDragEditRequested;
}

bool TrackeditOperationController::insertSilence(const TrackIdList& trackIds, secs_t begin, secs_t end, secs_t duration)
{
    if (tracksInteraction()->insertSilence(trackIds, begin, end, duration)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Insert silence"), muse::trc("trackedit", "Insert silence"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::toggleStretchToMatchProjectTempo(const ClipKey& clipKey)
{
    return clipsInteraction()->toggleStretchToMatchProjectTempo(clipKey);
}

bool TrackeditOperationController::changeTracksFormat(const TrackIdList& tracksIds, trackedit::TrackFormat format)
{
    if (tracksInteraction()->changeTracksFormat(tracksIds, format)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed track format"), muse::trc("trackedit", "Changed track format"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::changeTracksRate(const TrackIdList& tracksIds, int rate)
{
    if (tracksInteraction()->changeTracksRate(tracksIds, rate)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Changed track rate"), muse::trc("trackedit", "Changed track rate"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::swapStereoChannels(const TrackIdList& tracksIds)
{
    if (tracksInteraction()->swapStereoChannels(tracksIds)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Swapped stereo channels"),
                                           muse::trc("trackedit", "Swapped stereo channels"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::splitStereoTracksToLRMono(const TrackIdList& tracksIds)
{
    if (tracksInteraction()->splitStereoTracksToLRMono(tracksIds)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Split stereo tracks to L/R mono"),
                                           muse::trc("trackedit", "Split stereo tracks to L/R mono"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::splitStereoTracksToCenterMono(const TrackIdList& tracksIds)
{
    if (tracksInteraction()->splitStereoTracksToCenterMono(tracksIds)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Split stereo tracks to center mono"),
                                           muse::trc("trackedit", "Split stereo tracks to center mono"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::mixStereoTracksDownToMono(const TrackIdList& tracksIds)
{
    if (tracksInteraction()->mixStereoTracksDownToMono(tracksIds)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Mixed stereo tracks down to mono"),
                                           muse::trc("trackedit", "Mix stereo down to mono"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::makeStereoTrack(const TrackId left, const TrackId right)
{
    if (tracksInteraction()->makeStereoTrack(left, right)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Make stereo track"), muse::trc("trackedit", "Make stereo track"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::resampleTracks(const TrackIdList& tracksIds, int rate)
{
    if (tracksInteraction()->resampleTracks(tracksIds, rate)) {
        const int count = static_cast<int>(tracksIds.size());
        projectHistory()->pushHistoryState(muse::qtrc("trackedit", "Resampled audio track(s)", nullptr, count).toStdString(),
                                           muse::trc("trackedit", "Resample track"));
        return true;
    }
    return false;
}

muse::RetVal<TrackId> TrackeditOperationController::mixAndRender(const TrackIdList& tracksIds, bool toNewTrack)
{
    const muse::RetVal<TrackId> mix = tracksInteraction()->mixAndRender(tracksIds);
    if (!mix.ret) {
        return mix;
    }

    if (!toNewTrack) {
        tracksInteraction()->deleteTracks(tracksIds);
    }

    const ITrackeditProjectPtr project = globalContext()->currentTrackeditProject();
    const std::optional<Track> track = project ? project->track(mix.val) : std::nullopt;

    if (tracksIds.size() == 1) {
        const QString title = track ? track->title.toQString() : QString();
        projectHistory()->pushHistoryState(muse::qtrc("trackedit", "Rendered all audio in track ‘%1’").arg(title).toStdString(),
                                           muse::trc("trackedit", "Render"));
    } else {
        const bool stereo = track && track->type == TrackType::Stereo;
        const int count = static_cast<int>(tracksIds.size());
        const QString longDescription = stereo
                                        ? muse::qtrc("trackedit", "Mixed and rendered %n tracks into one new stereo track", nullptr, count)
                                        : muse::qtrc("trackedit", "Mixed and rendered %n tracks into one new mono track", nullptr, count);
        projectHistory()->pushHistoryState(longDescription.toStdString(), muse::trc("trackedit", "Mix and render"));
    }

    return mix;
}

muse::RetVal<LabelKey> TrackeditOperationController::addLabel(const TrackId& toTrackId)
{
    muse::RetVal<LabelKey> retVal = labelsInteraction()->addLabel(toTrackId);
    if (retVal.ret) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Label added"), muse::trc("trackedit", "Add label"));
    }

    return retVal;
}

muse::RetVal<LabelKey> TrackeditOperationController::addLabelToSelection()
{
    const muse::RetVal<LabelKey> result = labelsInteraction()->addLabelToSelection();
    if (result.ret) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Label added"), muse::trc("trackedit", "Add label"));
    }
    return result;
}

bool TrackeditOperationController::changeLabelTitle(const LabelKey& labelKey, const muse::String& title)
{
    if (labelsInteraction()->changeLabelTitle(labelKey, title)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Label title changed"), muse::trc("trackedit", "Changed label title"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::changeLabelLowFrequency(const LabelKey& labelKey, double frequency)
{
    if (labelsInteraction()->changeLabelLowFrequency(labelKey, frequency)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Label low frequency changed"),
                                           muse::trc("trackedit", "Change label low frequency"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::changeLabelHighFrequency(const LabelKey& labelKey, double frequency)
{
    if (labelsInteraction()->changeLabelHighFrequency(labelKey, frequency)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Label high frequency changed"),
                                           muse::trc("trackedit", "Change label high frequency"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::cutLabel(const LabelKey& labelKey)
{
    ITrackDataPtr data = labelsInteraction()->cutLabel(labelKey);
    if (!data) {
        return false;
    }

    clipboard()->addTrackData(std::move(data));
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Cut"), muse::trc("trackedit", "Cut label"));
    return true;
}

bool TrackeditOperationController::copyLabel(const LabelKey& labelKey)
{
    ITrackDataPtr data = labelsInteraction()->copyLabel(labelKey);
    if (!data) {
        return false;
    }
    clipboard()->addTrackData(std::move(data));
    return true;
}

bool TrackeditOperationController::removeLabel(const LabelKey& labelKey)
{
    if (labelsInteraction()->removeLabel(labelKey)) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Remove"), muse::trc("trackedit", "Remove label"));
        return true;
    }
    return false;
}

bool TrackeditOperationController::removeLabels(const LabelKeyList& labelKeys, bool moveLabels)
{
    if (labelsInteraction()->removeLabels(labelKeys, moveLabels)) {
        bool hasClips = isClipsSelected();
        if (hasClips) {
            clipsInteraction()->removeClips(selectedClips(), moveLabels);
        }

        if (hasClips) {
            projectHistory()->pushHistoryState(muse::trc("trackedit", "Remove"), muse::trc("trackedit", "Remove multiple items"));
        } else {
            projectHistory()->pushHistoryState(muse::trc("trackedit", "Remove"), muse::trc("trackedit", "Remove multiple labels"));
        }

        return true;
    }
    return false;
}

muse::RetVal<LabelKeyList> TrackeditOperationController::moveLabels(const LabelKeyList& labelKeys, secs_t timePositionOffset,
                                                                    int trackPositionOffset)
{
    const auto result = moveItems(selectedClips(), labelKeys, timePositionOffset, trackPositionOffset);
    return result.ret ? muse::RetVal<LabelKeyList>::make_ok(result.val.labels) : muse::RetVal<LabelKeyList>::make_ret(result.ret);
}

muse::RetVal<LabelKeyList> TrackeditOperationController::moveLabelsToTrack(const LabelKeyList& labelKeys, const TrackId& toTrackId,
                                                                           bool completed)
{
    muse::RetVal<LabelKeyList> retVal = labelsInteraction()->moveLabelsToTrack(labelKeys, toTrackId);
    if (retVal.ret && completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Labels moved"), muse::trc("trackedit", "Move labels"));
    }
    return retVal;
}

bool TrackeditOperationController::stretchLabelLeft(const LabelKey& labelKey, secs_t newStartTime, bool completed)
{
    bool success = labelsInteraction()->stretchLabelLeft(labelKey, newStartTime, completed);
    if (success && completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Label stretched"), muse::trc("trackedit", "Stretch label left"));
    }
    return success;
}

bool TrackeditOperationController::stretchLabelsLeft(const LabelKeyList& labelKeyList, secs_t deltaSec,
                                                     bool completed)
{
    bool success = labelsInteraction()->stretchLabelsLeft(labelKeyList, deltaSec, completed);
    if (!success) {
        return success;
    }

    bool clipsSelected = isClipsSelected();
    if (clipsSelected) {
        constexpr double MIN_CLIP_WIDTH = 3.0;
        clipsInteraction()->stretchClipsLeft(selectedClips(), deltaSec, MIN_CLIP_WIDTH, completed);
    }

    if (completed) {
        const std::string msg
            = clipsSelected ? muse::trc("trackedit", "Stretch items left") : muse::trc("trackedit", "Stretch labels left");
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Stretch"), msg);
    }

    return success;
}

bool TrackeditOperationController::stretchLabelRight(const LabelKey& labelKey, secs_t newEndTime, bool completed)
{
    bool success = labelsInteraction()->stretchLabelRight(labelKey, newEndTime, completed);
    if (success && completed) {
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Label stretched"), muse::trc("trackedit", "Stretch label right"));
    }
    return success;
}

bool TrackeditOperationController::stretchLabelsRight(const LabelKeyList& labelKeyList, secs_t deltaSec,
                                                      bool completed)
{
    bool success = labelsInteraction()->stretchLabelsRight(labelKeyList, deltaSec, completed);
    if (!success) {
        return success;
    }

    bool clipsSelected = isClipsSelected();
    if (clipsSelected) {
        constexpr double MIN_CLIP_WIDTH = 3.0;
        clipsInteraction()->stretchClipsRight(selectedClips(), -deltaSec, MIN_CLIP_WIDTH, completed);
    }

    if (completed) {
        const std::string msg = clipsSelected ? muse::trc("trackedit", "Stretch items right") : muse::trc("trackedit",
                                                                                                          "Stretch labels right");
        projectHistory()->pushHistoryState(muse::trc("trackedit", "Stretch"), msg);
    }
    return success;
}

void TrackeditOperationController::resetLabelStretchState()
{
    labelsInteraction()->resetLabelStretchState();
}

bool TrackeditOperationController::copyItems(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys)
{
    const ITrackeditProjectPtr project = globalContext()->currentTrackeditProject();
    if (!project) {
        return false;
    }

    clipboard()->clearTrackData();

    //! NOTE The offset comes from the copied items themselves, not from the selection:
    //! callers may pass items that are not selected (e.g. the focused one)
    std::optional<secs_t> leftmostItemStartTime;
    const auto considerItem = [&leftmostItemStartTime](const auto& item) {
        if (item.isValid() && (!leftmostItemStartTime || item.startTime < *leftmostItemStartTime)) {
            leftmostItemStartTime = item.startTime;
        }
    };
    for (const ClipKey& key : clipKeys) {
        considerItem(project->clip(key));
    }
    for (const LabelKey& key : labelKeys) {
        considerItem(project->label(key));
    }

    const secs_t offset = leftmostItemStartTime ? -*leftmostItemStartTime : secs_t(0.0);

    bool ok = true;
    for (const Track& track : project->trackList()) {
        TrackItemKeyList trackItems;
        for (const ClipKey& key : clipKeys) {
            if (key.trackId == track.id) {
                trackItems.push_back(key);
            }
        }
        for (const LabelKey& key : labelKeys) {
            if (key.trackId == track.id) {
                trackItems.push_back(key);
            }
        }
        if (trackItems.empty()) {
            continue;
        }

        ok = copyNonContinuousTrackDataIntoClipboard(track.id, trackItems, offset) && ok;
    }

    return ok;
}

bool TrackeditOperationController::cutItems(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys, bool moveClips)
{
    if (clipKeys.empty() && labelKeys.empty()) {
        return false;
    }

    if (!copyItems(clipKeys, labelKeys)) {
        return false;
    }

    selectionController()->resetSelectedClips();
    selectionController()->resetSelectedLabels();

    const auto rollback = [this]() {
        projectHistory()->rollbackState();
        if (const ITrackeditProjectPtr project = globalContext()->currentTrackeditProject()) {
            project->reload();
        }
        return false;
    };

    if (!clipKeys.empty() && !clipsInteraction()->removeClips(clipKeys, moveClips)) {
        return rollback();
    }
    if (!labelKeys.empty() && !labelsInteraction()->removeLabels(labelKeys, moveClips)) {
        return rollback();
    }

    std::string action;
    if (!clipKeys.empty() && !labelKeys.empty()) {
        action = muse::trc("trackedit", "Cut multiple items");
    } else if (!clipKeys.empty()) {
        action = muse::trc("trackedit", "Cut multiple clips");
    } else {
        action = muse::trc("trackedit", "Cut multiple labels");
    }
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Cut to the clipboard"), action);
    return true;
}

bool TrackeditOperationController::cutItemsRemovingTracksDataInSpans(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys,
                                                                     const TrackIdList& tracksIds,
                                                                     const std::vector<TimeSpan>& spans)
{
    if (clipKeys.empty() && labelKeys.empty()) {
        return false;
    }

    if (!copyItems(clipKeys, labelKeys)) {
        return false;
    }

    if (!doRemoveTracksDataInSpans(tracksIds, spans, true)) {
        return false;
    }

    projectHistory()->pushHistoryState(muse::trc("trackedit", "Cut to the clipboard"), muse::trc("trackedit", "Cut"));
    return true;
}

std::optional<TrackType> TrackeditOperationController::itemTrackType(const TrackItemKey& key) const
{
    const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return std::nullopt;
    }

    const std::optional<Track> track = prj->track(key.trackId);
    if (!track) {
        return std::nullopt;
    }

    return track->type;
}

int64_t TrackeditOperationController::itemGroupId(const TrackItemKey& key) const
{
    const std::optional<TrackType> type = itemTrackType(key);
    if (!type) {
        return -1;
    }

    return *type == TrackType::Label ? labelsInteraction()->labelGroupId(key) : clipsInteraction()->clipGroupId(key);
}

void TrackeditOperationController::setItemGroupId(const TrackItemKey& key, int64_t id)
{
    const std::optional<TrackType> type = itemTrackType(key);
    if (!type) {
        return;
    }

    if (*type == TrackType::Label) {
        labelsInteraction()->setLabelGroupId(key, id);
    } else {
        clipsInteraction()->setClipGroupId(key, id);
    }
}

void TrackeditOperationController::groupItems(const TrackItemKeyList& keys)
{
    //! NOTE Items already grouped pull the others into their group; with several
    //! groups involved the first one found wins
    int64_t id = -1;
    for (const TrackItemKey& key : keys) {
        id = itemGroupId(key);
        if (id != -1) {
            break;
        }
    }
    if (id == -1) {
        id = globalContext()->currentTrackeditProject()->createNewGroupID();
    }

    for (const TrackItemKey& key : keys) {
        setItemGroupId(key, id);
    }

    projectHistory()->pushHistoryState(muse::trc("trackedit", "Items grouped"), muse::trc("trackedit", "Items grouped"));
}

void TrackeditOperationController::ungroupItems(const TrackItemKeyList& keys)
{
    for (const TrackItemKey& key : keys) {
        setItemGroupId(key, -1);
    }

    projectHistory()->pushHistoryState(muse::trc("trackedit", "Items ungrouped"), muse::trc("trackedit", "Items ungrouped"));
}

ItemKeys TrackeditOperationController::itemsInGroup(int64_t id) const
{
    return { clipsInteraction()->clipsInGroup(id), labelsInteraction()->labelsInGroup(id) };
}

muse::Progress TrackeditOperationController::progress() const
{
    return tracksInteraction()->progress();
}

void TrackeditOperationController::pushProjectHistoryJoinState(secs_t start, secs_t duration)
{
    projectHistory()->pushHistoryState(
        //: History entry. %1 is a duration in seconds,
        //: %2 is the position in seconds it starts at
        muse::qtrc("trackedit", "Joined %1 seconds at %2")
        .arg(duration.to_double()).arg(start.to_double()).toStdString(),
        //: Undo history entry name; shown after Undo and Redo in the Edit menu
        muse::trc("trackedit", "Join"));
}

void TrackeditOperationController::pushProjectHistoryDuplicateState()
{
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Duplicated"),
                                       /*: Undo history entry name; shown after Undo and Redo in the Edit menu */
                                       muse::trc("trackedit", "Duplicate"));
}

void TrackeditOperationController::pushProjectHistorySplitDeleteState()
{
    projectHistory()->pushHistoryState(muse::trc("trackedit", "Split-deleted clips"), muse::trc("trackedit", "Split delete"));
}

void TrackeditOperationController::pushProjectHistoryDeleteState(secs_t start, secs_t duration)
{
    projectHistory()->pushHistoryState(
        //: History entry. %1 is a duration in seconds,
        //: %2 is the position in seconds it starts at
        muse::qtrc("trackedit", "Delete %1 seconds at %2")
        .arg(duration.to_double()).arg(start.to_double()).toStdString(),
        muse::trc("trackedit", "Delete"));
}

std::optional<secs_t> TrackeditOperationController::shortestLabelDuration(const LabelKeyList& labelKeys) const
{
    const auto prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return std::nullopt;
    }

    std::optional<secs_t> shortestDuration;
    for (const auto& labelKey : labelKeys) {
        const auto label = prj->label(labelKey);
        if (!label.isValid()) {
            continue;
        }

        const secs_t duration = label.endTime - label.startTime;
        if (!shortestDuration.has_value() || duration < shortestDuration.value()) {
            shortestDuration = duration;
        }
    }

    return shortestDuration;
}

secs_t TrackeditOperationController::clampShrinkDeltaToLabels(secs_t deltaSec, const LabelKeyList& labelKeys) const
{
    if (!muse::RealIsEqualOrMore(deltaSec, 0.0)) {
        return deltaSec;
    }

    const std::optional<secs_t> labelDuration = shortestLabelDuration(labelKeys);
    if (!labelDuration.has_value()) {
        return deltaSec;
    }

    return std::min(deltaSec.to_double(), std::max(0.0, labelDuration.value().to_double()));
}

bool TrackeditOperationController::isClipsSelected() const
{
    return selectionController()->hasSelectedClips();
}

ClipKeyList TrackeditOperationController::selectedClips() const
{
    return selectionController()->selectedClips();
}

bool TrackeditOperationController::isLabelsSelected() const
{
    return selectionController()->hasSelectedLabels();
}

LabelKeyList TrackeditOperationController::selectedLabels() const
{
    return selectionController()->selectedLabels();
}
}
