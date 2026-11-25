#pragma once

#include "dom/track.h"

#include "global/modularity/imoduleinterface.h"
#include "global/types/string.h"
#include "global/async/channel.h"
#include "global/async/notification.h"
#include "global/progress.h"

#include "trackedittypes.h"
#include "types/ret.h"

namespace au::trackedit {
//! NOTE Interface for interacting with the project
//! When it gets big, maybe we’ll divide it into several
//! Currently implemented in the au3wrap module
class ITrackeditInteraction : MODULE_EXPORT_INTERFACE
{
    INTERFACE_ID(ITrackeditInteraction)

public:
    ~ITrackeditInteraction() override = default;

    virtual secs_t clipStartTime(const ClipKey& clipKey) const = 0;
    virtual secs_t clipEndTime(const trackedit::ClipKey& clipKey) const = 0;

    //! NOTE Can be called by moving a clip
    //! if the changes is completed, then it is necessary to pass: `completed = true`
    virtual bool changeClipStartTime(const ClipKey& clipKey, secs_t newStartTime, bool completed) = 0;
    virtual muse::async::Channel<ClipKey, secs_t /*newStartTime*/, bool /*completed*/> clipStartTimeChanged() const = 0;

    virtual bool trimTracksData(const std::vector<trackedit::TrackId>& tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool silenceTracksData(const std::vector<trackedit::TrackId>& tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool silenceClips(const ClipKeyList& clipKeyList) = 0;
    virtual bool changeTrackTitle(const trackedit::TrackId trackId, const muse::String& title) = 0;

    virtual bool changeClipTitle(const ClipKey& clipKey, const muse::String& newTitle) = 0;
    virtual bool changeClipPitch(const ClipKey& clipKey, int pitch) = 0;
    virtual bool resetClipPitch(const ClipKey& clipKey) = 0;
    virtual bool changeClipSpeed(const ClipKey& clipKey, double speed) = 0;
    virtual bool resetClipSpeed(const ClipKey& clipKey) = 0;
    virtual bool changeClipColor(const ClipKey& clipKey, ClipColorIndex colorIndex) = 0;
    virtual bool changeClipFadeIn(const ClipKey& clipKey, secs_t duration, bool completed) = 0;
    virtual bool changeClipFadeOut(const ClipKey& clipKey, secs_t duration, bool completed) = 0;
    virtual bool changeClipFadeInType(const ClipKey& clipKey, FadeType type, bool completed) = 0;
    virtual bool changeClipFadeOutType(const ClipKey& clipKey, FadeType type, bool completed) = 0;
    virtual bool changeTracksColor(const TrackIdList& tracksIds, ClipColorIndex colorIndex) = 0;
    virtual bool changeClipOptimizeForVoice(const ClipKey& clipKey, bool optimize) = 0;
    virtual bool renderClipPitchAndSpeed(const ClipKey& clipKey) = 0;
    virtual bool resetClipPitchAndSpeed(const ClipKey& clipKey) = 0;
    virtual void clearClipboard() = 0;
    virtual muse::Ret pasteFromClipboard(secs_t begin, bool moveClips, bool moveAllTracks=false) = 0;
    virtual bool cutClipIntoClipboard(const ClipKey& clipKey) = 0;
    virtual bool cutItemDataIntoClipboard(const TrackIdList& tracksIds, secs_t begin, secs_t end, bool moveClips,
                                          bool isRangeSelection) = 0;
    virtual bool copyClipIntoClipboard(const ClipKey& clipKey) = 0;
    virtual bool copyNonContinuousTrackDataIntoClipboard(const TrackId trackId, const TrackItemKeyList& itemKeys, secs_t offset) = 0;
    virtual bool copyContinuousTrackDataIntoClipboard(const TrackId trackId, secs_t begin, secs_t end) = 0;
    virtual bool removeClip(const ClipKey& clipKey) = 0;
    virtual bool removeClips(const ClipKeyList& clipKeyList, bool moveClips) = 0;
    virtual bool removeTracksData(const TrackIdList& tracksIds, secs_t begin, secs_t end, bool moveClips) = 0;
    virtual bool removeTracksDataInSpans(const TrackIdList& tracksIds, const std::vector<TimeSpan>& spans, bool moveClips) = 0;
    virtual muse::RetVal<ClipKeyList> moveClips(const ClipKeyList& clipKeyList, secs_t timePositionOffset, int trackPositionOffset) = 0;
    virtual bool moveRangeSelection(secs_t timePositionOffset, bool completed) = 0;
    virtual void cancelItemDragEdit() = 0;
    virtual bool splitTracksAt(const TrackIdList& tracksIds, std::vector<secs_t> pivots) = 0;
    virtual bool splitClipsAtSilences(const ClipKeyList& clipKeyList) = 0;
    virtual bool splitRangeSelectionAtSilences(const TrackIdList& tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool splitRangeSelectionIntoNewTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool splitClipsIntoNewTracks(const ClipKeyList& clipKeyList) = 0;
    virtual bool mergeSelectedOnTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool duplicateSelectedOnTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool duplicateClip(const ClipKey& clipKey) = 0;
    virtual bool duplicateClips(const ClipKeyList& clipKeyList) = 0;
    virtual bool clipSplitCut(const ClipKey& clipKey) = 0;
    virtual bool clipSplitDelete(const ClipKey& clipKey) = 0;
    virtual bool splitCutSelectedOnTracks(const TrackIdList tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool splitDeleteSelectedOnTracks(const TrackIdList tracksIds, secs_t begin, secs_t end) = 0;
    virtual bool trimClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                               UndoPushType type) = 0;
    virtual bool trimClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                                UndoPushType type) = 0;

    virtual bool stretchClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                                  UndoPushType type) = 0;
    virtual bool stretchClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                                   UndoPushType type) = 0;

    virtual secs_t clipDuration(const ClipKey& clipKey) const = 0;
    virtual double nearestZeroCrossing(double time) const = 0;
    virtual muse::Ret makeRoomForClip(const trackedit::ClipKey& clipKey) = 0;

    virtual bool newMonoTrack() = 0;
    virtual bool newStereoTrack() = 0;
    virtual muse::RetVal<TrackId> newLabelTrack(const muse::String& title = muse::String()) = 0;
    //! A bus, which no track goes to yet
    virtual bool newBusTrack() = 0;
    //! The bus an audio track or a bus goes to; INVALID_TRACK for the master
    virtual TrackId trackOutput(TrackId trackId) const = 0;
    //! @param busId INVALID_TRACK for the master
    virtual bool setTrackOutput(TrackId trackId, TrackId busId) = 0;
    //! Whether a track may go to a bus: not if it would feed the bus back into itself
    virtual bool canOutputTo(TrackId trackId, TrackId busId) const = 0;

    virtual TrackSendList trackSends(TrackId trackId) const = 0;
    //! As canOutputTo allows, if it doesn't send to the bus yet
    virtual bool addTrackSend(TrackId trackId, TrackId busId) = 0;
    virtual bool removeTrackSend(TrackId trackId, TrackId busId) = 0;
    //! Also while playing
    virtual bool setTrackSendLevel(TrackId trackId, TrackId busId, volume_dbfs_t level, bool completed) = 0;
    virtual bool setTrackSendPreFader(TrackId trackId, TrackId busId, bool preFader) = 0;

    virtual bool deleteTracks(const TrackIdList& trackIds) = 0;
    virtual bool duplicateTracks(const TrackIdList& trackIds) = 0;
    virtual void moveTracks(const TrackIdList& trackIds, TrackMoveDirection direction) = 0;
    virtual void moveTracksTo(const TrackIdList& trackIds, int pos) = 0;
    virtual ClipKeyList clipsOnTrack(const trackedit::TrackId trackId) = 0;

    virtual bool undo() = 0;
    virtual bool canUndo() = 0;
    virtual bool redo() = 0;
    virtual bool canRedo() = 0;
    virtual bool undoRedoToIndex(size_t index) = 0;

    virtual void notifyAboutCancelDragEdit() = 0;
    virtual muse::async::Notification cancelDragEditRequested() const = 0;

    virtual bool insertSilence(const TrackIdList& trackIds, secs_t begin, secs_t end, secs_t duration) = 0;

    virtual bool toggleStretchToMatchProjectTempo(const ClipKey& clipKey) = 0;

    virtual bool changeTracksFormat(const TrackIdList& tracksIds, trackedit::TrackFormat format) = 0;
    virtual bool changeTracksRate(const TrackIdList& tracksIds, int rate) = 0;

    virtual bool swapStereoChannels(const TrackIdList& tracksIds) = 0;
    virtual bool splitStereoTracksToLRMono(const TrackIdList& tracksIds) = 0;
    virtual bool splitStereoTracksToCenterMono(const TrackIdList& tracksIds) = 0;
    virtual bool mixStereoTracksDownToMono(const TrackIdList& tracksIds) = 0;
    virtual bool makeStereoTrack(const TrackId left, const TrackId right) = 0;
    virtual bool resampleTracks(const TrackIdList& tracksIds, int rate) = 0;
    virtual muse::RetVal<TrackId> mixAndRender(const TrackIdList& tracksIds, bool toNewTrack) = 0;

    virtual muse::RetVal<LabelKey> addLabel(const TrackId& toTrackId) = 0;
    virtual muse::RetVal<LabelKey> addLabelToSelection() = 0;

    virtual bool changeLabelTitle(const LabelKey& labelKey, const muse::String& title) = 0;
    virtual bool changeLabelLowFrequency(const LabelKey& labelKey, double frequency) = 0;
    virtual bool changeLabelHighFrequency(const LabelKey& labelKey, double frequency) = 0;

    virtual bool removeLabel(const LabelKey& labelKey) = 0;
    virtual bool removeLabels(const LabelKeyList& labelKeys, bool moveLabels) = 0;

    virtual bool cutLabel(const LabelKey& labelKey) = 0;
    virtual bool copyLabel(const LabelKey& labelKey) = 0;

    virtual muse::RetVal<LabelKeyList> moveLabels(const LabelKeyList& labelKeys, secs_t timePositionOffset, int trackPositionOffset) = 0;
    virtual muse::RetVal<LabelKeyList> moveLabelsToTrack(const LabelKeyList& labelKeys, const TrackId& toTrackId, bool completed) = 0;

    virtual bool stretchLabelLeft(const LabelKey& labelKey, secs_t newStartTime, bool completed) = 0;
    virtual bool stretchLabelsLeft(const LabelKeyList& labelKeyList, secs_t deltaSec, bool completed) = 0;

    virtual bool stretchLabelRight(const LabelKey& labelKey, secs_t newEndTime, bool completed) = 0;
    virtual bool stretchLabelsRight(const LabelKeyList& labelKeyList, secs_t deltaSec, bool completed) = 0;

    virtual void resetLabelStretchState() = 0;

    virtual bool copyItems(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys) = 0;
    virtual bool cutItems(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys, bool moveClips) = 0;
    virtual bool cutItemsRemovingTracksDataInSpans(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys, const TrackIdList& tracksIds,
                                                   const std::vector<TimeSpan>& spans) = 0;
    virtual int64_t itemGroupId(const TrackItemKey& key) const = 0;
    virtual void groupItems(const TrackItemKeyList& keys) = 0;
    virtual void ungroupItems(const TrackItemKeyList& keys) = 0;
    virtual ItemKeys itemsInGroup(int64_t id) const = 0;
    virtual ItemKeys rangeSelectionMoveItems() const = 0;

    virtual muse::Progress progress() const = 0;
};
}
