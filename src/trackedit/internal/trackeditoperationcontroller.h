/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <optional>

#include "async/asyncable.h"

#include "modularity/ioc.h"
#include "dom/track.h"
#include "itracksinteraction.h"
#include "iclipsinteraction.h"
#include "ilabelsinteraction.h"
#include "inotesinteraction.h"
#include "itrackeditclipboard.h"
#include "iprojecthistory.h"
#include "context/iglobalcontext.h"
#include "importexport/import/iimporter.h"
#include "iselectioncontroller.h"
#include "rcommand/icommanddispatcher.h"

#include "itrackeditinteraction.h"
#include "iundomanager.h"

namespace au::trackedit {
class TrackeditOperationController : public ITrackeditInteraction, public muse::Contextable, public muse::async::Asyncable
{
    muse::ContextInject<ITracksInteraction> tracksInteraction { this };
    muse::ContextInject<IClipsInteraction> clipsInteraction { this };
    muse::ContextInject<ILabelsInteraction> labelsInteraction { this };
    muse::ContextInject<INotesInteraction> notesInteraction { this };
    muse::ContextInject<ITrackeditClipboard> clipboard { this };
    muse::ContextInject<IProjectHistory> projectHistory { this };
    muse::ContextInject<au::context::IGlobalContext> globalContext { this };
    muse::ContextInject<importexport::IImporter> importer { this };
    muse::ContextInject<au::trackedit::ISelectionController> selectionController{ this };
    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher{ this };

public:
    TrackeditOperationController(const muse::modularity::ContextPtr& ctx, std::unique_ptr<IUndoManager> undoManager);
    ~TrackeditOperationController() override = default;

    secs_t clipStartTime(const ClipKey& clipKey) const override;
    secs_t clipEndTime(const trackedit::ClipKey& clipKey) const override;

    bool changeClipStartTime(const ClipKey& clipKey, secs_t newStartTime, bool completed) override;
    muse::async::Channel<ClipKey, secs_t /*newStartTime*/, bool /*completed*/> clipStartTimeChanged() const override;

    bool trimTracksData(const std::vector<trackedit::TrackId>& tracksIds, secs_t begin, secs_t end) override;
    bool silenceTracksData(const std::vector<trackedit::TrackId>& tracksIds, secs_t begin, secs_t end) override;
    bool silenceClips(const ClipKeyList& clipKeyList) override;
    bool changeTrackTitle(const trackedit::TrackId trackId, const muse::String& title) override;
    bool setTrackInstrument(const trackedit::TrackId trackId, const muse::String& instrumentRef) override;
    bool createMidiRegion(const trackedit::TrackId trackId, double startTime, double duration) override;
    muse::RetVal<muse::String> importSoundFont(const std::string& filePath) override;
    muse::RetVal<muse::String> createCustomTone(const std::string& name, const CustomToneParams& params, const std::string& colorHex) override;

    bool changeClipTitle(const ClipKey& clipKey, const muse::String& newTitle) override;
    bool changeClipPitch(const ClipKey& clipKey, int pitch) override;
    bool resetClipPitch(const ClipKey& clipKey) override;
    bool changeClipSpeed(const ClipKey& clipKey, double speed) override;
    bool resetClipSpeed(const ClipKey& clipKey) override;
    bool changeClipColor(const ClipKey& clipKey, ClipColorIndex colorIndex) override;
    bool changeClipFadeIn(const ClipKey& clipKey, secs_t duration, bool completed) override;
    bool changeClipFadeOut(const ClipKey& clipKey, secs_t duration, bool completed) override;
    bool changeClipFadeInType(const ClipKey& clipKey, FadeType type, bool completed) override;
    bool changeClipFadeOutType(const ClipKey& clipKey, FadeType type, bool completed) override;
    bool changeTracksColor(const TrackIdList& tracksIds, ClipColorIndex colorIndex) override;
    bool changeClipOptimizeForVoice(const ClipKey& clipKey, bool optimize) override;
    bool renderClipPitchAndSpeed(const ClipKey& clipKey) override;
    bool resetClipPitchAndSpeed(const ClipKey& clipKey) override;
    void clearClipboard() override;
    muse::Ret pasteFromClipboard(secs_t begin, bool moveClips, bool moveAllTracks=false) override;
    bool cutClipIntoClipboard(const ClipKey& clipKey) override;
    bool cutItemDataIntoClipboard(const TrackIdList& tracksIds, secs_t begin, secs_t end, bool moveClips, bool isRangeSelection) override;
    bool copyClipIntoClipboard(const ClipKey& clipKey) override;
    bool copyNonContinuousTrackDataIntoClipboard(const TrackId trackId, const TrackItemKeyList& itemKeys, secs_t offset) override;
    bool copyContinuousTrackDataIntoClipboard(const TrackId trackId, secs_t begin, secs_t end) override;
    bool removeClip(const ClipKey& clipKey) override;
    bool removeClips(const ClipKeyList& clipKeyList, bool moveClips) override;
    bool removeTracksData(const TrackIdList& tracksIds, secs_t begin, secs_t end, bool moveClips) override;
    bool removeTracksDataInSpans(const TrackIdList& tracksIds, const std::vector<TimeSpan>& spans, bool moveClips) override;
    muse::RetVal<ClipKeyList> moveClips(const ClipKeyList& clipKeyList, secs_t timePositionOffset, int trackPositionOffset) override;
    bool moveRangeSelection(secs_t timePositionOffset, bool completed) override;
    void cancelItemDragEdit() override;
    bool splitTracksAt(const TrackIdList& tracksIds, std::vector<secs_t> pivots) override;
    bool splitClipsAtSilences(const ClipKeyList& clipKeyList) override;
    bool splitRangeSelectionAtSilences(const TrackIdList& tracksIds, secs_t begin, secs_t end) override;
    bool splitRangeSelectionIntoNewTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end) override;
    bool splitClipsIntoNewTracks(const ClipKeyList& clipKeyList) override;
    bool mergeSelectedOnTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end) override;
    bool duplicateSelectedOnTracks(const TrackIdList& tracksIds, secs_t begin, secs_t end) override;
    bool duplicateClip(const ClipKey& clipKey) override;
    bool duplicateClips(const ClipKeyList& clipKeyList) override;
    bool clipSplitCut(const ClipKey& clipKey) override;
    bool clipSplitDelete(const ClipKey& clipKey) override;
    bool splitCutSelectedOnTracks(const TrackIdList tracksIds, secs_t begin, secs_t end) override;
    bool splitDeleteSelectedOnTracks(const TrackIdList tracksIds, secs_t begin, secs_t end) override;
    bool trimClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed, UndoPushType type) override;
    bool trimClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                        UndoPushType type) override;

    bool stretchClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                          UndoPushType type) override;
    bool stretchClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration, bool completed,
                           UndoPushType type) override;

    secs_t clipDuration(const ClipKey& clipKey) const override;
    double nearestZeroCrossing(double t0) const override;
    muse::Ret makeRoomForClip(const trackedit::ClipKey& clipKey) override;

    bool newMonoTrack() override;
    bool newStereoTrack() override;
    muse::RetVal<TrackId> newLabelTrack(const muse::String& title = muse::String()) override;
    muse::RetVal<TrackId> newMidiTrack(const muse::String& title = muse::String()) override;

    muse::RetVal<TrackId> importMidiTrack(const std::string& filePath) override;
    muse::Ret exportMidiTrack(TrackId trackId, const std::string& filePath) override;

    muse::RetVal<NoteKeyList> addNotes(TrackId trackId, const Notes& notes) override;
    bool setNotes(const Notes& notes, bool consolidate = false) override;
    bool removeNotes(const NoteKeyList& noteKeys) override;

    bool deleteTracks(const TrackIdList& trackIds) override;
    bool duplicateTracks(const TrackIdList& trackIds) override;
    void moveTracks(const TrackIdList& trackIds, TrackMoveDirection direction) override;
    void moveTracksTo(const TrackIdList& trackIds, int pos) override;
    ClipKeyList clipsOnTrack(const trackedit::TrackId trackId) override;

    bool undo() override;
    bool canUndo() override;
    bool redo() override;
    bool canRedo() override;
    bool undoRedoToIndex(size_t index) override;

    void notifyAboutCancelDragEdit() override;
    muse::async::Notification cancelDragEditRequested() const override;

    bool insertSilence(const TrackIdList& trackIds, secs_t begin, secs_t end, secs_t duration) override;

    bool toggleStretchToMatchProjectTempo(const ClipKey& clipKey) override;

    bool changeTracksFormat(const TrackIdList& tracksIds, trackedit::TrackFormat format) override;
    bool changeTracksRate(const TrackIdList& tracksIds, int rate) override;

    bool swapStereoChannels(const TrackIdList& tracksIds) override;
    bool splitStereoTracksToLRMono(const TrackIdList& tracksIds) override;
    bool splitStereoTracksToCenterMono(const TrackIdList& tracksIds) override;
    bool mixStereoTracksDownToMono(const TrackIdList& tracksIds) override;
    bool makeStereoTrack(const TrackId left, const TrackId right) override;
    bool resampleTracks(const TrackIdList& tracksIds, int rate) override;
    muse::RetVal<TrackId> mixAndRender(const TrackIdList& tracksIds, bool toNewTrack) override;

    muse::RetVal<LabelKey> addLabel(const TrackId& toTrackId) override;
    muse::RetVal<LabelKey> addLabelToSelection() override;

    bool changeLabelTitle(const LabelKey& labelKey, const muse::String& title) override;
    bool changeLabelLowFrequency(const LabelKey& labelKey, double frequency) override;
    bool changeLabelHighFrequency(const LabelKey& labelKey, double frequency) override;

    bool removeLabel(const LabelKey& labelKey) override;
    bool removeLabels(const LabelKeyList& labelKeys, bool moveLabels) override;

    bool cutLabel(const LabelKey& labelKey) override;
    bool copyLabel(const LabelKey& labelKey) override;

    muse::RetVal<LabelKeyList> moveLabels(const LabelKeyList& labelKeys, secs_t timePositionOffset, int trackPositionOffset) override;
    muse::RetVal<LabelKeyList> moveLabelsToTrack(const LabelKeyList& labelKeys, const TrackId& toTrackId, bool completed) override;

    bool stretchLabelLeft(const LabelKey& labelKey, secs_t newStartTime, bool completed) override;
    bool stretchLabelsLeft(const LabelKeyList& labelKeyList, secs_t deltaSec, bool completed) override;

    bool stretchLabelRight(const LabelKey& labelKey, secs_t newEndTime, bool completed) override;
    bool stretchLabelsRight(const LabelKeyList& labelKeyList, secs_t deltaSec, bool completed) override;

    void resetLabelStretchState() override;

    bool copyItems(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys) override;
    bool cutItems(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys, bool moveClips) override;
    bool cutItemsRemovingTracksDataInSpans(const ClipKeyList& clipKeys, const LabelKeyList& labelKeys, const TrackIdList& tracksIds,
                                           const std::vector<TimeSpan>& spans) override;
    int64_t itemGroupId(const TrackItemKey& key) const override;
    void groupItems(const TrackItemKeyList& keys) override;
    void ungroupItems(const TrackItemKeyList& keys) override;
    ItemKeys itemsInGroup(int64_t id) const override;
    ItemKeys rangeSelectionMoveItems() const override;

    muse::Progress progress() const override;

private:
    bool doRemoveTracksDataInSpans(const TrackIdList& tracksIds, const std::vector<TimeSpan>& spans, bool moveClips);

    std::optional<TrackType> itemTrackType(const TrackItemKey& key) const;
    void setItemGroupId(const TrackItemKey& key, int64_t id);

    muse::RetVal<ItemKeys> moveItems(const ClipKeyList& clips, const LabelKeyList& labels, secs_t timeOffset, int trackOffset);
    ItemKeys withWholeGroups(const ItemKeys& items) const;
    secs_t clampRangeMoveOffset(const ItemKeys& items, secs_t offset) const;

    void pushProjectHistoryJoinState(secs_t start, secs_t duration);
    void pushProjectHistoryDuplicateState();
    void pushProjectHistorySplitDeleteState();
    void pushProjectHistoryDeleteState(secs_t start, secs_t duration);
    std::optional<secs_t> shortestLabelDuration(const LabelKeyList& labelKeys) const;
    secs_t clampShrinkDeltaToLabels(secs_t deltaSec, const LabelKeyList& labelKeys) const;

    bool isClipsSelected() const;
    ClipKeyList selectedClips() const;

    bool isLabelsSelected() const;
    LabelKeyList selectedLabels() const;

    std::pair<std::string, std::string> stretchHistoryDescriptions(const ClipKeyList& clipKeyList, bool hasLabels, bool isLeft) const;
    //! A boundary drag reports each step; the step that completes it is often unchanged
    //! (released where the last move left it), so what counts is whether the whole drag changed anything
    bool accumulateBoundaryEdit(bool changed, bool completed);

    const std::unique_ptr<IUndoManager> m_undoManager;
    bool m_movingItems = false;
    bool m_boundaryEditChanged = false;
    muse::async::Notification m_cancelDragEditRequested;
};
}
