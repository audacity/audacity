/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>

#include "global/async/asyncable.h"
#include "trackedit/internal/trackeditactionscontroller.h"
#include "trackedit/internal/tracksviewrequestsservice.h"
#include "trackedit/trackeditcommands.h"

#include "mocks/selectioncontrollermock.h"
#include "mocks/tracknavigationcontrollermock.h"
#include "mocks/trackeditinteractionmock.h"
#include "mocks/projecthistorymock.h"
#include "mocks/trackeditprojectmock.h"
#include "framework/rcommand/tests/mocks/commanddispatchermock.h"
#include "context/tests/mocks/globalcontextmock.h"
#include "context/tests/mocks/playbackstatemock.h"
#include "project/tests/mocks/audacityprojectmock.h"

using ::testing::NiceMock;
using ::testing::Return;

namespace au::trackedit {
class TrackeditActionsControllerTests : public ::testing::Test
{
public:
    void SetUp() override
    {
        m_selectionController = std::make_shared<NiceMock<SelectionControllerMock> >();
        m_trackNavigationController = std::make_shared<NiceMock<TrackNavigationControllerMock> >();
        m_trackeditInteraction = std::make_shared<NiceMock<TrackeditInteractionMock> >();
        m_projectHistory = std::make_shared<NiceMock<ProjectHistoryMock> >();

        m_testCtx = std::make_shared<muse::modularity::Context>(999);
        m_controller = std::make_shared<TrackeditActionsController>(m_testCtx);

        m_controller->selectionController.set(m_selectionController);
        m_controller->trackNavigationController.set(m_trackNavigationController);
        m_controller->trackeditInteraction.set(m_trackeditInteraction);
        m_controller->projectHistory.set(m_projectHistory);
        m_requests = std::make_shared<TracksViewRequestsService>(m_testCtx);
        m_controller->tracksViewRequestsService.set(m_requests);
        m_commandDispatcher = std::make_shared<NiceMock<muse::rcommand::CommandDispatcherMock> >();
        m_controller->commandDispatcher.set(m_commandDispatcher);

        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_project = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        m_trackeditProject = std::make_shared<NiceMock<TrackeditProjectMock> >();
        m_playbackState = std::make_shared<NiceMock<context::PlaybackStateMock> >();
        m_controller->globalContext.set(m_globalContext);
        ON_CALL(*m_globalContext, currentProject()).WillByDefault(Return(m_project));
        ON_CALL(*m_globalContext, currentTrackeditProject()).WillByDefault(Return(m_trackeditProject));
        ON_CALL(*m_globalContext, playbackState()).WillByDefault(Return(m_playbackState));
        ON_CALL(*m_project, trackeditProject()).WillByDefault(Return(m_trackeditProject));

        ON_CALL(*m_trackNavigationController, focus())
        .WillByDefault(Return(TrackFocus::track(INVALID_TRACK)));

        ON_CALL(*m_selectionController, selectedClips())
        .WillByDefault(Return(ClipKeyList {}));
        ON_CALL(*m_selectionController, selectedClipsInTrackOrder())
        .WillByDefault(Return(ClipKeyList {}));
        ON_CALL(*m_selectionController, selectedLabels())
        .WillByDefault(Return(LabelKeyList {}));
        ON_CALL(*m_selectionController, selectedLabelsInTrackOrder())
        .WillByDefault(Return(LabelKeyList {}));
        ON_CALL(*m_selectionController, selectedTracks())
        .WillByDefault(Return(TrackIdList {}));
        ON_CALL(*m_selectionController, timeSelectionIsEmpty())
        .WillByDefault(Return(true));
    }

    void TearDown() override
    {
        m_controller.reset();
        muse::modularity::removeIoC(m_testCtx);
    }

    void cancel()
    {
        m_controller->doGlobalCancel();
    }

    void moveItem(secs_t timeOffset, int trackOffset)
    {
        m_controller->moveFocusedItem(timeOffset, trackOffset);
    }

    void copyMultiItems()
    {
        m_controller->multiClipCopy();
    }

    void copyMultiLabels()
    {
        m_controller->labelCopyMulti();
    }

    void cutMultiItems(bool moveClips)
    {
        m_controller->multiClipCut(moveClips);
    }

    muse::Ret mixAndRender(bool toNewTrack)
    {
        return m_controller->mixAndRender(toNewTrack);
    }

    muse::Ret selectTime(const muse::rcommand::Params& params)
    {
        SelectTimeCommand command;
        const muse::rcommand::ConvertParamsResult res = muse::rcommand::fromInputParams(params, command);
        return res ? m_controller->selectTime(command) : res.ret;
    }

    muse::Ret selectTracks(const muse::rcommand::Params& params)
    {
        SelectTracksCommand command;
        const muse::rcommand::ConvertParamsResult res = muse::rcommand::fromInputParams(params, command);
        return res ? m_controller->selectTracks(command) : res.ret;
    }

    muse::Ret select(const muse::rcommand::Params& params)
    {
        SelectCommand command;
        const muse::rcommand::ConvertParamsResult res = muse::rcommand::fromInputParams(params, command);
        return res ? m_controller->select(command) : res.ret;
    }

    muse::Ret deleteAllTracksRipple()
    {
        return m_controller->doGlobalDeleteAllTracksRipple();
    }

    muse::Ret cutAllTracksRipple()
    {
        return m_controller->doGlobalCutAllTracksRipple();
    }

    //! Two clips apart from each other on one track, and on another a label that starts within the second clip and ends after it
    const ClipKey m_firstClip { 1, 10 };
    const ClipKey m_secondClip { 1, 11 };
    const LabelKey m_labelOverSecondClip { 2, 20 };
    const TimeSpan m_firstClipSpan { 1.0, 2.0 };
    const TimeSpan m_secondClipSpan { 5.0, 6.0 };
    const TimeSpan m_labelOverSecondClipSpan { 5.5, 7.0 };
    const TrackIdList m_allTracks { 1, 2, 3 };

    void selectItemsThatAreApart()
    {
        ON_CALL(*m_selectionController, selectedItems())
        .WillByDefault(Return(ItemKeys { { m_firstClip, m_secondClip }, { m_labelOverSecondClip } }));

        const auto clipAt = [](const ClipKey& key, const TimeSpan& span) {
            Clip clip;
            clip.key = key;
            clip.startTime = span.start();
            clip.endTime = span.end();
            return clip;
        };
        ON_CALL(*m_trackeditProject, clip(m_firstClip)).WillByDefault(Return(clipAt(m_firstClip, m_firstClipSpan)));
        ON_CALL(*m_trackeditProject, clip(m_secondClip)).WillByDefault(Return(clipAt(m_secondClip, m_secondClipSpan)));

        Label label;
        label.key = m_labelOverSecondClip;
        label.startTime = m_labelOverSecondClipSpan.start();
        label.endTime = m_labelOverSecondClipSpan.end();
        ON_CALL(*m_trackeditProject, label(m_labelOverSecondClip)).WillByDefault(Return(label));

        ON_CALL(*m_trackeditProject, trackIdList()).WillByDefault(Return(m_allTracks));
    }

    muse::Ret selectNextClip()
    {
        return m_controller->selectAdjacentClip(TrackeditActionsController::ItemStep::Next);
    }

    muse::Ret selectPreviousClip()
    {
        return m_controller->selectAdjacentClip(TrackeditActionsController::ItemStep::Previous);
    }

    void setClips(TrackId trackId, const std::vector<std::tuple<ClipId, double, double> >& clips)
    {
        muse::async::NotifyList<Clip> list;
        for (const auto& [clipId, start, end] : clips) {
            Clip clip;
            clip.key = ClipKey { trackId, clipId };
            clip.startTime = start;
            clip.endTime = end;
            list.push_back(clip);
        }
        ON_CALL(*m_trackeditProject, clipList(trackId)).WillByDefault(Return(list));
    }

    void openClipsProject()
    {
        openProject({ 1, 2, 3 });
        setClips(1, { { 11, 0.0, 5.0 }, { 12, 10.0, 15.0 } });
        setClips(2, {});
        setClips(3, { { 31, 2.0, 4.0 } });
    }

    void setSelectedClips(const ClipKeyList& clips)
    {
        ON_CALL(*m_selectionController, selectedClips()).WillByDefault(Return(clips));
    }

    void setTimeSelection(secs_t start, secs_t end)
    {
        ON_CALL(*m_selectionController, timeSelectionIsEmpty()).WillByDefault(Return(false));
        ON_CALL(*m_selectionController, dataSelectedStartTime()).WillByDefault(Return(start));
        ON_CALL(*m_selectionController, dataSelectedEndTime()).WillByDefault(Return(end));
    }

    void expectTimeSelection(secs_t start, secs_t end)
    {
        EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(start, true));
        EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(end, true));
    }

    void openProject(const TrackIdList& tracks)
    {
        ON_CALL(*m_globalContext, currentProject())
        .WillByDefault(Return(m_project));
        ON_CALL(*m_trackeditProject, trackIdList())
        .WillByDefault(Return(tracks));
    }

    void addTrack(TrackId trackId, TrackType type, bool mute = false, bool solo = false)
    {
        Track track;
        track.id = trackId;
        track.type = type;
        track.mute = mute;
        track.solo = solo;
        ON_CALL(*m_trackeditProject, track(trackId))
        .WillByDefault(Return(track));

        Clip clip;
        clip.key = ClipKey { trackId, 1 };
        muse::async::NotifyList<Clip> clips;
        clips.push_back(clip);
        ON_CALL(*m_trackeditProject, clipList(trackId))
        .WillByDefault(Return(clips));

        m_tracks.push_back(track);
        ON_CALL(*m_trackeditProject, trackList())
        .WillByDefault(Return(m_tracks));
    }

    std::shared_ptr<muse::modularity::Context> m_testCtx;
    std::shared_ptr<TrackeditActionsController> m_controller;

    std::shared_ptr<SelectionControllerMock> m_selectionController;
    std::shared_ptr<TrackNavigationControllerMock> m_trackNavigationController;
    std::shared_ptr<TrackeditInteractionMock> m_trackeditInteraction;
    std::shared_ptr<ProjectHistoryMock> m_projectHistory;
    std::shared_ptr<muse::rcommand::CommandDispatcherMock> m_commandDispatcher;
    std::vector<Track> m_tracks;
    std::shared_ptr<TracksViewRequestsService> m_requests;
    std::shared_ptr<context::GlobalContextMock> m_globalContext;
    std::shared_ptr<project::AudacityProjectMock> m_project;
    std::shared_ptr<TrackeditProjectMock> m_trackeditProject;
    std::shared_ptr<context::PlaybackStateMock> m_playbackState;
};

TEST_F(TrackeditActionsControllerTests, MultiClipCopyHandsClipsAndLabelsToOneCopy)
{
    //! [GIVEN] A clip and a label are selected
    const ClipKey clipKey { 1, 10 };
    const LabelKey labelKey { 2, 20 };
    ON_CALL(*m_selectionController, selectedClips()).WillByDefault(Return(ClipKeyList { clipKey }));
    ON_CALL(*m_selectionController, selectedLabels()).WillByDefault(Return(LabelKeyList { labelKey }));

    //! [EXPECT] Both go to the copy operation together
    EXPECT_CALL(*m_trackeditInteraction, copyItems(ClipKeyList { clipKey }, LabelKeyList { labelKey })).Times(1);

    //! [WHEN] The multi-item copy runs
    copyMultiItems();
}

TEST_F(TrackeditActionsControllerTests, LabelCopyHandsSelectedAndFocusedLabelsToOneCopy)
{
    //! [GIVEN] One label is selected and another, unselected one is focused
    const LabelKey selectedLabel { 2, 20 };
    const LabelKey focusedLabel { 3, 30 };
    ON_CALL(*m_selectionController, selectedLabels()).WillByDefault(Return(LabelKeyList { selectedLabel }));
    ON_CALL(*m_trackNavigationController, focus()).WillByDefault(Return(TrackFocus::item(focusedLabel)));
    Track labelTrack;
    labelTrack.id = focusedLabel.trackId;
    labelTrack.type = TrackType::Label;
    ON_CALL(*m_trackeditProject, track(focusedLabel.trackId)).WillByDefault(Return(labelTrack));

    //! [EXPECT] Both labels go to the same copy operation as the multi-item copy, which takes the offset from them
    EXPECT_CALL(*m_trackeditInteraction, copyItems(ClipKeyList {}, LabelKeyList { focusedLabel, selectedLabel })).Times(1);
    EXPECT_CALL(*m_trackeditInteraction, copyNonContinuousTrackDataIntoClipboard(::testing::_, ::testing::_, ::testing::_)).Times(0);

    //! [WHEN] The label copy runs
    copyMultiLabels();
}

TEST_F(TrackeditActionsControllerTests, MultiClipCutHandsClipsAndLabelsToOneCut)
{
    //! [GIVEN] A clip and a label are selected
    const ClipKey clipKey { 1, 10 };
    const LabelKey labelKey { 2, 20 };
    ON_CALL(*m_selectionController, selectedClips()).WillByDefault(Return(ClipKeyList { clipKey }));
    ON_CALL(*m_selectionController, selectedLabels()).WillByDefault(Return(LabelKeyList { labelKey }));

    //! [EXPECT] Both go to the cut operation together, which owns the copy and the removal
    EXPECT_CALL(*m_trackeditInteraction, cutItems(ClipKeyList { clipKey }, LabelKeyList { labelKey }, false)).Times(1);
    EXPECT_CALL(*m_trackeditInteraction, removeClips(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_trackeditInteraction, removeLabels(::testing::_, ::testing::_)).Times(0);

    //! [WHEN] The multi-item cut runs
    cutMultiItems(false);
}

TEST_F(TrackeditActionsControllerTests, DeleteAllTracksRippleRemovesTheTimeOfEachSelectedItemOnly)
{
    //! [GIVEN] Selected items that are not next to each other
    selectItemsThatAreApart();

    //! [EXPECT] The time of each item is removed from all the tracks, and not the time between them
    const std::vector<TimeSpan> itemsSpans { m_firstClipSpan, m_secondClipSpan, m_labelOverSecondClipSpan };
    EXPECT_CALL(*m_trackeditInteraction, removeTracksDataInSpans(m_allTracks, itemsSpans, true)).WillOnce(Return(true));
    EXPECT_CALL(*m_trackeditInteraction, removeTracksData(::testing::_, ::testing::_, ::testing::_, ::testing::_)).Times(0);

    //! [WHEN] Deleting and closing the gap on all tracks
    EXPECT_TRUE(deleteAllTracksRipple());
}

TEST_F(TrackeditActionsControllerTests, CutAllTracksRippleCutsTheTimeOfEachSelectedItemOnly)
{
    //! [GIVEN] Selected items that are not next to each other
    selectItemsThatAreApart();

    //! [EXPECT] The selected items are cut, and the time of each is removed from all the tracks, not the time between them
    const std::vector<TimeSpan> itemsSpans { m_firstClipSpan, m_secondClipSpan, m_labelOverSecondClipSpan };
    EXPECT_CALL(*m_trackeditInteraction,
                cutItemsRemovingTracksDataInSpans(ClipKeyList { m_firstClip, m_secondClip }, LabelKeyList { m_labelOverSecondClip },
                                                  m_allTracks, itemsSpans))
    .WillOnce(Return(true));
    EXPECT_CALL(*m_trackeditInteraction,
                cutItemDataIntoClipboard(::testing::_, ::testing::_, ::testing::_, ::testing::_, ::testing::_)).Times(0);

    //! [WHEN] Cutting and closing the gap on all tracks
    EXPECT_TRUE(cutAllTracksRipple());
}

TEST_F(TrackeditActionsControllerTests, KeyboardMoveRequestsPreviewInsteadOfEditingItems)
{
    muse::async::Asyncable receiver;
    std::vector<std::pair<secs_t, int> > steps;
    m_requests->itemMoveRequested().onReceive(&receiver, [&steps](secs_t timeOffset, int trackOffset) {
        steps.emplace_back(timeOffset, trackOffset);
    });
    EXPECT_CALL(*m_trackeditInteraction, moveClips(::testing::_, ::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_trackeditInteraction, moveLabels(::testing::_, ::testing::_, ::testing::_)).Times(0);

    moveItem(0.5, 0);
    moveItem(0.0, 1);
    const std::vector<std::pair<secs_t, int> > expected { { 0.5, 0 }, { 0.0, 1 } };
    EXPECT_EQ(steps, expected);
}

/**
 * Cancel always notifies about the in-progress drag edit being cancelled.
 */
TEST_F(TrackeditActionsControllerTests, AlwaysNotifiesCancelDragEdit)
{
    EXPECT_CALL(*m_trackeditInteraction, notifyAboutCancelDragEdit()).Times(1);

    cancel();
}

TEST_F(TrackeditActionsControllerTests, CancelDragPreservesTimeSelectionUntilNextEscape)
{
    bool interactionOngoing = true;
    ON_CALL(*m_projectHistory, interactionOngoing())
    .WillByDefault([&interactionOngoing] { return interactionOngoing; });
    ON_CALL(*m_selectionController, timeSelectionIsEmpty()).WillByDefault(Return(false));
    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(TrackIdList { 5 }));

    ::testing::InSequence sequence;
    EXPECT_CALL(*m_trackeditInteraction, notifyAboutCancelDragEdit()).WillOnce([&interactionOngoing] {
        interactionOngoing = false;
    });
    EXPECT_CALL(*m_trackeditInteraction, notifyAboutCancelDragEdit());
    EXPECT_CALL(*m_selectionController, resetTimeSelection());
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(5), false));

    cancel();
    cancel();
}

/**
 * [Stage 1] A clip is focused with no selection: the focus is dropped and moved onto the
 * clip's own track.
 */
TEST_F(TrackeditActionsControllerTests, ClipFocusNoSelection_DropsFocusAndFocusesTrack)
{
    //! [GIVEN] A clip is focused on track 1, nothing is selected
    ON_CALL(*m_trackNavigationController, focus())
    .WillByDefault(Return(TrackFocus::item({ 1, 100 })));

    //! [EXPECT] The focus is dropped and moved to the focused clip's track (no item focus)
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(1), false)).Times(1);

    cancel();
}

/**
 * [Stage 1] A clip is focused while clips are selected: the focus is dropped and moved onto
 * the first selected clip.
 */
TEST_F(TrackeditActionsControllerTests, ClipFocusWithClipSelection_MovesFocusToSelectedClip)
{
    //! [GIVEN] A clip is focused, and clip {2, 200} is selected
    ON_CALL(*m_trackNavigationController, focus())
    .WillByDefault(Return(TrackFocus::item({ 1, 100 })));
    ON_CALL(*m_selectionController, selectedClips())
    .WillByDefault(Return(ClipKeyList { { 2, 200 } }));

    //! [EXPECT] The focus is dropped and moved onto the selected clip
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::item({ 2, 200 }), false)).Times(1);
    EXPECT_CALL(*m_selectionController, resetSelectedClips()).Times(0);

    cancel();
}

/**
 * [Stage 1] A clip is focused while only labels are selected: the focus is dropped and moved
 * onto the first selected label.
 */
TEST_F(TrackeditActionsControllerTests, ClipFocusWithLabelSelection_MovesFocusToSelectedLabel)
{
    //! [GIVEN] A clip is focused, no clips selected, label {3, 300} is selected
    ON_CALL(*m_trackNavigationController, focus())
    .WillByDefault(Return(TrackFocus::item({ 1, 100 })));
    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(LabelKeyList { { 3, 300 } }));

    //! [EXPECT] The focus is dropped and moved onto the selected label
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::item({ 3, 300 }), false)).Times(1);

    cancel();
}

/**
 * [Stage 1] The focused clip is itself part of the clip selection: the focus is dropped, the clip
 * selection is cleared and the focus falls back to the current track.
 */
TEST_F(TrackeditActionsControllerTests, ClipFocusOnSelectedClip_DeselectsAndFocusesTrack)
{
    //! [GIVEN] Clip {2, 200} is focused and is part of the clip selection
    ON_CALL(*m_trackNavigationController, focus())
    .WillByDefault(Return(TrackFocus::item({ 2, 200 })));
    ON_CALL(*m_selectionController, selectedClips())
    .WillByDefault(Return(ClipKeyList { { 2, 200 } }));

    //! [EXPECT] The focus is dropped, the clip selection cleared and the clip's track focused
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(1);
    EXPECT_CALL(*m_selectionController, resetSelectedClips()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(2), false)).Times(1);

    cancel();
}

/**
 * [Stage 1] The focused label is itself part of the label selection: the focus is dropped, the
 * label selection is cleared and the focus falls back to the current track.
 */
TEST_F(TrackeditActionsControllerTests, LabelFocusOnSelectedLabel_DeselectsAndFocusesTrack)
{
    //! [GIVEN] Label {3, 300} is focused and is part of the label selection (no clips selected)
    ON_CALL(*m_trackNavigationController, focus())
    .WillByDefault(Return(TrackFocus::item({ 3, 300 })));
    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(LabelKeyList { { 3, 300 } }));

    //! [EXPECT] The focus is dropped, the label selection cleared and the label's track focused
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(1);
    EXPECT_CALL(*m_selectionController, resetSelectedLabels()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(3), false)).Times(1);

    cancel();
}

/**
 * A track (no item) is focused with no selection: Escape only cancels the drag edit; there is
 * no item focus to drop and no selection to reset.
 */
TEST_F(TrackeditActionsControllerTests, TrackFocusNoSelection_OnlyCancelsDragEdit)
{
    //! [GIVEN] A track (no item) is focused, nothing is selected
    ON_CALL(*m_trackNavigationController, focus())
    .WillByDefault(Return(TrackFocus::track(1)));

    //! [EXPECT] Only the drag edit is cancelled
    EXPECT_CALL(*m_trackeditInteraction, notifyAboutCancelDragEdit()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(0);
    EXPECT_CALL(*m_trackNavigationController, setFocus(::testing::_, ::testing::_)).Times(0);

    cancel();
}

/**
 * [Stage 2] A track is focused while clips are selected: the clip selection is reset and the
 * focus stays on the current track.
 */
TEST_F(TrackeditActionsControllerTests, TrackFocusWithClipSelection_ResetsSelectionAndFocusesTrack)
{
    //! [GIVEN] Track 1 is focused (no item), and clip {2, 200} is selected
    ON_CALL(*m_trackNavigationController, focus())
    .WillByDefault(Return(TrackFocus::track(1)));
    ON_CALL(*m_selectionController, selectedClips())
    .WillByDefault(Return(ClipKeyList { { 2, 200 } }));

    //! [EXPECT] The clip selection is reset and the current (focused) track is focused
    EXPECT_CALL(*m_selectionController, resetSelectedClips()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(1), false)).Times(1);
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(0);

    cancel();
}

/**
 * [Stage 2] Clips are selected with nothing focused: the clip selection is reset and the focus
 * moves to the selected clip's track.
 */
TEST_F(TrackeditActionsControllerTests, ClipSelectionNoFocus_ResetsSelectionAndFocusesClipTrack)
{
    //! [GIVEN] Nothing focused, clip {2, 200} selected, no track selected
    ON_CALL(*m_selectionController, selectedClips())
    .WillByDefault(Return(ClipKeyList { { 2, 200 } }));
    ON_CALL(*m_selectionController, selectedClipsInTrackOrder())
    .WillByDefault(Return(ClipKeyList { { 2, 200 } }));

    //! [EXPECT] The clip selection is reset and the clip's track is focused
    EXPECT_CALL(*m_selectionController, resetSelectedClips()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(2), false)).Times(1);
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(0);

    cancel();
}

/**
 * [Stage 2] Labels are selected with nothing focused: the label selection is reset and the focus
 * moves to the selected label's track.
 */
TEST_F(TrackeditActionsControllerTests, LabelSelectionNoFocus_ResetsSelectionAndFocusesLabelTrack)
{
    //! [GIVEN] Nothing focused, no clips selected, label {3, 300} selected
    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(LabelKeyList { { 3, 300 } }));
    ON_CALL(*m_selectionController, selectedLabelsInTrackOrder())
    .WillByDefault(Return(LabelKeyList { { 3, 300 } }));

    //! [EXPECT] The label selection is reset and the label's track is focused
    EXPECT_CALL(*m_selectionController, resetSelectedLabels()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(3), false)).Times(1);
    EXPECT_CALL(*m_selectionController, resetSelectedClips()).Times(0);

    cancel();
}

/**
 * [Stage 2] A data range (time) selection with nothing focused: the time selection is reset and
 * the focus moves to the selected track.
 */
TEST_F(TrackeditActionsControllerTests, TimeSelectionNoFocus_ResetsTimeSelectionAndFocusesTrack)
{
    //! [GIVEN] Nothing focused, no clips/labels, a time selection on track 5
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 5 }));

    //! [EXPECT] The time selection is reset and the selected track is focused
    EXPECT_CALL(*m_selectionController, resetTimeSelection()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, setFocus(TrackFocus::track(5), false)).Times(1);
    EXPECT_CALL(*m_selectionController, resetSelectedClips()).Times(0);
    EXPECT_CALL(*m_selectionController, resetSelectedLabels()).Times(0);

    cancel();
}

/**
 * Nothing is focused and nothing is selected: Escape only cancels the drag edit.
 */
TEST_F(TrackeditActionsControllerTests, NoFocusNoSelection_OnlyCancelsDragEdit)
{
    //! [EXPECT] Only the drag edit is cancelled, nothing else changes
    EXPECT_CALL(*m_trackeditInteraction, notifyAboutCancelDragEdit()).Times(1);
    EXPECT_CALL(*m_trackNavigationController, resetNavigation()).Times(0);
    EXPECT_CALL(*m_trackNavigationController, setFocus(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_selectionController, resetTimeSelection()).Times(0);

    cancel();
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderMixesOnlyTheSelectedWaveTracks)
{
    //! [GIVEN] A mono, a label and a stereo track are selected
    addTrack(1, TrackType::Mono);
    addTrack(2, TrackType::Label);
    addTrack(3, TrackType::Stereo);
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 1, 2, 3 }));

    //! [EXPECT] Only the wave tracks are mixed, replacing them
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(TrackIdList { 1, 3 }, false))
    .WillOnce(Return(muse::RetVal<TrackId>::make_ok(4)));

    //! [WHEN] Mix and render is triggered
    EXPECT_TRUE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderToNewTrackKeepsTheOriginals)
{
    //! [GIVEN] A mono track is selected
    addTrack(1, TrackType::Mono);
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 1 }));

    //! [EXPECT] The mix goes to a new track
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(TrackIdList { 1 }, true))
    .WillOnce(Return(muse::RetVal<TrackId>::make_ok(2)));

    //! [WHEN] Mix and render to new track is triggered
    EXPECT_TRUE(mixAndRender(true));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderWithNothingSelectedMixesEveryAudioTrack)
{
    //! [GIVEN] A project with a mono, a label and a stereo track
    addTrack(1, TrackType::Mono);
    addTrack(2, TrackType::Label);
    addTrack(3, TrackType::Stereo);
    ON_CALL(*m_trackeditProject, trackIdList())
    .WillByDefault(Return(TrackIdList { 1, 2, 3 }));

    //! [GIVEN] No track is selected
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList {}));

    //! [EXPECT] Every audio track is mixed
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(TrackIdList { 1, 3 }, false))
    .WillOnce(Return(muse::RetVal<TrackId>::make_ok(4)));

    //! [WHEN] Mix and render is triggered
    EXPECT_TRUE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderSkipsMutedTracks)
{
    //! [GIVEN] Two audio tracks are selected, the second one muted
    addTrack(1, TrackType::Mono);
    addTrack(2, TrackType::Mono, true /*mute*/);
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 1, 2 }));

    //! [EXPECT] Only the unmuted track is mixed
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(TrackIdList { 1 }, false))
    .WillOnce(Return(muse::RetVal<TrackId>::make_ok(3)));

    //! [WHEN] Mix and render is triggered
    EXPECT_TRUE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderWithASoloedTrackMixesOnlySoloedTracks)
{
    //! [GIVEN] Three audio tracks are selected, the second one soloed and the third one soloed but muted
    addTrack(1, TrackType::Mono);
    addTrack(2, TrackType::Mono, false /*mute*/, true /*solo*/);
    addTrack(3, TrackType::Stereo, true /*mute*/, true /*solo*/);
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 1, 2, 3 }));

    //! [EXPECT] Only the soloed tracks are mixed, as solo wins over mute
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(TrackIdList { 2, 3 }, false))
    .WillOnce(Return(muse::RetVal<TrackId>::make_ok(4)));

    //! [WHEN] Mix and render is triggered
    EXPECT_TRUE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderIgnoresSelectedTracksSilencedByASoloElsewhere)
{
    //! [GIVEN] An unselected track is soloed, so the selected track is not heard
    addTrack(1, TrackType::Mono);
    addTrack(2, TrackType::Mono, false /*mute*/, true /*solo*/);
    openProject({ 1, 2 });
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 1 }));

    //! [EXPECT] Nothing is mixed
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(::testing::_, ::testing::_)).Times(0);

    //! [WHEN] Mix and render is triggered
    EXPECT_FALSE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderWithoutSelectedWaveTracksDoesNothing)
{
    //! [GIVEN] Only a label track is selected
    addTrack(1, TrackType::Label);
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 1 }));

    //! [EXPECT] Nothing is mixed
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(::testing::_, ::testing::_)).Times(0);

    //! [WHEN] Mix and render is triggered
    EXPECT_FALSE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderWithoutAudioTracksDoesNothing)
{
    //! [GIVEN] Nothing is selected in a project that has only a label track
    addTrack(1, TrackType::Label);
    openProject({ 1 });
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList {}));

    //! [EXPECT] Nothing is mixed
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(::testing::_, ::testing::_)).Times(0);

    //! [WHEN] Mix and render is triggered
    EXPECT_FALSE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, MixAndRenderSkipsEmptyTracks)
{
    //! [GIVEN] Two mono tracks are selected, the second one without any clips
    addTrack(1, TrackType::Mono);
    addTrack(2, TrackType::Mono);
    ON_CALL(*m_trackeditProject, clipList(TrackId(2)))
    .WillByDefault(Return(muse::async::NotifyList<Clip> {}));
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(TrackIdList { 1, 2 }));

    //! [EXPECT] Only the track with audio is mixed
    EXPECT_CALL(*m_trackeditInteraction, mixAndRender(TrackIdList { 1 }, false))
    .WillOnce(Return(muse::RetVal<TrackId>::make_ok(3)));

    //! [WHEN] Mix and render is triggered
    EXPECT_TRUE(mixAndRender(false));
}

TEST_F(TrackeditActionsControllerTests, SelectTimeCountsFromTheProjectStart)
{
    setTimeSelection(4.0, 6.0);

    expectTimeSelection(1.0, 2.5);

    EXPECT_TRUE(selectTime({
            { TRACKEDIT_START_PARAM, muse::Val(1.0) },
            { TRACKEDIT_END_PARAM, muse::Val(2.5) },
            { std::string(SelectTimeRelativeToContract::key), muse::Val("ProjectStart") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTimeCountsBackFromTheProjectEnd)
{
    setTimeSelection(4.0, 6.0);
    ON_CALL(*m_trackeditProject, totalTime()).WillByDefault(Return(secs_t(10.0)));

    expectTimeSelection(7.0, 9.0);

    EXPECT_TRUE(selectTime({
            { TRACKEDIT_START_PARAM, muse::Val(1.0) },
            { TRACKEDIT_END_PARAM, muse::Val(3.0) },
            { std::string(SelectTimeRelativeToContract::key), muse::Val("ProjectEnd") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTimeOffsetsBothEdgesOfTheSelection)
{
    setTimeSelection(2.0, 5.0);

    expectTimeSelection(1.0, 6.0);

    EXPECT_TRUE(selectTime({
            { TRACKEDIT_START_PARAM, muse::Val(-1.0) },
            { TRACKEDIT_END_PARAM, muse::Val(1.0) },
            { std::string(SelectTimeRelativeToContract::key), muse::Val("Selection") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTimeClampsTimesBeforeTheProjectStart)
{
    setTimeSelection(4.0, 6.0);

    expectTimeSelection(0.0, 1.0);

    EXPECT_TRUE(selectTime({
            { TRACKEDIT_START_PARAM, muse::Val(-2.0) },
            { TRACKEDIT_END_PARAM, muse::Val(1.0) },
            { std::string(SelectTimeRelativeToContract::key), muse::Val("ProjectStart") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTimeRejectsAnUnknownRelativeTo)
{
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(::testing::_, ::testing::_)).Times(0);

    const muse::Ret ret = selectTime({
            { TRACKEDIT_START_PARAM, muse::Val(1.0) },
            { TRACKEDIT_END_PARAM, muse::Val(2.0) },
            { std::string(SelectTimeRelativeToContract::key), muse::Val("Unknown") },
        });

    EXPECT_EQ(ret.code(), static_cast<int>(muse::Ret::Code::BadArgs));
}

TEST_F(TrackeditActionsControllerTests, SelectTimeRejectsAMissingRelativeTo)
{
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(::testing::_, ::testing::_)).Times(0);

    const muse::Ret ret = selectTime({ { TRACKEDIT_START_PARAM, muse::Val(1.0) }, { TRACKEDIT_END_PARAM, muse::Val(2.0) } });

    EXPECT_EQ(ret.code(), static_cast<int>(muse::Ret::Code::BadArgs));
}

TEST_F(TrackeditActionsControllerTests, SelectTracksSetReplacesTheSelection)
{
    openProject({ 10, 11, 12, 13 });
    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(TrackIdList { 10 }));

    EXPECT_CALL(*m_selectionController, setSelectedTracks(TrackIdList { 11, 12 }, true));

    EXPECT_TRUE(selectTracks({
            { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(1) },
            { "trackCount", muse::Val(2) },
            { std::string(SelectTracksModeContract::key), muse::Val("Set") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTracksAddExtendsTheSelection)
{
    openProject({ 10, 11, 12, 13 });
    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(TrackIdList { 10 }));

    EXPECT_CALL(*m_selectionController, setSelectedTracks(TrackIdList { 10, 12 }, true));

    EXPECT_TRUE(selectTracks({
            { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(2) },
            { "trackCount", muse::Val(1) },
            { std::string(SelectTracksModeContract::key), muse::Val("Add") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTracksRemoveReducesTheSelection)
{
    openProject({ 10, 11, 12, 13 });
    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(TrackIdList { 10, 11, 12 }));

    EXPECT_CALL(*m_selectionController, setSelectedTracks(TrackIdList { 10, 12 }, true));

    EXPECT_TRUE(selectTracks({
            { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(1) },
            { "trackCount", muse::Val(1) },
            { std::string(SelectTracksModeContract::key), muse::Val("Remove") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTracksStopsAtTheLastTrack)
{
    openProject({ 10, 11, 12, 13 });

    EXPECT_CALL(*m_selectionController, setSelectedTracks(TrackIdList { 12, 13 }, true));

    EXPECT_TRUE(selectTracks({
            { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(2) },
            { "trackCount", muse::Val(10) },
            { std::string(SelectTracksModeContract::key), muse::Val("Set") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectTracksRejectsAnIndexOutOfRange)
{
    openProject({ 10, 11, 12, 13 });

    EXPECT_CALL(*m_selectionController, setSelectedTracks(::testing::_, ::testing::_)).Times(0);

    const muse::Ret ret = selectTracks({
            { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(4) },
            { std::string(SelectTracksModeContract::key), muse::Val("Set") },
        });

    EXPECT_EQ(ret.code(), static_cast<int>(muse::Ret::Code::BadArgs));
}

TEST_F(TrackeditActionsControllerTests, SelectTracksRejectsAMissingMode)
{
    openProject({ 10, 11, 12, 13 });

    EXPECT_CALL(*m_selectionController, setSelectedTracks(::testing::_, ::testing::_)).Times(0);

    const muse::Ret ret = selectTracks({ { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(1) } });

    EXPECT_EQ(ret.code(), static_cast<int>(muse::Ret::Code::BadArgs));
}

TEST_F(TrackeditActionsControllerTests, SelectSetsTracksAndTime)
{
    openProject({ 10, 11, 12, 13 });
    setTimeSelection(4.0, 6.0);

    EXPECT_CALL(*m_selectionController, setSelectedTracks(TrackIdList { 11, 12 }, true));
    expectTimeSelection(0.0, 5.0);

    EXPECT_TRUE(select({
            { TRACKEDIT_START_PARAM, muse::Val(0.0) },
            { TRACKEDIT_END_PARAM, muse::Val(5.0) },
            { std::string(SelectTimeRelativeToContract::key), muse::Val("ProjectStart") },
            { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(1) },
            { "trackCount", muse::Val(2) },
            { std::string(SelectTracksModeContract::key), muse::Val("Set") },
        }));
}

TEST_F(TrackeditActionsControllerTests, SelectChangesNothingWhenTheTimePartIsInvalid)
{
    openProject({ 10, 11, 12, 13 });

    EXPECT_CALL(*m_selectionController, setSelectedTracks(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(::testing::_, ::testing::_)).Times(0);

    const muse::Ret ret = select({
            { std::string(SelectTimeRelativeToContract::key), muse::Val("Unknown") },
            { std::string(SelectTracksModeContract::key), muse::Val("Set") },
        });

    EXPECT_EQ(ret.code(), static_cast<int>(muse::Ret::Code::BadArgs));
}

TEST_F(TrackeditActionsControllerTests, SelectChangesNothingWhenTheTracksPartIsInvalid)
{
    openProject({ 10, 11, 12, 13 });

    EXPECT_CALL(*m_selectionController, setSelectedTracks(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(::testing::_, ::testing::_)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(::testing::_, ::testing::_)).Times(0);

    const muse::Ret ret = select({
            { TRACKEDIT_START_PARAM, muse::Val(1.0) },
            { TRACKEDIT_END_PARAM, muse::Val(2.0) },
            { std::string(SelectTimeRelativeToContract::key), muse::Val("ProjectStart") },
            { TRACKEDIT_TRACK_INDEX_PARAM, muse::Val(9) },
            { std::string(SelectTracksModeContract::key), muse::Val("Set") },
        });

    EXPECT_EQ(ret.code(), static_cast<int>(muse::Ret::Code::BadArgs));
}

TEST_F(TrackeditActionsControllerTests, SelectNextClipSelectsTheClipAtTheCursorWhenNothingIsSelected)
{
    openClipsProject();

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 1, 11 } }, true));

    EXPECT_TRUE(selectNextClip());
}

TEST_F(TrackeditActionsControllerTests, SelectNextClipMovesToTheNextClipInTimeAcrossTracks)
{
    openClipsProject();
    setSelectedClips({ ClipKey { 1, 11 } });

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 3, 31 } }, true));

    EXPECT_TRUE(selectNextClip());
}

TEST_F(TrackeditActionsControllerTests, SelectNextClipSearchesOnlyTheSelectedTracks)
{
    openClipsProject();
    setSelectedClips({ ClipKey { 1, 11 } });
    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(TrackIdList { 1 }));

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 1, 12 } }, true));

    EXPECT_TRUE(selectNextClip());
}

TEST_F(TrackeditActionsControllerTests, SelectNextClipStartsFromTheTimeSelectionWhenNoClipIsSelected)
{
    openClipsProject();
    setTimeSelection(3.0, 3.0);

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 1, 12 } }, true));

    EXPECT_TRUE(selectNextClip());
}

TEST_F(TrackeditActionsControllerTests, SelectNextClipSelectsAllClipsWithTheSameStartAndEnd)
{
    openProject({ 1, 2 });
    setClips(1, { { 11, 0.0, 5.0 } });
    setClips(2, { { 21, 0.0, 5.0 } });

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 1, 11 }, ClipKey { 2, 21 } }, true));

    EXPECT_TRUE(selectNextClip());
}

TEST_F(TrackeditActionsControllerTests, SelectNextClipFailsAfterTheLastClip)
{
    openClipsProject();
    setSelectedClips({ ClipKey { 1, 12 } });

    EXPECT_CALL(*m_selectionController, setSelectedClips(::testing::_, ::testing::_)).Times(0);

    EXPECT_FALSE(selectNextClip());
}

TEST_F(TrackeditActionsControllerTests, SelectNextClipMovesPastTheLastSelectedClip)
{
    openProject({ 1 });
    setClips(1, { { 11, 0.0, 5.0 }, { 12, 10.0, 15.0 }, { 13, 20.0, 25.0 } });
    setSelectedClips({ ClipKey { 1, 11 }, ClipKey { 1, 12 } });

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 1, 13 } }, true));

    EXPECT_TRUE(selectNextClip());
}

TEST_F(TrackeditActionsControllerTests, SelectPreviousClipMovesBeforeTheFirstSelectedClip)
{
    openProject({ 1 });
    setClips(1, { { 11, 0.0, 5.0 }, { 12, 10.0, 15.0 }, { 13, 20.0, 25.0 } });
    setSelectedClips({ ClipKey { 1, 12 }, ClipKey { 1, 13 } });

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 1, 11 } }, true));

    EXPECT_TRUE(selectPreviousClip());
}

TEST_F(TrackeditActionsControllerTests, SelectPreviousClipMovesToThePreviousClipInTimeAcrossTracks)
{
    openClipsProject();
    setSelectedClips({ ClipKey { 1, 12 } });

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 3, 31 } }, true));

    EXPECT_TRUE(selectPreviousClip());
}

TEST_F(TrackeditActionsControllerTests, SelectPreviousClipSelectsTheLastClipBeforeTheCursor)
{
    openClipsProject();
    setTimeSelection(20.0, 20.0);

    EXPECT_CALL(*m_selectionController, setSelectedClips(ClipKeyList { ClipKey { 1, 12 } }, true));

    EXPECT_TRUE(selectPreviousClip());
}

TEST_F(TrackeditActionsControllerTests, SelectPreviousClipFailsBeforeTheFirstClip)
{
    openClipsProject();
    setSelectedClips({ ClipKey { 1, 11 } });

    EXPECT_CALL(*m_selectionController, setSelectedClips(::testing::_, ::testing::_)).Times(0);

    EXPECT_FALSE(selectPreviousClip());
}
}
