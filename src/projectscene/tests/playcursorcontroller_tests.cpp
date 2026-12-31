/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include <set>

#include "projectscene/view/playcursor/playcursorcontroller.h"
#include "projectscene/view/timeline/timelinecontext.h"
#include "projectscene/internal/projectviewstate.h"

#include "snaptestaccess.h"

#include "context/tests/mocks/globalcontextmock.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "mocks/audiooutputmock.h"
#include "playback/tests/mocks/playbackmock.h"
#include "playback/tests/mocks/playbackcontrollermock.h"
#include "context/tests/mocks/playbackstatemock.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"
#include "rcommand/tests/mocks/commanddispatchermock.h"

#include "playback/playbackcommands.h"

using namespace ::testing;

namespace au::projectscene {
//! Exercises PlayCursorController's seek/play-region dispatch.
//! Snap is applied by the caller via TimelineContext::positionToTime(x, true)
//! before passing the time to seekToTime/setPlaybackRegionByTime.
//! Default zoom (1.0) / frame start (0.0) make position and time 1:1.
class PlayCursorControllerTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_project = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        m_trackeditProject = std::make_shared<NiceMock<trackedit::TrackeditProjectMock> >();
        m_viewState = std::make_shared<ProjectViewState>(muse::modularity::globalCtx());
        m_playback = std::make_shared<NiceMock<playback::PlaybackMock> >();
        m_playbackController = std::make_shared<NiceMock<playback::PlaybackControllerMock> >();
        m_audioOutput = std::make_shared<NiceMock<playback::AudioOutputMock> >();
        m_playbackState = std::make_shared<NiceMock<context::PlaybackStateMock> >();
        m_commandDispatcher = std::make_shared<NiceMock<muse::rcommand::CommandDispatcherMock> >();

        ON_CALL(*m_commandDispatcher, dispatch(_, _))
        .WillByDefault(Invoke(&PlayCursorControllerTests::okResponse));
        ON_CALL(*m_globalContext, currentProject())
        .WillByDefault(Return(m_project));
        ON_CALL(*m_globalContext, currentTrackeditProject())
        .WillByDefault(Return(m_trackeditProject));
        ON_CALL(*m_globalContext, playbackState())
        .WillByDefault(Return(m_playbackState));
        ON_CALL(*m_project, viewState())
        .WillByDefault(Return(m_viewState));
        ON_CALL(*m_playback, audioOutput())
        .WillByDefault(Return(m_audioOutput));
        ON_CALL(*m_audioOutput, sampleRate())
        .WillByDefault(Return(static_cast<uint64_t>(44100)));
        ON_CALL(*m_trackeditProject, timeSignature())
        .WillByDefault(Return(trackedit::TimeSignature { 120.0, 4, 4 }));
        ON_CALL(*m_playbackState, isPlaying())
        .WillByDefault(Return(false));
        ON_CALL(*m_playbackState, playbackPosition())
        .WillByDefault(Return(muse::secs_t(0.0)));

        m_context = new TimelineContext();
        SnapTestAccess::wireContext(m_context, m_globalContext, m_playback);

        m_controller = new PlayCursorController();
        SnapTestAccess::wireCursor(m_controller, m_globalContext, m_commandDispatcher, m_playbackController);
        m_controller->setTimelineContext(m_context);
    }

    void TearDown() override
    {
        delete m_controller;
        delete m_context;
    }

    static muse::async::Promise<muse::rcommand::Response> okResponse(const muse::rcommand::Request& request, bool)
    {
        return muse::async::make_promise<muse::rcommand::Response>([request](auto resolve) {
            return resolve(muse::rcommand::make_response(request, muse::make_ok()));
        });
    }

    void useGridSnapOff(const std::set<muse::secs_t>& boundaries)
    {
        m_viewState->setIsSnapEnabled(false);
        m_viewState->setItemsBoundaries(boundaries);
    }

    void useGridSnapOn(SnapType type)
    {
        m_viewState->setIsSnapEnabled(true);
        m_viewState->setSnapType(type);
    }

    //! NOTE Frame moves persist the zoom state into the AU3 project, which the mocks do not provide
    muse::async::Channel<muse::secs_t> usePositionUpdatesWithoutViewState()
    {
        ON_CALL(*m_project, viewState())
        .WillByDefault(Return(IProjectViewStatePtr()));
        muse::async::Channel<muse::secs_t> positionChanged;
        ON_CALL(*m_playbackState, playbackPositionChanged())
        .WillByDefault(Return(positionChanged));
        m_controller->init();
        return positionChanged;
    }

    std::shared_ptr<NiceMock<context::GlobalContextMock> > m_globalContext;
    std::shared_ptr<NiceMock<project::AudacityProjectMock> > m_project;
    std::shared_ptr<NiceMock<trackedit::TrackeditProjectMock> > m_trackeditProject;
    std::shared_ptr<ProjectViewState> m_viewState;
    std::shared_ptr<NiceMock<playback::PlaybackMock> > m_playback;
    std::shared_ptr<NiceMock<playback::PlaybackControllerMock> > m_playbackController;
    std::shared_ptr<NiceMock<playback::AudioOutputMock> > m_audioOutput;
    std::shared_ptr<NiceMock<context::PlaybackStateMock> > m_playbackState;
    std::shared_ptr<NiceMock<muse::rcommand::CommandDispatcherMock> > m_commandDispatcher;

    TimelineContext* m_context = nullptr;
    PlayCursorController* m_controller = nullptr;
};

TEST_F(PlayCursorControllerTests, SeekToTime_GridSnapOff_SnapsToBoundary)
{
    //! CASE Seeking near an item boundary dispatches a seek at the snapped boundary.
    //! Snap is applied by the caller via positionToTime(x, true).
    useGridSnapOff({ 10.0 });

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    double time = m_context->positionToTime(10.5, true); // within the 4px(=4s at zoom 1) clip-snap tolerance
    m_controller->seekToTime(time);

    EXPECT_EQ(captured.command, playback::PLAYBACK_SEEK_COMMAND);
    EXPECT_TRUE(captured.params.contains(playback::PLAYBACK_SEEK_TIME_PARAM));
    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 10.0);
    EXPECT_FALSE(captured.params.at(playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM).toBool());
}

TEST_F(PlayCursorControllerTests, SeekToTime_GridSnapOff_FarFromBoundary_UsesRawTime)
{
    //! CASE Outside the snap tolerance, the raw time is used.
    useGridSnapOff({ 10.0 });

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    double time = m_context->positionToTime(20.0, true); // 10s away from the only boundary
    m_controller->seekToTime(time);

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 20.0);
}

TEST_F(PlayCursorControllerTests, SeekToTime_GridSnapOn_SnapsToGrid)
{
    //! CASE With grid snap on, the seek lands on the nearest grid line.
    useGridSnapOn(SnapType::Seconds);

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    double time = m_context->positionToTime(7.4, true);
    m_controller->seekToTime(time);

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 7.0);
}

TEST_F(PlayCursorControllerTests, SeekToTime_NegativeTime_ClampsToZero_WhenNotAtStart)
{
    //! CASE A negative time seeks to 0, provided we are not already there.
    useGridSnapOff({});
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(5.0)));

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->seekToTime(-3.0);

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 0.0);
}

TEST_F(PlayCursorControllerTests, SeekToTime_NegativeTime_AlreadyAtStart_DoesNotDispatch)
{
    //! CASE Negative time while already at 0 is a no-op.
    useGridSnapOff({});
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(0.0)));

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->seekToTime(-3.0);
}

TEST_F(PlayCursorControllerTests, SeekToTime_TargetOutsideFrame_MovesFrame)
{
    //! CASE A plain seek to a time outside the visible frame scrolls the frame to keep the cursor visible.
    muse::async::Channel<muse::secs_t> positionChanged = usePositionUpdatesWithoutViewState();
    const double frameStart = m_context->frameStartTime();

    m_controller->seekToTime(30.0);
    positionChanged.send(30.0);

    EXPECT_NE(m_context->frameStartTime(), frameStart);
}

TEST_F(PlayCursorControllerTests, SeekToTimeKeepingView_TargetOutsideFrame_LeavesFrame)
{
    //! CASE Seeking with the view kept dispatches the seek but leaves the frame where it was.
    muse::async::Channel<muse::secs_t> positionChanged = usePositionUpdatesWithoutViewState();
    const double frameStart = m_context->frameStartTime();

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->seekToTimeKeepingView(30.0);
    positionChanged.send(30.0);

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 30.0);
    EXPECT_DOUBLE_EQ(m_context->frameStartTime(), frameStart);
}

TEST_F(PlayCursorControllerTests, SeekToTimeKeepingView_AffectsOnlyTheNextSeek)
{
    //! CASE The view is kept for that one seek only; a following plain seek scrolls again.
    muse::async::Channel<muse::secs_t> positionChanged = usePositionUpdatesWithoutViewState();
    const double frameStart = m_context->frameStartTime();

    m_controller->seekToTimeKeepingView(30.0);
    positionChanged.send(30.0);
    m_controller->seekToTime(60.0);
    positionChanged.send(60.0);

    EXPECT_NE(m_context->frameStartTime(), frameStart);
}

TEST_F(PlayCursorControllerTests, SetPlaybackRegionByTime_SnapsAndClampsEdges)
{
    //! CASE Region edges snap to boundaries and are clamped to >= 0.
    useGridSnapOff({ 10.0 });

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    double t1 = m_context->positionToTime(-3.0, true); // negative — clamped to 0 by setPlaybackRegionByTime
    double t2 = m_context->positionToTime(10.4, true); // snaps to 10.0
    m_controller->setPlaybackRegionByTime(t1, t2);

    EXPECT_EQ(captured.command, playback::PLAYBACK_CHANGE_PLAY_REGION_COMMAND);
    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_CHANGE_PLAY_REGION_START_PARAM).toDouble(), 0.0);
    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_CHANGE_PLAY_REGION_END_PARAM).toDouble(), 10.0);
}

TEST_F(PlayCursorControllerTests, PositionTickWhilePaused_DoesNotScrollView)
{
    //! CASE Residual engine ticks after pausing must not scroll a view the
    //! user scrolled/zoomed away; the cursor position itself still updates.
    ON_CALL(*m_playbackState, playbackStatus())
    .WillByDefault(Return(playback::PlaybackStatus::Paused));

    m_context->onResizeFrameWidth(100.0); // frame = [0, 100]s at zoom 1

    SnapTestAccess::updatePositionX(m_controller, muse::secs_t(500.0)); // play head far off-screen

    EXPECT_DOUBLE_EQ(m_context->frameStartTime(), 0.0);
    EXPECT_DOUBLE_EQ(m_controller->positionX(), 500.0);
}

TEST_F(PlayCursorControllerTests, PositionChangeWhileStopped_BringsViewToCursor)
{
    //! CASE Position changes from stop/seek still scroll the cursor into view.
    ON_CALL(*m_playbackState, playbackStatus())
    .WillByDefault(Return(playback::PlaybackStatus::Stopped));
    // no view state: moving the frame would persist zoom into the au3 project
    ON_CALL(*m_project, viewState())
    .WillByDefault(Return(nullptr));

    m_context->onResizeFrameWidth(100.0); // frame = [0, 100]s at zoom 1

    SnapTestAccess::updatePositionX(m_controller, muse::secs_t(500.0));

    EXPECT_GT(m_context->frameStartTime(), 0.0);
    EXPECT_LE(m_context->frameStartTime(), 500.0);
    EXPECT_GE(m_context->frameEndTime(), 500.0);
}

//! Seek gesture: pressing in the track area must never move the playhead by
//! itself — the seek is deferred to the release. A plain click seeks to the
//! pressed time; a drag selection seeks to the selection start, but only when
//! stopped.
//!
//! endSeekGesture()'s return value is the contract the view branches on: true
//! means "the playhead was repositioned, playback position state may be
//! updated", false means "leave both the playhead and the next playback start
//! position alone".
//! Default zoom (1.0) / frame start (0.0) make position and time 1:1.

TEST_F(PlayCursorControllerTests, SeekGesture_Press_DoesNotDispatchSeek)
{
    //! CASE Mousedown alone must not move the playhead.
    useGridSnapOff({});

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
}

TEST_F(PlayCursorControllerTests, SeekGesture_PlainClick_SeeksOnRelease)
{
    //! CASE A press + release without dragging seeks to the pressed time on release.
    useGridSnapOff({});

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    EXPECT_TRUE(m_controller->endSeekGesture(20.0));

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 20.0);
    EXPECT_FALSE(captured.params.at(playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM).toBool());
}

TEST_F(PlayCursorControllerTests, SeekGesture_ClickWithinDragThreshold_StillSeeks)
{
    //! CASE Small jitter below the drag threshold is still a click.
    useGridSnapOff({});

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->updateSeekGesture(22.0, 52.0); // < 5px in both axes
    EXPECT_TRUE(m_controller->endSeekGesture(20.0));

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 20.0);
}

TEST_F(PlayCursorControllerTests, SeekGesture_ClickAppliesSnap)
{
    //! CASE The deferred seek is snapped exactly like a direct seekToTime.
    useGridSnapOff({ 10.0 });

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->beginSeekGesture(10.5, 10.5, 50.0); // within the 4px(=4s at zoom 1) clip-snap tolerance
    EXPECT_TRUE(m_controller->endSeekGesture(10.5));

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 10.0);
}

TEST_F(PlayCursorControllerTests, SeekGesture_Press_ThenDrag_DoesNotSeekDuringDrag)
{
    //! CASE The playhead stays put while a selection is being dragged.
    useGridSnapOff({});

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->updateSeekGesture(30.0, 50.0);
    m_controller->updateSeekGesture(40.0, 50.0);
}

TEST_F(PlayCursorControllerTests, SeekGesture_DragWhenStopped_SeeksToSelectionStartOnRelease)
{
    //! CASE A drag selection made right-to-left moves the playhead to the
    //! selection start, not to the pressed time.
    useGridSnapOff({});

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->beginSeekGesture(40.0, 40.0, 50.0);
    m_controller->updateSeekGesture(20.0, 50.0);
    EXPECT_TRUE(m_controller->endSeekGesture(20.0));

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 20.0);
    EXPECT_FALSE(captured.params.at(playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM).toBool());
}

TEST_F(PlayCursorControllerTests, SeekGesture_DragWhenStopped_SelectionStartOutsideFrame_LeavesFrame)
{
    //! CASE A drag selection that auto-scrolled past the initial frame moves the
    //! playhead to the selection start without scrolling the view back to it.
    muse::async::Channel<muse::secs_t> positionChanged = usePositionUpdatesWithoutViewState();
    m_context->onResizeFrameWidth(100.0);
    m_context->moveToFrameTime(200.0); // frame = [200, 300]s at zoom 1, auto-scrolled during the drag
    const double frameStart = m_context->frameStartTime();

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->updateSeekGesture(300.0, 50.0);
    EXPECT_TRUE(m_controller->endSeekGesture(20.0));
    positionChanged.send(20.0);

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 20.0);
    EXPECT_DOUBLE_EQ(m_context->frameStartTime(), frameStart);
}

TEST_F(PlayCursorControllerTests, SeekGesture_VerticalDragWhenStopped_SeeksToSelectionStart)
{
    //! CASE A vertical drag (zero-width, multi-track selection) still moves the
    //! playhead, so the input is never lost.
    useGridSnapOff({});

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->updateSeekGesture(20.0, 80.0);
    EXPECT_TRUE(m_controller->endSeekGesture(20.0));

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 20.0);
}

TEST_F(PlayCursorControllerTests, SeekGesture_DragWhilePaused_DoesNotSeek)
{
    //! CASE Paused counts as not stopped: a drag selection keeps the playhead.
    useGridSnapOff({});
    ON_CALL(*m_playbackState, playbackStatus())
    .WillByDefault(Return(playback::PlaybackStatus::Paused));

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->updateSeekGesture(30.0, 50.0);
    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SeekGesture_DragWhileRecording_DoesNotSeek)
{
    //! CASE A drag selection during recording keeps the playhead.
    useGridSnapOff({});
    ON_CALL(*m_globalContext, isRecording())
    .WillByDefault(Return(true));

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->updateSeekGesture(30.0, 50.0);
    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SeekGesture_Cancel_DoesNotSeek)
{
    //! CASE A canceled gesture (e.g. the press turned into an item drag or a
    //! double-click took over) never seeks.
    useGridSnapOff({});

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->cancelSeekGesture();
    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SelectionExtendGesture_WhenStopped_SeeksToSelectionStartOnRelease)
{
    //! CASE Shift+clicking to the left of the playhead extends the selection leftwards:
    //! the playhead moves to the new selection start, as for a drag selection, so
    //! pressing play plays the selection
    useGridSnapOff({});

    muse::rcommand::Request captured;
    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .WillOnce(DoAll(SaveArg<0>(&captured), Invoke(&PlayCursorControllerTests::okResponse)));

    m_controller->beginSelectionExtendGesture();
    EXPECT_TRUE(m_controller->endSeekGesture(20.0));

    EXPECT_DOUBLE_EQ(captured.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble(), 20.0);
    EXPECT_FALSE(captured.params.at(playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM).toBool());
}

TEST_F(PlayCursorControllerTests, SelectionExtendGesture_Press_DoesNotDispatchSeek)
{
    //! CASE The Shift+press alone does not move the playhead
    useGridSnapOff({});

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSelectionExtendGesture();
}

TEST_F(PlayCursorControllerTests, SelectionExtendGesture_WhilePlaying_DoesNotSeek)
{
    //! CASE As for a drag selection, Shift+click during playback keeps the playhead
    //! and leaves the position playback returns to alone
    useGridSnapOff({});
    ON_CALL(*m_playbackState, isPlaying())
    .WillByDefault(Return(true));

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);
    EXPECT_CALL(*m_playbackController, setLastPlaybackSeekTime(_))
    .Times(0);

    m_controller->beginSelectionExtendGesture();
    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SelectionExtendGesture_WhilePaused_DoesNotSeek)
{
    //! CASE Paused counts as not stopped
    useGridSnapOff({});
    ON_CALL(*m_playbackState, playbackStatus())
    .WillByDefault(Return(playback::PlaybackStatus::Paused));

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSelectionExtendGesture();
    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SelectionExtendGesture_Cancel_DoesNotSeek)
{
    useGridSnapOff({});

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    m_controller->beginSelectionExtendGesture();
    m_controller->cancelSeekGesture();
    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SeekGesture_EndWithoutBegin_IsNoop)
{
    //! CASE Releases without a matching press (item drags never begin a
    //! gesture) do nothing.
    useGridSnapOff({});

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);

    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SeekGesture_ClickWhilePlaying_RecordsSeekTime_DoesNotMovePlayhead)
{
    //! CASE Clicking during playback must not interrupt playback: no seek is
    //! dispatched, but the click position is remembered so that stopping
    //! returns there.
    useGridSnapOff({});
    ON_CALL(*m_playbackState, isPlaying())
    .WillByDefault(Return(true));

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);
    EXPECT_CALL(*m_playbackController, setLastPlaybackSeekTime(muse::secs_t(20.0)));

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    EXPECT_TRUE(m_controller->endSeekGesture(20.0));
}

TEST_F(PlayCursorControllerTests, SeekGesture_ClickWhilePlaying_RecordsSnappedSeekTime)
{
    //! CASE The remembered position is snapped exactly like the playhead would
    //! be by a click when not playing, so that stopping lands on the boundary.
    useGridSnapOff({ 10.0 });
    ON_CALL(*m_playbackState, isPlaying())
    .WillByDefault(Return(true));

    EXPECT_CALL(*m_playbackController, setLastPlaybackSeekTime(muse::secs_t(10.0)));

    m_controller->beginSeekGesture(10.5, 10.5, 50.0); // within the clip-snap tolerance
    EXPECT_TRUE(m_controller->endSeekGesture(10.5));
}

TEST_F(PlayCursorControllerTests, SeekGesture_ClickWhilePlaying_RecordsGridSnappedSeekTime)
{
    //! CASE Same, with grid snap on.
    useGridSnapOn(SnapType::Seconds);
    ON_CALL(*m_playbackState, isPlaying())
    .WillByDefault(Return(true));

    EXPECT_CALL(*m_playbackController, setLastPlaybackSeekTime(muse::secs_t(7.0)));

    m_controller->beginSeekGesture(7.4, 7.4, 50.0);
    EXPECT_TRUE(m_controller->endSeekGesture(7.4));
}

TEST_F(PlayCursorControllerTests, SeekGesture_DragWhilePlaying_DoesNotTouchPlayback)
{
    //! CASE Dragging during playback leaves playback completely alone —
    //! no seek, no seek-time bookkeeping.
    useGridSnapOff({});
    ON_CALL(*m_playbackState, isPlaying())
    .WillByDefault(Return(true));

    EXPECT_CALL(*m_commandDispatcher, dispatch(_, _))
    .Times(0);
    EXPECT_CALL(*m_playbackController, setLastPlaybackSeekTime(_))
    .Times(0);

    m_controller->beginSeekGesture(20.0, 20.0, 50.0);
    m_controller->updateSeekGesture(60.0, 50.0);
    EXPECT_FALSE(m_controller->endSeekGesture(20.0));
}
}
