/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "projectscene/view/tracksitemsview/selectionviewcontroller.h"
#include "projectscene/view/timeline/timelinecontext.h"

#include "snaptestaccess.h"

#include "global/tests/mocks/applicationmock.h"
#include "context/tests/mocks/globalcontextmock.h"
#include "context/tests/mocks/playbackstatemock.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "playback/tests/mocks/playbackmock.h"
#include "spectrogram/tests/mocks/globalspectrogramconfigurationmock.h"
#include "spectrogram/tests/mocks/frequencyselectioncontrollermock.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"
#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "trackedit/tests/mocks/tracknavigationcontrollermock.h"
#include "mocks/audiooutputmock.h"
#include "mocks/projectviewstatemock.h"

using namespace ::testing;

namespace au::projectscene {
//! The timeline context is left at its default zoom, so one second is one pixel
class ShiftClickSelectionTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_project = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        m_trackeditProject = std::make_shared<NiceMock<trackedit::TrackeditProjectMock> >();
        m_selectionController = std::make_shared<NiceMock<trackedit::SelectionControllerMock> >();
        m_trackNavigationController = std::make_shared<NiceMock<trackedit::TrackNavigationControllerMock> >();
        m_spectrogramConfiguration = std::make_shared<NiceMock<spectrogram::GlobalSpectrogramConfigurationMock> >();
        m_frequencySelectionController = std::make_shared<NiceMock<spectrogram::FrequencySelectionControllerMock> >();
        m_application = std::make_shared<NiceMock<muse::ApplicationMock> >();
        m_viewState = std::make_shared<NiceMock<ProjectViewStateMock> >();
        m_playback = std::make_shared<NiceMock<playback::PlaybackMock> >();
        m_audioOutput = std::make_shared<NiceMock<playback::AudioOutputMock> >();
        m_playbackState = std::make_shared<NiceMock<context::PlaybackStateMock> >();

        ON_CALL(*m_globalContext, currentProject())
        .WillByDefault(Return(m_project));
        ON_CALL(*m_globalContext, currentTrackeditProject())
        .WillByDefault(Return(m_trackeditProject));
        ON_CALL(*m_globalContext, playbackState())
        .WillByDefault(Return(m_playbackState));
        ON_CALL(*m_project, viewState())
        .WillByDefault(Return(m_viewState));
        ON_CALL(*m_project, trackeditProject())
        .WillByDefault(Return(m_trackeditProject));
        ON_CALL(*m_playback, audioOutput())
        .WillByDefault(Return(m_audioOutput));
        ON_CALL(*m_application, keyboardModifiers())
        .WillByDefault(Return(Qt::NoModifier));

        //! Any selection change is allowed unless a test expects a specific one
        EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(_, _)).Times(AnyNumber());
        EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(_, _)).Times(AnyNumber());

        m_context = new TimelineContext();
        SnapTestAccess::wireContext(m_context, m_globalContext, m_playback);

        m_controller = new SelectionViewController();
        SnapTestAccess::wireSelection(m_controller, m_globalContext, m_selectionController, m_trackNavigationController,
                                      m_spectrogramConfiguration, m_frequencySelectionController, m_application);
        m_controller->setTimelineContext(m_context);
    }

    void TearDown() override
    {
        delete m_controller;
        delete m_context;
    }

    void reportSelection(double start, double end)
    {
        ON_CALL(*m_selectionController, dataSelectedStartTime())
        .WillByDefault(Return(trackedit::secs_t(start)));
        ON_CALL(*m_selectionController, dataSelectedEndTime())
        .WillByDefault(Return(trackedit::secs_t(end)));
    }

    void click(double time, Qt::KeyboardModifiers modifiers = Qt::NoModifier)
    {
        ON_CALL(*m_application, keyboardModifiers())
        .WillByDefault(Return(modifiers));
        m_controller->onPressed(time, TRACK_Y);
        m_controller->onReleased(time, TRACK_Y);
    }

    void drag(double from, double to)
    {
        m_controller->onPressed(from, TRACK_Y);
        m_controller->onPositionChanged(to, TRACK_Y);
        m_controller->onReleased(to, TRACK_Y);
    }

    void useSecondsSnap()
    {
        muse::ValCh<Snap> snap;
        snap.val = { SnapType::Seconds, true, false };
        ON_CALL(*m_viewState, isSnapEnabled())
        .WillByDefault(Return(true));
        ON_CALL(*m_viewState, snap())
        .WillByDefault(Return(snap));
    }

    void expectSelection(double start, double end)
    {
        EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(trackedit::secs_t(start), true)).Times(1);
        EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(trackedit::secs_t(end), true)).Times(1);
    }

    static constexpr double TRACK_Y = 25.0;

    std::shared_ptr<NiceMock<context::GlobalContextMock> > m_globalContext;
    std::shared_ptr<NiceMock<project::AudacityProjectMock> > m_project;
    std::shared_ptr<NiceMock<trackedit::TrackeditProjectMock> > m_trackeditProject;
    std::shared_ptr<NiceMock<trackedit::SelectionControllerMock> > m_selectionController;
    std::shared_ptr<NiceMock<trackedit::TrackNavigationControllerMock> > m_trackNavigationController;
    std::shared_ptr<NiceMock<spectrogram::GlobalSpectrogramConfigurationMock> > m_spectrogramConfiguration;
    std::shared_ptr<NiceMock<spectrogram::FrequencySelectionControllerMock> > m_frequencySelectionController;
    std::shared_ptr<NiceMock<muse::ApplicationMock> > m_application;
    std::shared_ptr<NiceMock<ProjectViewStateMock> > m_viewState;
    std::shared_ptr<NiceMock<playback::PlaybackMock> > m_playback;
    std::shared_ptr<NiceMock<playback::AudioOutputMock> > m_audioOutput;
    std::shared_ptr<NiceMock<context::PlaybackStateMock> > m_playbackState;

    TimelineContext* m_context = nullptr;
    SelectionViewController* m_controller = nullptr;
};

TEST_F(ShiftClickSelectionTests, ShiftClickBeforeTheSelectionExtendsItToTheLeft)
{
    //! [GIVEN] The selection is 10s..20s
    reportSelection(10.0, 20.0);

    //! [EXPECT] The selection keeps its end and starts at the click
    expectSelection(5.0, 20.0);

    //! [WHEN] Shift-click before the selection
    click(5.0, Qt::ShiftModifier);
}

TEST_F(ShiftClickSelectionTests, ShiftClickAfterTheSelectionExtendsItToTheRight)
{
    //! [GIVEN] The selection is 10s..20s
    reportSelection(10.0, 20.0);

    //! [EXPECT] The selection keeps its start and ends at the click
    expectSelection(10.0, 30.0);

    //! [WHEN] Shift-click after the selection
    click(30.0, Qt::ShiftModifier);
}

TEST_F(ShiftClickSelectionTests, ShiftClickInsideTheSelectionNearItsStartMovesTheStart)
{
    //! [GIVEN] The selection is 10s..20s
    reportSelection(10.0, 20.0);

    //! [EXPECT] Only the start moves to the click
    expectSelection(12.0, 20.0);

    //! [WHEN] Shift-click inside the selection, nearer to its start
    click(12.0, Qt::ShiftModifier);
}

TEST_F(ShiftClickSelectionTests, ShiftClickInsideTheSelectionNearItsEndMovesTheEnd)
{
    //! [GIVEN] The selection is 10s..20s
    reportSelection(10.0, 20.0);

    //! [EXPECT] Only the end moves to the click
    expectSelection(10.0, 18.0);

    //! [WHEN] Shift-click inside the selection, nearer to its end
    click(18.0, Qt::ShiftModifier);
}

TEST_F(ShiftClickSelectionTests, ShiftClickExtendsFromTheSelectionNotFromTheLastPress)
{
    //! [GIVEN] The last press was at 1s, then Play/Stop and Set Cursor moved the selection to 2s
    click(1.0);
    reportSelection(2.0, 2.0);

    //! [EXPECT] The selection goes from 2s to the click
    expectSelection(2.0, 5.0);

    //! [WHEN] Shift-click at 5s
    click(5.0, Qt::ShiftModifier);
}

TEST_F(ShiftClickSelectionTests, ShiftClickAfterASelectionDraggedToTheLeftExtendsItToTheRight)
{
    //! [GIVEN] The selection 10s..20s was dragged from right to left
    drag(20.0, 10.0);
    reportSelection(10.0, 20.0);

    //! [EXPECT] The selection keeps its start and ends at the click
    expectSelection(10.0, 30.0);

    //! [WHEN] Shift-click after the selection
    click(30.0, Qt::ShiftModifier);
}

TEST_F(ShiftClickSelectionTests, ShiftClickWithSnappingKeepsAnOffGridBoundary)
{
    //! [GIVEN] Snapping to seconds is on and Play/Stop and Set Cursor left the cursor off the grid, at 2.25s
    useSecondsSnap();
    reportSelection(2.25, 2.25);

    //! [EXPECT] The cursor stays at 2.25s and only the click is snapped
    expectSelection(2.25, 5.0);

    //! [WHEN] Shift-click near 5s
    click(4.9, Qt::ShiftModifier);
}

TEST_F(ShiftClickSelectionTests, DragWithSnappingSnapsBothEnds)
{
    //! [GIVEN] Snapping to seconds is on
    useSecondsSnap();

    //! [EXPECT] The press point and the release point are both snapped
    expectSelection(2.0, 9.0);

    //! [WHEN] Drag from 2.3s to 8.6s
    drag(2.3, 8.6);
}

TEST_F(ShiftClickSelectionTests, CtrlClickAfterTheSelectionExtendsItToTheRight)
{
    //! [GIVEN] The selection is 10s..20s
    reportSelection(10.0, 20.0);

    //! [EXPECT] The selection keeps its start and ends at the click
    expectSelection(10.0, 30.0);

    //! [WHEN] Ctrl-click after the selection
    click(30.0, Qt::ControlModifier);
}
}
