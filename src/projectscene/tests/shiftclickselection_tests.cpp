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
#include "playback/tests/mocks/playbackcontrollermock.h"
#include "spectrogram/tests/mocks/globalspectrogramconfigurationmock.h"
#include "spectrogram/tests/mocks/frequencyselectioncontrollermock.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"
#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "trackedit/tests/mocks/tracknavigationcontrollermock.h"
#include "mocks/audiooutputmock.h"
#include "mocks/projectviewstatemock.h"

using namespace ::testing;

namespace au::projectscene {
//! The timeline context is left at its default zoom, so one second is one pixel.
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
        m_playbackController = std::make_shared<NiceMock<playback::PlaybackControllerMock> >();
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
        .WillByDefault(Return(Qt::ShiftModifier));

        ON_CALL(*m_trackeditProject, trackIdList())
        .WillByDefault(Return(trackedit::TrackIdList { 1 }));
        ON_CALL(*m_viewState, tracksInRange(_, _))
        .WillByDefault(Return(trackedit::TrackIdList { 1 }));

        //! Any track selection and focus change is allowed unless a test expects a specific one
        EXPECT_CALL(*m_selectionController, setSelectedTracks(_, _)).Times(AnyNumber());
        EXPECT_CALL(*m_trackNavigationController, setFocus(_, _)).Times(AnyNumber());
        EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(_, _)).Times(AnyNumber());
        EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(_, _)).Times(AnyNumber());

        m_context = new TimelineContext();
        SnapTestAccess::wireContext(m_context, m_globalContext, m_playback);

        m_controller = new SelectionViewController();
        SnapTestAccess::wireSelection(m_controller, m_globalContext, m_selectionController, m_trackNavigationController,
                                      m_spectrogramConfiguration, m_frequencySelectionController, m_application,
                                      m_playbackController);
        m_controller->setTimelineContext(m_context);
    }

    void TearDown() override
    {
        delete m_controller;
        delete m_context;
    }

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
    std::shared_ptr<NiceMock<playback::PlaybackControllerMock> > m_playbackController;
    std::shared_ptr<NiceMock<playback::AudioOutputMock> > m_audioOutput;
    std::shared_ptr<NiceMock<context::PlaybackStateMock> > m_playbackState;

    TimelineContext* m_context = nullptr;
    SelectionViewController* m_controller = nullptr;
};

TEST_F(ShiftClickSelectionTests, WithoutTimeSelection_ExtendsFromTheCursor_NotFromAStaleStart)
{
    //! [GIVEN] A selection dragged from 10s to 5s was deleted: no time selection is left, the
    //! cursor is at 5s, and the stored selection start is still the 10s where the drag began
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(true));
    ON_CALL(*m_selectionController, selectionStartTime())
    .WillByDefault(Return(trackedit::secs_t(10.0)));
    ON_CALL(*m_playbackController, lastPlaybackSeekTime())
    .WillByDefault(Return(muse::secs_t(5.0)));

    //! [EXPECT] The selection spans from the click to the cursor, and the cursor becomes the
    //! stored start, so that a further Shift+click extends from it too
    EXPECT_CALL(*m_selectionController, setSelectionStartTime(trackedit::secs_t(5.0))).Times(1);
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(trackedit::secs_t(2.0), false)).Times(AtLeast(1));
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(trackedit::secs_t(5.0), false)).Times(AtLeast(1));
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(trackedit::secs_t(10.0), _)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(trackedit::secs_t(10.0), _)).Times(0);

    //! [WHEN] Shift+click at 2s
    m_controller->onPressed(2.0, 10.0);
    m_controller->onReleased(2.0, 10.0);
}

TEST_F(ShiftClickSelectionTests, WithTimeSelection_ExtendsFromTheStoredStart)
{
    //! [GIVEN] A time selection started at 5s, with the cursor elsewhere
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, selectionStartTime())
    .WillByDefault(Return(trackedit::secs_t(5.0)));
    ON_CALL(*m_playbackController, lastPlaybackSeekTime())
    .WillByDefault(Return(muse::secs_t(1.0)));

    //! [EXPECT] The selection spans from the stored start to the click; the stored start stays
    EXPECT_CALL(*m_selectionController, setSelectionStartTime(_)).Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(trackedit::secs_t(5.0), false)).Times(AtLeast(1));
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(trackedit::secs_t(8.0), false)).Times(AtLeast(1));
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(trackedit::secs_t(1.0), _)).Times(0);

    //! [WHEN] Shift+click at 8s
    m_controller->onPressed(8.0, 10.0);
    m_controller->onReleased(8.0, 10.0);
}
}
