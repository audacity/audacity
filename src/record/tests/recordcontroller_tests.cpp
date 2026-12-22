/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "../internal/recordcontroller.h"

#include "context/tests/mocks/globalcontextmock.h"
#include "context/tests/mocks/playbackstatemock.h"
#include "playback/tests/mocks/playbackcontrollermock.h"
#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "interactive/tests/mocks/interactivemock.h"
#include "trackedit/tests/mocks/tracksinteractionmock.h"
#include "trackedit/tests/mocks/trackeditinteractionmock.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"
#include "trackedit/tests/mocks/tracknavigationcontrollermock.h"
#include "audio/tests/mocks/audiodrivercontrollermock.h"

#include "mocks/recordmock.h"
#include "mocks/recordconfigurationmock.h"

using ::testing::_;
using ::testing::InSequence;
using ::testing::NiceMock;
using ::testing::Return;

namespace au::record {
class RecordControllerTests : public ::testing::Test
{
public:
    void SetUp() override
    {
        m_controller = std::make_shared<RecordController>(muse::modularity::globalCtx());

        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_playbackState = std::make_shared<NiceMock<context::PlaybackStateMock> >();
        m_playbackController = std::make_shared<NiceMock<playback::PlaybackControllerMock> >();
        m_selectionController = std::make_shared<NiceMock<trackedit::SelectionControllerMock> >();
        m_interactive = std::make_shared<NiceMock<muse::InteractiveMock> >();
        m_record = std::make_shared<NiceMock<RecordMock> >();
        m_configuration = std::make_shared<NiceMock<RecordConfigurationMock> >();
        m_tracksInteraction = std::make_shared<NiceMock<trackedit::TracksInteractionMock> >();
        m_trackNavigationController = std::make_shared<NiceMock<trackedit::TrackNavigationControllerMock> >();
        m_trackeditInteraction = std::make_shared<NiceMock<trackedit::TrackeditInteractionMock> >();
        m_trackeditProject = std::make_shared<NiceMock<trackedit::TrackeditProjectMock> >();
        m_audioDriverController = std::make_shared<NiceMock<audio::AudioDriverControllerMock> >();

        m_controller->globalContext.set(m_globalContext);
        m_controller->playbackController.set(m_playbackController);
        m_controller->selectionController.set(m_selectionController);
        m_controller->interactive.set(m_interactive);
        m_controller->record.set(m_record);
        m_controller->configuration.set(m_configuration);
        m_controller->tracksInteraction.set(m_tracksInteraction);
        m_controller->trackNavigationController.set(m_trackNavigationController);
        m_controller->trackeditInteraction.set(m_trackeditInteraction);
        m_controller->audioDriverController.set(m_audioDriverController);

        audio::AudioConfiguration audioConfiguration;
        audioConfiguration.inputChannels = 2;
        ON_CALL(*m_audioDriverController, configuration())
        .WillByDefault(Return(audioConfiguration));

        ON_CALL(*m_globalContext, playbackState())
        .WillByDefault(Return(m_playbackState));
        ON_CALL(*m_globalContext, currentTrackeditProject())
        .WillByDefault(Return(m_trackeditProject));
        ON_CALL(*m_interactive, error(_, _, _, _, _, _))
        .WillByDefault([](auto&&...) {
            return muse::async::make_promise<muse::IInteractive::Result>(
                [](const auto& resolve) { return resolve(muse::IInteractive::Result {}); },
                muse::async::PromiseType::AsyncByBody);
        });

        ON_CALL(*m_record, start())
        .WillByDefault(Return(muse::make_ok()));
        ON_CALL(*m_record, leadInRecording())
        .WillByDefault(Return(muse::make_ok()));
    }

    // The controller's action handlers are private; tests reach them through
    // the fixture's friendship
    void leadInRecording()
    {
        m_controller->leadInRecording();
    }

    void toggleRecord()
    {
        m_controller->toggleRecord();
    }

    void toggleRecordSecondChoice()
    {
        m_controller->toggleRecordSecondChoice();
    }

    void pause()
    {
        m_controller->pause();
    }

    bool recordStatusIsRunning() const
    {
        return m_controller->m_currentRecordStatus == RecordController::RecordStatus::Running;
    }

    std::shared_ptr<RecordController> m_controller;

    std::shared_ptr<context::GlobalContextMock> m_globalContext;
    std::shared_ptr<context::PlaybackStateMock> m_playbackState;
    std::shared_ptr<playback::PlaybackControllerMock> m_playbackController;
    std::shared_ptr<trackedit::SelectionControllerMock> m_selectionController;
    std::shared_ptr<muse::InteractiveMock> m_interactive;
    std::shared_ptr<RecordMock> m_record;
    std::shared_ptr<RecordConfigurationMock> m_configuration;
    std::shared_ptr<trackedit::TracksInteractionMock> m_tracksInteraction;
    std::shared_ptr<trackedit::TrackNavigationControllerMock> m_trackNavigationController;
    std::shared_ptr<trackedit::TrackeditInteractionMock> m_trackeditInteraction;
    std::shared_ptr<trackedit::TrackeditProjectMock> m_trackeditProject;
    std::shared_ptr<audio::AudioDriverControllerMock> m_audioDriverController;
};

TEST_F(RecordControllerTests, LeadInRecordingStartsFromPlayheadNotSelectionStart)
{
    //! [GIVEN] The playhead is at 8s while the last selection (e.g. from a previous
    //! recording) started at 5s
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(8.0)));
    ON_CALL(*m_selectionController, selectionStartTime())
    .WillByDefault(Return(trackedit::secs_t(5.0)));

    //! [WHEN] Lead-in recording is initiated
    leadInRecording();

    //! [THEN] The recording start position is the current playhead position
    EXPECT_DOUBLE_EQ(m_controller->leadInRecordingStartTime().to_double(), 8.0);
}

TEST_F(RecordControllerTests, LeadInRecordingIndicatorShowsTheTracksRecordedInto)
{
    //! [GIVEN] A label track is selected, so the recording goes into another track
    const trackedit::TrackId labelTrackId = 1;
    const trackedit::TrackId recordedTrackId = 2;
    ON_CALL(*m_selectionController, selectedTracks())
    .WillByDefault(Return(trackedit::TrackIdList { labelTrackId }));
    ON_CALL(*m_record, recordingTrackIds())
    .WillByDefault(Return(std::vector<trackedit::TrackId> { recordedTrackId }));

    //! [WHEN] Lead-in recording is initiated
    leadInRecording();

    //! [THEN] The indicator is shown on the track being recorded into
    EXPECT_EQ(m_controller->leadInRecordingTrackIds(), std::vector<trackedit::TrackId> { recordedTrackId });
}

TEST_F(RecordControllerTests, LeadInRecordingFromPausedPlaybackStopsPlaybackFirst)
{
    //! [GIVEN] Playback is paused
    ON_CALL(*m_playbackController, isPaused())
    .WillByDefault(Return(true));

    //! [THEN] Playback is stopped before the lead-in recording starts, so that
    //! recording begins immediately (a paused engine would otherwise stay paused)
    InSequence seq;
    EXPECT_CALL(*m_playbackController, stop());
    EXPECT_CALL(*m_record, leadInRecording())
    .WillOnce(Return(muse::make_ok()));

    //! [WHEN] Lead-in recording is initiated
    leadInRecording();
}

TEST_F(RecordControllerTests, RecordFromPausedPlaybackStopsPlaybackFirst)
{
    //! [GIVEN] Playback is paused
    ON_CALL(*m_playbackController, isPaused())
    .WillByDefault(Return(true));

    //! [THEN] Playback is stopped before recording starts, so that recording
    //! begins immediately from the current playhead position
    InSequence seq;
    EXPECT_CALL(*m_playbackController, stop());
    EXPECT_CALL(*m_record, start())
    .WillOnce(Return(muse::make_ok()));

    //! [WHEN] Recording is initiated
    toggleRecord();
}

TEST_F(RecordControllerTests, RecordFromStoppedPlaybackDoesNotStopPlayback)
{
    //! [GIVEN] Playback is already stopped
    ON_CALL(*m_playbackController, isPaused())
    .WillByDefault(Return(false));

    //! [THEN] Playback is not stopped before recording starts
    EXPECT_CALL(*m_playbackController, stop())
    .Times(0);
    EXPECT_CALL(*m_record, start())
    .WillOnce(Return(muse::make_ok()));

    //! [WHEN] Recording is initiated
    toggleRecord();
}

TEST_F(RecordControllerTests, ToggleRecordWhilePausedResumesRecording)
{
    //! [GIVEN] A recording is running and has been paused
    ON_CALL(*m_record, pause())
    .WillByDefault(Return(muse::make_ok()));
    toggleRecord();
    pause();

    //! [THEN] The recording is resumed, not stopped
    EXPECT_CALL(*m_record, resume())
    .WillOnce(Return(muse::make_ok()));
    EXPECT_CALL(*m_record, stop())
    .Times(0);

    //! [WHEN] Record is triggered again
    toggleRecord();

    //! [THEN] The recording is running again
    EXPECT_TRUE(recordStatusIsRunning());
}

TEST_F(RecordControllerTests, PauseWhilePausedResumesRecording)
{
    //! [GIVEN] A recording is running and has been paused
    ON_CALL(*m_record, pause())
    .WillByDefault(Return(muse::make_ok()));
    toggleRecord();
    pause();

    //! [THEN] The recording is resumed rather than paused again
    EXPECT_CALL(*m_record, resume())
    .WillOnce(Return(muse::make_ok()));
    EXPECT_CALL(*m_record, pause())
    .Times(0);

    //! [WHEN] Pause is triggered again
    pause();

    //! [THEN] The recording is running again
    EXPECT_TRUE(recordStatusIsRunning());
}

TEST_F(RecordControllerTests, RecordAppendsToTheCurrentTrackByDefault)
{
    //! [GIVEN] "Record on a new track" is off
    ON_CALL(*m_configuration, recordOnNewTrack())
    .WillByDefault(Return(false));

    //! [THEN] No track is added before recording starts
    EXPECT_CALL(*m_tracksInteraction, addWaveTrack(_))
    .Times(0);
    EXPECT_CALL(*m_record, start())
    .WillOnce(Return(muse::make_ok()));

    //! [WHEN] Record is triggered
    toggleRecord();
}

TEST_F(RecordControllerTests, RecordOnANewTrackPreferenceAddsATrack)
{
    //! [GIVEN] "Record on a new track" is on and the input has two channels
    ON_CALL(*m_configuration, recordOnNewTrack())
    .WillByDefault(Return(true));

    //! [THEN] A stereo track is added and recording starts
    InSequence seq;
    EXPECT_CALL(*m_tracksInteraction, addWaveTrack(2))
    .WillOnce(Return(trackedit::TrackId(1)));
    EXPECT_CALL(*m_record, start())
    .WillOnce(Return(muse::make_ok()));

    //! [WHEN] Record is triggered
    toggleRecord();
}

TEST_F(RecordControllerTests, SecondChoiceDoesTheOppositeOfRecord)
{
    //! [GIVEN] "Record on a new track" is on
    ON_CALL(*m_configuration, recordOnNewTrack())
    .WillByDefault(Return(true));

    //! [THEN] Recording appends to the current track instead
    EXPECT_CALL(*m_tracksInteraction, addWaveTrack(_))
    .Times(0);
    EXPECT_CALL(*m_record, start())
    .WillOnce(Return(muse::make_ok()));

    //! [WHEN] The second choice (Shift+R or Shift+click) is triggered
    toggleRecordSecondChoice();
}

TEST_F(RecordControllerTests, RecordOnANewTrackThatFailsToStartRemovesTheTrack)
{
    //! [GIVEN] "Record on a new track" is on
    ON_CALL(*m_configuration, recordOnNewTrack())
    .WillByDefault(Return(true));
    const trackedit::TrackId newTrack = 1;
    ON_CALL(*m_tracksInteraction, addWaveTrack(_))
    .WillByDefault(Return(newTrack));
    ON_CALL(*m_trackeditProject, track(newTrack))
    .WillByDefault(Return(trackedit::Track {}));

    //! [THEN] The track is removed
    EXPECT_CALL(*m_trackeditInteraction, deleteTracks(trackedit::TrackIdList { newTrack }))
    .Times(1);

    //! [WHEN] Recording fails to start
    ON_CALL(*m_record, start())
    .WillByDefault(Return(muse::make_ret(muse::Ret::Code::UnknownError)));
    toggleRecord();
}

TEST_F(RecordControllerTests, RecordOnANewTrackThatFailsToStartLeavesAloneATrackTheRecordingRemoved)
{
    //! [GIVEN] "Record on a new track" is on
    ON_CALL(*m_configuration, recordOnNewTrack())
    .WillByDefault(Return(true));
    const trackedit::TrackId newTrack = 1;
    ON_CALL(*m_tracksInteraction, addWaveTrack(_))
    .WillByDefault(Return(newTrack));

    //! [THEN] The track isn't removed again
    EXPECT_CALL(*m_trackeditInteraction, deleteTracks(_))
    .Times(0);

    //! [WHEN] Recording fails to start, and the recording removed the track
    ON_CALL(*m_trackeditProject, track(newTrack))
    .WillByDefault(Return(std::nullopt));
    ON_CALL(*m_record, start())
    .WillByDefault(Return(muse::make_ret(muse::Ret::Code::UnknownError)));
    toggleRecord();
}
}
