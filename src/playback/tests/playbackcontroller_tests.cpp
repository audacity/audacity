/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "framework/rcommand/tests/mocks/commanddispatchermock.h"
#include "framework/interactive/tests/mocks/interactivemock.h"
#include "audio/tests/mocks/audiodrivercontrollermock.h"
#include "au3audio/tests/mocks/audioenginemock.h"
#include "context/tests/mocks/globalcontextmock.h"
#include "mocks/playbackconfigurationmock.h"
#include "mocks/playbackmock.h"
#include "mocks/playermock.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "record/recordcommands.h"
#include "record/tests/mocks/recordcontrollermock.h"
#include "record/tests/mocks/recordmock.h"
#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"

#include "../internal/playbackcontroller.h"
#include "../playbackcommands.h"

using ::testing::_;
using ::testing::NiceMock;
using ::testing::Return;
using ::testing::ReturnRef;

using namespace muse;
using namespace au;
using namespace au::playback;
using namespace au::context;

namespace au::playback {
//! The end of the last clip of the test project
static const secs_t PROJECT_END = secs_t(100.0);

class PlaybackControllerTests : public ::testing::Test
{
public:
    void SetUp() override
    {
        m_controller = new PlaybackController(muse::modularity::globalCtx());

        m_globalContext = std::make_shared<context::GlobalContextMock>();
        m_controller->globalContext.set(m_globalContext);

        m_commandDispatcher = std::make_shared<NiceMock<muse::rcommand::CommandDispatcherMock> >();
        m_controller->commandDispatcher.set(m_commandDispatcher);
        ON_CALL(*m_commandDispatcher, dispatch(_, _))
        .WillByDefault([](const muse::rcommand::Request& request, bool) {
            return muse::async::make_promise<muse::rcommand::Response>([request](auto resolve) {
                return resolve(muse::rcommand::make_response(request, muse::make_ok()));
            });
        });

        //! NOTE Capture registered command callbacks so we can invoke them in tests
        ON_CALL(*m_commandDispatcher,
                onRequest(::testing::Matcher<muse::rcommand::Commandable*>(_),
                          ::testing::Matcher<const muse::rcommand::Command&>(_),
                          ::testing::Matcher<const muse::rcommand::ICommandDispatcher::CallBack&>(_)))
        .WillByDefault([this](muse::rcommand::Commandable*, const muse::rcommand::Command& command,
                              const muse::rcommand::ICommandDispatcher::CallBack& cb) {
            m_commandCallbacks[command] = cb;
        });

        m_interactive = std::make_shared<NiceMock<InteractiveMock> >();
        m_controller->interactive.set(m_interactive);

        m_recordController = std::make_shared<record::RecordControllerMock>();
        m_controller->recordController.set(m_recordController);

        m_record = std::make_shared<NiceMock<record::RecordMock> >();
        m_controller->record.set(m_record);

        m_audioDriverController = std::make_shared<NiceMock<audio::AudioDriverControllerMock> >();
        m_controller->audioDriverController.set(m_audioDriverController);

        m_audioEngine = std::make_shared<NiceMock<audio::AudioEngineMock> >();
        m_controller->audioEngine.set(m_audioEngine);

        m_playbackConfiguration = std::make_shared<NiceMock<PlaybackConfigurationMock> >();
        m_controller->playbackConfiguration.set(m_playbackConfiguration);
        ON_CALL(*m_playbackConfiguration, playbackSpeed()).WillByDefault(Return(NORMAL_PLAYBACK_SPEED));
        ON_CALL(*m_playbackConfiguration, lastAlteredPlaybackSpeed()).WillByDefault(Return(NORMAL_PLAYBACK_SPEED));

        m_selectionController = std::make_shared<trackedit::SelectionControllerMock>();
        m_controller->selectionController.set(m_selectionController);

        m_trackeditProject = std::make_shared<trackedit::TrackeditProjectMock>();

        m_currentProject = std::make_shared<project::AudacityProjectMock>();

        m_playback = std::make_shared<PlaybackMock>();
        m_controller->playback.set(m_playback);

        m_player = std::make_shared<PlayerMock>();

        //! NOTE: use a persistent channel so tests can inject playback position events
        ON_CALL(*m_player, playbackPositionChanged())
        .WillByDefault(Return(m_playbackPositionChanged));

        //! NOTE: report the running playback's policy as Au3Player does: play() starts it with the
        //! default policy, playRange() as a one-shot range. A stream that a test merely reports
        //! running, without starting it, is a default-policy one
        ON_CALL(*m_player, isPlayingWithDefaultPolicy())
        .WillByDefault(Return(true));
        ON_CALL(*m_player, play(_))
        .WillByDefault([this](std::optional<secs_t>) {
            ON_CALL(*m_player, isPlayingWithDefaultPolicy())
            .WillByDefault(Return(true));
        });
        ON_CALL(*m_player, playRange(_))
        .WillByDefault([this](const PlaybackRegion&) {
            ON_CALL(*m_player, isPlayingWithDefaultPolicy())
            .WillByDefault(Return(false));
        });

        EXPECT_CALL(*m_playback, player(_))
        .WillOnce(Return(m_player));

        EXPECT_CALL(*m_globalContext, setPlayer(_))
        .Times(1);

        ON_CALL(*m_globalContext, currentProject())
        .WillByDefault(Return(m_currentProject));

        ON_CALL(*m_currentProject, trackeditProject())
        .WillByDefault(Return(m_trackeditProject));

        ON_CALL(*m_trackeditProject, totalTime())
        .WillByDefault(Return(PROJECT_END));
        ON_CALL(*m_player, playableEndTime())
        .WillByDefault(Return(PROJECT_END));

        EXPECT_CALL(*m_recordController, isRecording())
        .WillRepeatedly(Return(false));

        //! NOTE: use persistent channels so tests can inject selection changes
        ON_CALL(*m_selectionController, dataSelectedStartTimeChanged())
        .WillByDefault(Return(m_selectionStartTimeChanged));

        ON_CALL(*m_selectionController, dataSelectedEndTimeChanged())
        .WillByDefault(Return(m_selectionEndTimeChanged));

        m_controller->init();
    }

    void TearDown() override
    {
        delete m_controller;
    }

    //! NOTE: toolbar Play/Pause button — play/pause
    void togglePlayPause()
    {
        m_controller->togglePlayPauseAction();
    }

    //! NOTE: Spacebar — play/stop
    void togglePlayStop()
    {
        m_controller->togglePlayStopAction();
    }

    //! NOTE: X — play/stop, keeping the stop position for the next play
    void togglePlayStopAndSetCursor()
    {
        m_controller->togglePlayStopAndSetCursorAction();
    }

    void invokeCommand(const muse::rcommand::Command& command)
    {
        auto it = m_commandCallbacks.find(command);
        ASSERT_NE(it, m_commandCallbacks.end()) << "Command not registered: " << command.toString();
        it->second(muse::rcommand::make_request(command, {}));
    }

    void playSelection()
    {
        m_controller->playSelectionAction();
    }

    void playFromStart()
    {
        m_controller->playFromStartAction();
    }

    void stop()
    {
        m_controller->stopAction();
    }

    void stepPlaybackSpeed(bool faster)
    {
        m_controller->stepPlaybackSpeed(faster);
    }

    void toggleNormalPlaybackSpeed()
    {
        m_controller->toggleNormalPlaybackSpeed();
    }

    void setRecording(bool isRecording, bool isLeadIn = false)
    {
        EXPECT_CALL(*m_recordController, isRecording())
        .WillRepeatedly(Return(isRecording));

        EXPECT_CALL(*m_recordController, isLeadInRecording())
        .WillRepeatedly(Return(isLeadIn));
    }

    void changePlaybackRegion(const secs_t start, const secs_t end)
    {
        m_controller->onChangePlaybackRegionAction({
                { PLAYBACK_CHANGE_PLAY_REGION_START_PARAM, muse::Val(start) },
                { PLAYBACK_CHANGE_PLAY_REGION_END_PARAM, muse::Val(end) },
            });
    }

    void seek(const secs_t seekTime, const bool triggerPlay = false)
    {
        m_controller->onSeekAction({
                { PLAYBACK_SEEK_TIME_PARAM, muse::Val(seekTime) },
                { PLAYBACK_SEEK_TRIGGER_PLAY_PARAM, muse::Val(triggerPlay) },
            });
    }

    void setTimeSelection(const secs_t start, const secs_t end)
    {
        ON_CALL(*m_selectionController, timeSelectionIsEmpty())
        .WillByDefault(Return(false));
        ON_CALL(*m_selectionController, dataSelectedStartTime())
        .WillByDefault(Return(start));
        ON_CALL(*m_selectionController, dataSelectedEndTime())
        .WillByDefault(Return(end));
    }

    //! NOTE: an active loop region is also the player's play region
    void setActiveLoopRegion(const secs_t start, const secs_t end)
    {
        setInactiveLoopRegion(start, end);
        ON_CALL(*m_player, playbackRegion())
        .WillByDefault(Return(PlaybackRegion { start, end }));
        ON_CALL(*m_player, isLoopRegionActive())
        .WillByDefault(Return(true));
    }

    //! NOTE: a loop region past the project end extends the playable range, active or not
    void setInactiveLoopRegion(const secs_t start, const secs_t end)
    {
        ON_CALL(*m_player, loopRegion())
        .WillByDefault(Return(PlaybackRegion { start, end }));
        ON_CALL(*m_player, isLoopRegionActive())
        .WillByDefault(Return(false));
        ON_CALL(*m_player, playableEndTime())
        .WillByDefault(Return(std::max(PROJECT_END, end)));
    }

    //! Let the player report itself stopped once stopped, as Au3Player does
    void letStopsReportTheStatus()
    {
        ON_CALL(*m_player, stop())
        .WillByDefault([this] {
            ON_CALL(*m_player, playbackStatus())
            .WillByDefault(Return(PlaybackStatus::Stopped));
        });
    }

    //! Let the loop region report its activation and, once looping is turned off, the play region
    //! keep the loop bounds, as Au3Player's does; a play region that is set is reported back too
    void letTheLoopRegionReportItsState()
    {
        ON_CALL(*m_player, setLoopRegionActive(_))
        .WillByDefault([this](const bool active) {
            ON_CALL(*m_player, isLoopRegionActive())
            .WillByDefault(Return(active));
            if (!active) {
                ON_CALL(*m_player, playbackRegion())
                .WillByDefault(Return(m_player->loopRegion()));
            }
        });
        ON_CALL(*m_player, setPlaybackRegion(_))
        .WillByDefault([this](const PlaybackRegion& region) {
            ON_CALL(*m_player, playbackRegion())
            .WillByDefault(Return(region));
        });
    }

    void toggleLoop()
    {
        m_controller->toggleLoopPlayback();
    }

    //! Start playing the selection {start, end} from the stopped state, then let the player
    //! report it running. Without a loop region the player's play region is the selection; with
    //! one active (set up before) it stays the loop region and the selection plays as a range
    void startPlayingSelection(const secs_t start, const secs_t end)
    {
        ON_CALL(*m_player, playbackStatus())
        .WillByDefault(Return(PlaybackStatus::Stopped));
        setTimeSelection(start, end);
        playSelection();
        ON_CALL(*m_player, playbackStatus())
        .WillByDefault(Return(PlaybackStatus::Running));
        if (!m_player->isLoopRegionActive()) {
            ON_CALL(*m_player, playbackRegion())
            .WillByDefault(Return(PlaybackRegion { start, end }));
        }
    }

    //! Let the player report the new position while it seeks, as Au3Player does: the
    //! controller's position handling then runs re-entrantly, inside its own seek
    void letSeeksReportThePosition()
    {
        ON_CALL(*m_player, seek(_, _))
        .WillByDefault([this](const secs_t time, bool) {
            ON_CALL(*m_player, playbackPosition())
            .WillByDefault(Return(time));
            m_playbackPositionChanged.send(time);
        });
    }

    void dragSelectionStart(const secs_t start)
    {
        ON_CALL(*m_selectionController, dataSelectedStartTime())
        .WillByDefault(Return(start));
        m_selectionStartTimeChanged.send(start);
    }

    void dragSelectionEnd(const secs_t end)
    {
        ON_CALL(*m_selectionController, dataSelectedEndTime())
        .WillByDefault(Return(end));
        m_selectionEndTimeChanged.send(end);
    }

    void rewindToStart()
    {
        m_controller->rewindToStartAction();
    }

    void rewindToEnd()
    {
        m_controller->rewindToEndAction();
    }

    void pause()
    {
        m_controller->pauseAction();
    }

    audio::AudioStreamRestorer suspend(audio::AudioStreamKind kind)
    {
        return m_controller->suspendForAudioConfiguration(kind);
    }

    void changeAudioApi(int index)
    {
        m_controller->setAudioApi({ { PLAYBACK_CHANGE_AUDIO_API_INDEX_PARAM, muse::Val(index) } });
    }

    void changeInputDevice(int index)
    {
        m_controller->setAudioInputDevice({ { PLAYBACK_CHANGE_RECORDING_DEVICE_INDEX_PARAM, muse::Val(index) } });
    }

    void playFromCurrentState()
    {
        m_controller->doPlay();
    }

    void rescanAudioDevices()
    {
        m_controller->rescanAudioDevices();
    }

    PlaybackController* m_controller = nullptr;

    std::shared_ptr<context::GlobalContextMock> m_globalContext;
    std::shared_ptr<muse::rcommand::CommandDispatcherMock> m_commandDispatcher;
    std::map<muse::rcommand::Command, muse::rcommand::ICommandDispatcher::CallBack> m_commandCallbacks;
    std::shared_ptr<InteractiveMock> m_interactive;
    std::shared_ptr<record::RecordControllerMock> m_recordController;
    std::shared_ptr<record::RecordMock> m_record;
    std::shared_ptr<audio::AudioDriverControllerMock> m_audioDriverController;
    std::shared_ptr<audio::AudioEngineMock> m_audioEngine;
    std::shared_ptr<PlaybackConfigurationMock> m_playbackConfiguration;
    std::shared_ptr<trackedit::SelectionControllerMock> m_selectionController;
    std::shared_ptr<trackedit::TrackeditProjectMock> m_trackeditProject;
    std::shared_ptr<project::AudacityProjectMock> m_currentProject;

    std::shared_ptr<PlaybackMock> m_playback;
    std::shared_ptr<PlayerMock> m_player;

    muse::async::Channel<muse::secs_t> m_playbackPositionChanged;
    muse::async::Channel<trackedit::secs_t> m_selectionStartTimeChanged;
    muse::async::Channel<trackedit::secs_t> m_selectionEndTimeChanged;
};

/**
 * @brief Toggle play when stopped without selection or loop
 * @details User clicked play without any additional params
 *          Project has content, no selection, no loop active
 *          Playback should start from current stopped position without seeking
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] Project has content (totalTime = 100.0)
    //! This is set up in SetUp() via m_trackeditProject->totalTime()

    //! [GIVEN] Playback position is at some position (not at the end)
    secs_t currentPosition = 42.0;
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(currentPosition));

    //! [GIVEN] The selection is never consulted for playback
    EXPECT_CALL(*m_selectionController, timeSelectionIsEmpty())
    .Times(0);

    //! [GIVEN] No loop region active
    EXPECT_CALL(*m_player, isLoopRegionActive())
    .WillRepeatedly(Return(false));

    //! [THEN] No seek should occur (play from current stopped position)
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [THEN] Playback region falls back to {lastPlaybackSeekTime, totalPlayTime}.
    //! lastPlaybackSeekTime is 0 (default, no prior seek) and totalPlayTime is 100.
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(0.0), PROJECT_END }))
    .Times(1);

    //! [THEN] Player should start playing from the seek anchor (0.0, no prior seek)
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(secs_t(0.0))))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play passes the playhead position to the player
 * @details With an active loop region the play region cannot be updated, so the
 *          explicit start time is what makes playback start from the playhead
 *          instead of the loop region start (issue #11074)
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_PassesPlayheadToPlayer)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] Playhead is at 5 secs
    const secs_t playheadPosition = 5.0;
    EXPECT_CALL(*m_player, seek(playheadPosition, false))
    .Times(1);
    seek(playheadPosition);

    //! [GIVEN] A loop region is active
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(true));

    //! [THEN] Player starts playing from the playhead position, not the loop start
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(playheadPosition)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play when stopped with the cursor on the end of project
 * @details The cursor itself sits on the project end (e.g. after "rewind to end"), so
 *          there is nothing to play from it: playback restarts from the project start
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_WithCursorOnTheEndOfProject_RestartsFromStart)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] The cursor and the playhead are on the end of project
    m_controller->setLastPlaybackSeekTime(PROJECT_END);
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(PROJECT_END));

    //! [THEN] Seek position to start
    EXPECT_CALL(*m_player, seek(secs_t(0.0), false))
    .Times(1);

    //! [THEN] Player should start playing from the start
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(secs_t(0.0))))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();

    //! [THEN] The cursor follows
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(0.0));
}

/**
 * @brief Toggle play when stopped at the end of a played selection/region
 * @details Playing a selection leaves the playhead at the region end (mid-project).
 *          The next play must continue from the playhead, not jump back to project start.
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_OnTheEndOfPlaybackRegion)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] The played region was a selection {10, 20} and the playhead is at its end
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(20.0) }));
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(secs_t(20.0)));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));

    //! [THEN] Continue from the playhead (20), not from the project start
    EXPECT_CALL(*m_player, seek(secs_t(20.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(0.0), _))
    .Times(0);

    //! [THEN] Playback region runs from the playhead to the project end
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(20.0), PROJECT_END }))
    .Times(1);

    //! [THEN] Player should start playing
    EXPECT_CALL(*m_player, play(_))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play after playback reached the project end restarts from the cursor
 * @details The user placed the cursor at 30s, playback ran to the project end and
 *          stopped there. The next play restarts from the cursor, not from the
 *          project start (issues #12171, #11477)
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_OnTheEndOfProject_RestartsFromLastSeekPosition)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] The cursor is at 30s
    const secs_t cursor = 30.0;
    m_controller->setLastPlaybackSeekTime(cursor);

    //! [GIVEN] The previous playback ran from the cursor and stopped on the project end
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { cursor, PROJECT_END }));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(PROJECT_END));

    //! [THEN] The playhead is moved back to the cursor, never to the project start
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(0.0), _))
    .Times(0);

    //! [THEN] Playback region runs from the cursor to the project end
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { cursor, PROJECT_END }))
    .Times(1);

    //! [THEN] Player starts playing from the cursor
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(cursor)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();

    //! [THEN] The cursor is preserved
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), cursor);
}

/**
 * @brief Toggle play with the playhead parked past the project end restarts from the cursor
 * @details The project shrank below the position where the playhead stopped.
 *          The next play restarts from the cursor, not from the stale playhead
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_PastTheProjectEnd_RestartsFromLastSeekPosition)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] The cursor is at 30s
    const secs_t cursor = 30.0;
    m_controller->setLastPlaybackSeekTime(cursor);

    //! [GIVEN] The playhead stopped at 105s, past the project end (totalTime = 100)
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { cursor, PROJECT_END }));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(secs_t(105.0)));

    //! [THEN] The playhead is moved back to the cursor
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(105.0), _))
    .Times(0);

    //! [THEN] Player starts playing from the cursor
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(cursor)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();

    //! [THEN] The cursor is preserved
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), cursor);
}

/**
 * @brief Toggle play with the cursor past the last clip but inside an active loop region plays
 * @details The loop region {90, 120} extends past the project end (100). The player
 *          plays silence up to the loop end and wraps, so a cursor at 110 is a valid
 *          start and must not be rejected as "past the project end"
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_InsideActiveLoopPastProjectEnd_Plays)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] An active loop region {90, 120} extends past the project end
    setActiveLoopRegion(90.0, 120.0);

    //! [GIVEN] The cursor and the playhead are at 110s, inside the loop region
    const secs_t cursor = 110.0;
    m_controller->setLastPlaybackSeekTime(cursor);
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(cursor));

    //! [THEN] No seek: the playhead is already where playback starts
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [THEN] Player starts playing from the cursor
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(cursor)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play with the cursor on the end of an active loop region that ends the playable range
 * @details The loop region {90, 120} is active and reaches past the project end (100); the
 *          cursor and the playhead sit on its end. Nothing can be played from there, so
 *          playback restarts from the project start, as with a cursor on the project end.
 *          (Before, the loop exemption skipped the restart and Play did nothing)
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_OnActiveLoopEndOnThePlayableEnd_RestartsFromStart)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] An active loop region {90, 120} extends past the project end
    setActiveLoopRegion(90.0, 120.0);

    //! [GIVEN] The cursor and the playhead are on the loop region end
    m_controller->setLastPlaybackSeekTime(120.0);
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(secs_t(120.0)));

    //! [THEN] The playhead is moved to the project start
    EXPECT_CALL(*m_player, seek(secs_t(0.0), false))
    .Times(1);

    //! [THEN] Player starts playing from the project start
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(0.0)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();

    //! [THEN] The cursor is at the project start
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(0.0));
}

/**
 * @brief The playable end is the player's, not derived by the controller
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithinThePlayersPlayableRange_SeeksInStream)
{
    //! [GIVEN] Playback is running and the player's playable range ends past the project end
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playableEndTime())
    .WillByDefault(Return(secs_t(120.0)));

    //! [THEN] The stream is repositioned, playback is not stopped
    EXPECT_CALL(*m_player, seek(secs_t(110.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Seek past the project end, within the playable range
    seek(110.0, true);
}

/**
 * @brief SPEC (issue #11477): an inactive loop region past the last clip extends the play range
 * @details The loop region {90, 120} exists but looping is off; the project ends at 100.
 *          A disabled loop region still marks how far playback goes, so playing from
 *          a cursor inside the clip (95) must run to the loop region end, not to the
 *          clip end. Keep this behaviour: it is the expected one, not a side effect
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_WithInactiveLoopPastProjectEnd_PlaysToTheLoopEnd)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] An inactive loop region {90, 120} extends past the project end (totalTime = 100)
    setInactiveLoopRegion(90.0, 120.0);

    //! [GIVEN] The cursor and the playhead are at 95s, inside the clip and the loop region
    const secs_t cursor = 95.0;
    m_controller->setLastPlaybackSeekTime(cursor);
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(cursor));

    //! [THEN] Playback region runs from the cursor to the loop region end, not the clip end
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { cursor, secs_t(120.0) }))
    .Times(1);

    //! [THEN] No seek: the playhead is already where playback starts
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [THEN] Player starts playing from the cursor
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(cursor)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief SPEC (issue #11477): play again after reaching an inactive loop region end restarts from the cursor
 * @details Playback ran from the cursor (30) through the clip end to the end of the
 *          inactive loop region {90, 120} and stopped there. The next play restarts
 *          from the cursor, never from the project start
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_OnInactiveLoopRegionEnd_RestartsFromLastSeekPosition)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] An inactive loop region {90, 120} extends past the project end (totalTime = 100)
    setInactiveLoopRegion(90.0, 120.0);

    //! [GIVEN] The cursor is at 30s
    const secs_t cursor = 30.0;
    m_controller->setLastPlaybackSeekTime(cursor);

    //! [GIVEN] The previous playback ran from the cursor and stopped on the loop region end
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { cursor, secs_t(120.0) }));
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(secs_t(120.0)));

    //! [THEN] The playhead is moved back to the cursor, never to the project start
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(0.0), _))
    .Times(0);

    //! [THEN] Playback region runs from the cursor to the loop region end
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { cursor, secs_t(120.0) }))
    .Times(1);

    //! [THEN] Player starts playing from the cursor
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(cursor)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();

    //! [THEN] The cursor is preserved
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), cursor);
}

/**
 * @brief Toggle play when there is selection
 * @details User made a selection, placed the playhead before it and clicked play
 *          A time selection must not constrain playback: it should start from
 *          the playhead and flow through the selection to the project end
 */
TEST_F(PlaybackControllerTests, TogglePlay_WithSelection_PlaysFromPlayheadThroughSelection)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] Playhead is at 5 secs
    const secs_t playheadPosition = 5.0;
    EXPECT_CALL(*m_player, seek(playheadPosition, false))
    .Times(1);
    seek(playheadPosition);

    //! [GIVEN] There is selection from 10 to 20 secs
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, dataSelectedStartTime())
    .WillByDefault(Return(secs_t(10.0)));
    ON_CALL(*m_selectionController, dataSelectedEndTime())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] The selection is never consulted for playback
    EXPECT_CALL(*m_selectionController, timeSelectionIsEmpty())
    .Times(0);

    //! [THEN] Playback region is {playhead, totalPlayTime}, not the selection
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { playheadPosition, PROJECT_END }))
    .Times(1);

    //! [THEN] Player should start playing from the playhead, not the selection start
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(playheadPosition)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play when there is a clip selection
 * @details User selected a clip and clicked play
 *          Clip selection does not affect playback: it should run
 *          from the seek position to the end of the project
 */
TEST_F(PlaybackControllerTests, TogglePlay_WithSelection_Clip)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] Playback position is at the beginning
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(secs_t(0.0)));

    //! [GIVEN] There is single clip selection from 10 to 20 secs
    ON_CALL(*m_selectionController, leftMostSelectedItemStartTime())
    .WillByDefault(Return(std::optional<secs_t>(secs_t(10.0))));
    ON_CALL(*m_selectionController, rightMostSelectedItemEndTime())
    .WillByDefault(Return(std::optional<secs_t>(secs_t(20.0))));

    //! [GIVEN] The selection is never consulted for playback
    EXPECT_CALL(*m_selectionController, timeSelectionIsEmpty())
    .Times(0);

    //! [THEN] The clip selection is ignored: playback region falls back to
    //! {lastPlaybackSeekTime, totalPlayTime}
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(0.0), PROJECT_END }))
    .Times(1);

    //! [THEN] No explicit seek (playback runs from the seek position)
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [THEN] Player should start playing
    EXPECT_CALL(*m_player, play(_))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play when already playing
 * @details User clicked play again for pause
 *          Playback should be paused
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenPlaying)
{
    //! [GIVEN] Playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] Player should pause playing
    EXPECT_CALL(*m_player, pause())
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayPause();
}

TEST_F(PlaybackControllerTests, Pause_WhenSeekTargetChangedDuringPlayback_StopsPlayback)
{
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(12.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, pause())
    .Times(0);

    m_controller->setLastPlaybackSeekTime(12.0);
    pause();
}

TEST_F(PlaybackControllerTests, Pause_WhenPlaybackRegionChangesAfterSeekTargetChange_StillStopsPlayback)
{
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(3.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, pause())
    .Times(0);

    m_controller->setLastPlaybackSeekTime(12.0);
    changePlaybackRegion(3.0, 7.0);
    pause();
}

/**
 * @brief Toggle play when already playing with run from start position
 * @details User clicked play with Shift modifier
 *          Playback should run from start position
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenPlaying_PlayAgain)
{
    //! [GIVEN] Playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] Player should stop playing
    EXPECT_CALL(*m_player, stop())
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play/stop-select while playing, then play again
 * @details User pressed X during playback: playback stops and the stop position
 *          becomes the new start position, so the next play continues from where
 *          playback stopped instead of the old start position
 */
TEST_F(PlaybackControllerTests, TogglePlayStopSelect_StopsAndNextPlayContinuesFromStopPosition)
{
    //! [GIVEN] Playback started from 5 secs and is running
    m_controller->setLastPlaybackSeekTime(5.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [GIVEN] The playhead is at 42 secs
    const secs_t stopPosition = 42.0;
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(stopPosition));

    //! [THEN] Playback stops
    EXPECT_CALL(*m_player, stop())
    .Times(1);

    //! [WHEN] Toggle play/stop and set cursor
    togglePlayStopAndSetCursor();

    //! [THEN] The stop position became the new start position
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), stopPosition);

    //! [GIVEN] Playback is stopped now
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [THEN] The next play continues from the stop position, not the old start position
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(stopPosition)))
    .Times(1);

    //! [WHEN] Toggle play/stop-select again
    togglePlayStopAndSetCursor();
}

/**
 * @brief Play/Stop and Set Cursor while playing from a cursor
 * @details User clicked at 5 secs, played and pressed X at 42 secs:
 *          the cursor (a point selection) moves to the stop position
 */
TEST_F(PlaybackControllerTests, PlayStopAndSetCursorCommand_MovesTheCursorToStopPosition)
{
    //! [GIVEN] The selection is a cursor at 5 secs and playback is running
    ON_CALL(*m_selectionController, dataSelectedStartTime())
    .WillByDefault(Return(secs_t(5.0)));
    ON_CALL(*m_selectionController, dataSelectedEndTime())
    .WillByDefault(Return(secs_t(5.0)));
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [GIVEN] The playhead is at 42 secs
    const secs_t stopPosition = 42.0;
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(stopPosition));

    //! [EXPECT] The selection end moves first, so the start is never after the end
    ::testing::InSequence sequence;
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(stopPosition, true))
    .Times(1);
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(stopPosition, true))
    .Times(1);

    //! [WHEN] The Play/Stop and Set Cursor command is sent
    invokeCommand(PLAYBACK_TOGGLE_PLAY_STOP_AND_SET_CURSOR_COMMAND);
}

/**
 * @brief Play/Stop and Set Cursor while playing inside a selection
 * @details User pressed X at 42 secs inside the selection 5..50 secs:
 *          as in Audacity 3, the selection start moves to the stop position and its end stays
 */
TEST_F(PlaybackControllerTests, PlayStopAndSetCursorCommand_InsideSelectionMovesOnlyItsStart)
{
    //! [GIVEN] The selection is 5..50 secs and playback is running
    setTimeSelection(5.0, 50.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [GIVEN] The playhead is at 42 secs
    const secs_t stopPosition = 42.0;
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(stopPosition));

    //! [EXPECT] Only the selection start moves to the stop position
    EXPECT_CALL(*m_selectionController, setDataSelectedEndTime(_, _))
    .Times(0);
    EXPECT_CALL(*m_selectionController, setDataSelectedStartTime(stopPosition, true))
    .Times(1);

    //! [WHEN] The Play/Stop and Set Cursor command is sent
    invokeCommand(PLAYBACK_TOGGLE_PLAY_STOP_AND_SET_CURSOR_COMMAND);
}

/**
 * @brief Toggle play when paused
 * @details User clicked play again for resume
 *          Playback should resume
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenPaused)
{
    //! [GIVEN] Playback is paused
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    //! [THEN] Player should resume playing
    EXPECT_CALL(*m_player, resume())
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play when paused with an active loop region resumes
 * @details Play after pause must resume from the paused position, not restart,
 *          regardless of the loop region owning the player's play region
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenPaused_WithActiveLoop_Resumes)
{
    //! [GIVEN] Playback started while stopped, giving a valid last playback region
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    changePlaybackRegion(0.0, PROJECT_END);

    //! [GIVEN] A loop region is active; the player's play region is the loop region
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(true));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(20.0) }));

    //! [GIVEN] Playback is paused
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    //! [THEN] Playback resumes from the paused position — no stop, no restart
    EXPECT_CALL(*m_player, resume())
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief Toggle play when paused with changing selection
 * @details User changed the selection while regular playback was paused, then
 *          clicked play: the played region is untouched and playback resumes
 *          from the paused position instead of restarting
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenPaused_WithChangingSelection)
{
    //! [GIVEN] User started playback, then paused it
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    togglePlayStop();

    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    togglePlayPause();

    //! [GIVEN] In paused state
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    PlaybackRegion selectionRegion = { secs_t(10.0), secs_t(20.0) };

    //! [THEN] The played region is untouched
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);

    //! [WHEN] First: user changed selection
    changePlaybackRegion(selectionRegion.start, selectionRegion.end);

    //! [THEN] Playback resumes — no stop, no restart
    EXPECT_CALL(*m_player, resume())
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Second: press Space
    togglePlayStop();

    //! [THEN] The seek anchor is at the new selection start
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), selectionRegion.start);
}

/**
 * @brief Toggle play when the playback region start time is more than total time
 * @details The playback region was set past the project end
 *          Playback shouldn't be started
 */
TEST_F(PlaybackControllerTests, TogglePlay_StartTimeIsMoreThanTotalTime)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] The playback region is past the project end (totalTime = 100)
    PlaybackRegion region = { secs_t(1000.0), secs_t(2000.0) };

    //! [THEN] The region is forwarded to the player by the region change
    EXPECT_CALL(*m_player, setPlaybackRegion(region))
    .Times(1);

    //! [THEN] Player shouldn't start playing
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Change the playback region and toggle play
    changePlaybackRegion(region.start, region.end);
    togglePlayStop();
}

/**
 * @brief Seek playback position to a new time
 * @details User clicked on the clips view
 *          Player should only seek to new time
 */
TEST_F(PlaybackControllerTests, Seek_WhenNotPlaying)
{
    //! [GIVEN] New seek time
    secs_t newSeekTime = 10.0;

    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [THEN] Playback will be seek to the new seek position
    EXPECT_CALL(*m_player, seek(newSeekTime, false /* applyIfPlaying */))
    .Times(1);

    //! [WHEN] Seek to the new time
    seek(newSeekTime);
}

/**
 * @brief Seek playback position to a new time when paused
 * @details User clicked on the clips view
 *          Player should stop and seek to new time
 */
TEST_F(PlaybackControllerTests, Seek_WhenPaused)
{
    //! [GIVEN] New seek time
    secs_t newSeekTime = 10.0;

    //! [GIVEN] Playback is paused
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    //! [THEN] Playback will be seek to the new seek position
    EXPECT_CALL(*m_player, seek(newSeekTime, false /* applyIfPlaying */))
    .Times(1);

    //! [THEN] Player should stop playing
    EXPECT_CALL(*m_player, stop())
    .Times(1);

    //! [WHEN] Seek to the new time
    seek(newSeekTime);
}

/**
 * @brief Seek playback position to a new time with triggering play
 * @details User clicked on the bottom section of timeline
 *          Player should seek to new time and start playing
 */
TEST_F(PlaybackControllerTests, Seek_WithTriggeringPlay)
{
    //! [GIVEN] New seek time
    secs_t newSeekTime = 10.0;

    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [THEN] Playback will be seek to the new seek position
    EXPECT_CALL(*m_player, seek(newSeekTime, true /* applyIfPlaying */))
    .Times(1);

    //! [THEN] Player should start playing from the seek time
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(newSeekTime)))
    .Times(1);

    //! [WHEN] Seek to the new time with triggering play
    seek(newSeekTime, true);
}

/**
 * @brief Seek playback position to a new time with triggering play and playback is already playing
 * @details User clicked on the bottom section of timeline
 *          Player should only seek to new time
 */
TEST_F(PlaybackControllerTests, Seek_WithTriggeringPlay_AlreadyPlaying)
{
    //! [GIVEN] New seek time
    secs_t newSeekTime = 10.0;

    //! [GIVEN] Playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] Playback will be seek to the new seek position
    EXPECT_CALL(*m_player, seek(newSeekTime, true /* applyIfPlaying */))
    .Times(1);

    //! [THEN] Player shouldn't start playing again
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek to the new time with triggering play
    seek(newSeekTime, true);
}

/**
 * @brief Seek playback position to a new time that is more than total time with triggering play
 * @details User clicked on the bottom section of timeline
 *          Player should only seek to new time without play
 */
TEST_F(PlaybackControllerTests, Seek_WithTriggeringPlay_FromTimeThatIsMoreThanTotalTime)
{
    //! [GIVEN] New seek time more than total time
    secs_t newSeekTime = 1000.0;

    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [THEN] Playback will be seek to the new seek position
    EXPECT_CALL(*m_player, seek(newSeekTime, true /* applyIfPlaying */))
    .Times(1);

    //! [THEN] Player shouldn't start playing
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek to the new time with triggering play
    seek(newSeekTime, true);
}

/*
 * Seeks with an active loop region, every state: the play region is the loop region, but a
 * seek may leave it in either direction. Within the playable range a seek continues (or
 * starts) playback from the seek time; beyond the playable end there is nothing to play.
 * The engine side (where the stream lands, when it loops) is covered by
 * DefaultPlaybackPolicyTests; the loop region {40, 60} lies inside a project ending at 100.
 */

/**
 * @brief SPEC (issue #13028, PR #12755): a seek past the loop region end while playing continues playback from there
 * @details The ruler click lands after the loop region: playback goes on from the clicked
 *          time to the playable end, in-stream. Before, the seek counted as outside the
 *          play region and stopped playback wherever the playhead was
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithActiveLoop_PastTheLoopEnd_SeeksInStream)
{
    //! [GIVEN] Playback is running with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The stream is repositioned, playback neither stops nor restarts
    EXPECT_CALL(*m_player, seek(secs_t(70.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek past the loop region end, continuing playback
    seek(70.0, true);
}

/**
 * @brief SPEC (issue #13028, PR #12755): a seek past the loop region end without triggering play only moves the cursor
 * @details A seek while playing that does not ask to continue from there (e.g. the clips view)
 *          sets where the next play starts; playback is left alone
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithActiveLoop_PastTheLoopEnd_WithoutTriggerPlay_OnlyMovesTheCursor)
{
    //! [GIVEN] Playback is running with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The position is forwarded without repositioning the stream; no stop, no play
    EXPECT_CALL(*m_player, seek(secs_t(70.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek past the loop region end without triggering play
    seek(70.0, false);

    //! [THEN] The cursor moved there
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(70.0));
}

/**
 * @brief A seek before the loop region while playing continues playback from there
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithActiveLoop_BeforeTheLoop_SeeksInStream)
{
    //! [GIVEN] Playback is running with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The stream is repositioned, playback neither stops nor restarts
    EXPECT_CALL(*m_player, seek(secs_t(10.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek before the loop region, continuing playback
    seek(10.0, true);
}

/**
 * @brief A seek inside the loop region while playing continues playback from there
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithActiveLoop_InsideTheLoop_SeeksInStream)
{
    //! [GIVEN] Playback is running with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The stream is repositioned, playback neither stops nor restarts
    EXPECT_CALL(*m_player, seek(secs_t(45.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek inside the loop region, continuing playback
    seek(45.0, true);
}

/**
 * @brief A seek beyond the playable end while playing stops playback and parks the playhead there
 * @details There is nothing to play from there; the next play restarts from the project start
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithActiveLoop_BeyondThePlayableEnd_StopsAndMovesThePlayhead)
{
    //! [GIVEN] Playback is running with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] Playback is stopped and the playhead moved; nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(150.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek beyond the playable end (totalTime = 100)
    seek(150.0, true);
}

/**
 * @brief A seek exactly onto the playable end while playing stops and parks the playhead there
 * @details Nothing can be played from the end. The player reports the new position while it
 *          seeks; the end handling must neither move the cursor back nor restart the player
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_OnThePlayableEnd_StopsAndParksThePlayhead)
{
    //! [GIVEN] Playback is running from the cursor 20; the player reports its state as Au3Player does
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    m_controller->setLastPlaybackSeekTime(20.0);
    letSeeksReportThePosition();
    letStopsReportTheStatus();

    //! [THEN] Playback is stopped and the playhead parked on the end; nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(PROJECT_END, _))
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(20.0), _))
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek exactly onto the playable end
    seek(PROJECT_END, true);

    //! [THEN] The cursor is on the end
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), PROJECT_END);
}

/**
 * @brief A seek inside a loop region that extends past the project end continues playback
 * @details The loop region {90, 120} reaches past the project end (100): the playable end
 *          is the loop region end, so 110 is a valid seek
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithActiveLoopPastTheProjectEnd_InsideTheLoop_SeeksInStream)
{
    //! [GIVEN] Playback is running with an active loop region {90, 120}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(90.0, 120.0);

    //! [THEN] The stream is repositioned, playback neither stops nor restarts
    EXPECT_CALL(*m_player, seek(secs_t(110.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek past the project end but inside the loop region
    seek(110.0, true);
}

/**
 * @brief A seek beyond the end of a loop region that extends past the project end stops playback
 * @details Beyond the loop region end there is nothing to play: it is the playable end
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_WithActiveLoopPastTheProjectEnd_BeyondTheLoopEnd_Stops)
{
    //! [GIVEN] Playback is running with an active loop region {90, 120}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(90.0, 120.0);

    //! [THEN] Playback is stopped and nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek beyond the loop region end
    seek(130.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek past the end of a played selection continues playback from there
 * @details Playing the selection {10, 20}, the ruler click after it lands there and playback
 *          goes on to the playable end, in-stream (the engine extends the stream). Before,
 *          the seek counted as outside the play region and stopped playback
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_PastTheSelectionEnd_SeeksInStream)
{
    //! [GIVEN] The selection {10, 20} is being played (no loop region)
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setTimeSelection(10.0, 20.0);
    playSelection();
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(20.0) }));

    //! [THEN] The stream is repositioned, playback neither stops nor restarts
    EXPECT_CALL(*m_player, seek(secs_t(30.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek past the selection end, continuing playback
    seek(30.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek past a played selection while a loop region is active restarts from there
 * @details With a loop region active the selection plays as a one-shot range the engine
 *          cannot extend, so the player is restarted from the seek time
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_WithActiveLoop_PastTheSelectionEnd_RestartsFromThere)
{
    //! [GIVEN] The selection {10, 20} is being played as a range, with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setActiveLoopRegion(40.0, 60.0);
    setTimeSelection(10.0, 20.0);
    playSelection();
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] The range playback is stopped and the player restarted from the seek time
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(30.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(30.0)))
    .Times(1);

    //! [WHEN] Seek past the selection end, continuing playback
    seek(30.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek inside a played selection keeps the selection as the play range
 * @details A selection bounds its playback for as long as it runs, wherever the playhead is
 *          seeked meanwhile (like a loop region keeps looping wherever the seek lands inside
 *          it). The seek is applied in-stream, and the selection is still the one being played:
 *          dragging its end afterwards still re-bounds playback. Before, any seek ended the
 *          selection playback and playback ran on to the playable end
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_InsideTheSelection_SeeksInStreamAndKeepsTheSelection)
{
    //! [GIVEN] The selection {10, 20} is being played (no loop region)
    startPlayingSelection(10.0, 20.0);

    //! [THEN] The stream is repositioned, playback neither stops nor restarts
    EXPECT_CALL(*m_player, seek(secs_t(15.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek inside the selection, continuing playback
    seek(15.0, true);

    //! [THEN] The selection is still being played: dragging its end re-bounds playback
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(10.0), secs_t(25.0) }))
    .Times(1);

    //! [WHEN] User drags the selection end to 25
    dragSelectionEnd(secs_t(25.0));
}

/**
 * @brief SPEC (PR #12755): a seek before a played selection keeps the selection as the play range
 * @details Same as inside: playback runs into the selection and stops at its end
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_BeforeTheSelectionStart_SeeksInStreamAndKeepsTheSelection)
{
    //! [GIVEN] The selection {10, 20} is being played (no loop region)
    startPlayingSelection(10.0, 20.0);

    //! [THEN] The stream is repositioned, playback neither stops nor restarts
    EXPECT_CALL(*m_player, seek(secs_t(5.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek before the selection start, continuing playback
    seek(5.0, true);

    //! [THEN] The selection is still being played: dragging its end re-bounds playback
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(10.0), secs_t(25.0) }))
    .Times(1);

    //! [WHEN] User drags the selection end to 25
    dragSelectionEnd(secs_t(25.0));
}

/**
 * @brief SPEC (PR #12755): past a played selection by a seek, playback is not stopped at the selection end
 * @details After a seek past the selection end playback runs on to the playable end; the
 *          player still reports the selection as its play region (the stream's range), so the
 *          controller must not take the playhead past it for "reached the end"
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_PastThePlayedSelection_AfterASeekPastItsEnd_DoesNotStop)
{
    //! [GIVEN] The selection {10, 20} is being played, and the user seeked past it
    startPlayingSelection(10.0, 20.0);
    seek(30.0, true);

    //! [GIVEN] The playhead is past the selection, before the playable end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(35.0)));

    //! [THEN] Playback is not stopped
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(35.0));
}

/**
 * @brief SPEC (PR #12755): a seek past a played selection must not stop playback on the position the seek itself reports
 * @details The player reports the new position during the seek, before the controller's seek
 *          returns: the controller must already know the playhead is past the selection, or
 *          it takes the position for "reached the selection end" and stops the playback it is
 *          repositioning
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_PastTheSelectionEnd_WithThePositionReportedBySeek_DoesNotStop)
{
    //! [GIVEN] The selection {10, 20} is being played, and the player reports positions while seeking
    startPlayingSelection(10.0, 20.0);
    letSeeksReportThePosition();

    //! [THEN] The stream is repositioned and playback is not stopped
    EXPECT_CALL(*m_player, seek(secs_t(30.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Seek past the selection end, continuing playback
    seek(30.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek inside a played selection while paused restarts bounded by the selection
 * @details A paused stream is torn down by a seek (as elsewhere). The selection stays the play
 *          region, so playback restarts from the seek time and stops at the selection end
 */
TEST_F(PlaybackControllerTests, Seek_WhenPaused_WhilePlayingSelection_InsideTheSelection_RestartsBoundedByTheSelection)
{
    //! [GIVEN] The selection {10, 20} was being played and is paused
    startPlayingSelection(10.0, 20.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    //! [THEN] The paused stream is stopped, the playhead moved, and playback restarts from the
    //! seek time with the selection as the play region
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(15.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(10.0), secs_t(20.0) }))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(15.0)))
    .Times(1);

    //! [WHEN] Seek inside the selection, triggering play
    seek(15.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek past a played selection while paused restarts from there, to the playable end
 * @details The selection stays the play region (a later seek back inside is bounded by it
 *          again); started past its end, the player runs to the playable end
 */
TEST_F(PlaybackControllerTests, Seek_WhenPaused_WhilePlayingSelection_PastTheSelectionEnd_RestartsFromThere)
{
    //! [GIVEN] The selection {10, 20} was being played and is paused
    startPlayingSelection(10.0, 20.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    //! [THEN] The paused stream is stopped, the playhead moved, and playback restarts from the
    //! seek time with the selection as the play region
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(30.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(10.0), secs_t(20.0) }))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(30.0)))
    .Times(1);

    //! [WHEN] Seek past the selection end, triggering play
    seek(30.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek inside a played selection while a loop region is active restarts the rest of the selection
 * @details With a loop region active the selection plays as a one-shot range the engine cannot
 *          reposition, so the player is restarted with the range from the seek time to the
 *          selection end. Before, it restarted a loop-aware playback that ignored the selection
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_WithActiveLoop_InsideTheSelection_RestartsTheRestOfTheSelection)
{
    //! [GIVEN] The selection {10, 20} is being played as a range, with an active loop region {40, 60}
    setActiveLoopRegion(40.0, 60.0);
    startPlayingSelection(10.0, 20.0);

    //! [THEN] The range playback is stopped and the rest of the selection played from the seek time
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(15.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, playRange(PlaybackRegion { secs_t(15.0), secs_t(20.0) }))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek inside the selection, continuing playback
    seek(15.0, true);
}

/**
 * @brief SPEC (PR #12755): seeked past a played selection and back inside, with a loop region active, the selection bounds playback again
 * @details The selection bounds its playback until it stops, however many seeks in between:
 *          past the end playback restarts free (loop-aware); back inside it restarts the rest
 *          of the selection
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_WithActiveLoop_PastTheEndThenBackInside_RestartsTheRestOfTheSelection)
{
    //! [GIVEN] The selection {10, 20} is being played as a range, with an active loop region {40, 60}
    setActiveLoopRegion(40.0, 60.0);
    startPlayingSelection(10.0, 20.0);

    //! [THEN] Both seeks restart the player, each stop before its restart: free from 30, then the
    //! rest of the selection from 15
    testing::InSequence inSequence;
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(30.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(30.0)))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(15.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, playRange(PlaybackRegion { secs_t(15.0), secs_t(20.0) }))
    .Times(1);

    //! [WHEN] Seek past the selection end, then back inside the selection
    seek(30.0, true);
    seek(15.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek inside a played selection while paused with a loop region active restarts the rest of the selection
 */
TEST_F(PlaybackControllerTests, Seek_WhenPaused_WhilePlayingSelection_WithActiveLoop_InsideTheSelection_RestartsTheRestOfTheSelection)
{
    //! [GIVEN] The selection {10, 20} was being played as a range, with an active loop region {40, 60}, and is paused
    setActiveLoopRegion(40.0, 60.0);
    startPlayingSelection(10.0, 20.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    //! [THEN] The paused range playback is stopped and the rest of the selection played from the seek time
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(15.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, playRange(PlaybackRegion { secs_t(15.0), secs_t(20.0) }))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek inside the selection, triggering play
    seek(15.0, true);
}

/**
 * @brief A seek beyond the project end while playing stops playback and parks the playhead there
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlaying_BeyondTheProjectEnd_StopsAndMovesThePlayhead)
{
    //! [GIVEN] Playback is running from the project start to its end (no loop region)
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(0.0), PROJECT_END }));

    //! [THEN] Playback is stopped and the playhead moved; nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(150.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek beyond the project end
    seek(150.0, true);
}

/**
 * @brief SPEC (issue #13028, PR #12755): a seek past the loop region end while paused stops the stream and plays from there
 * @details A paused stream is torn down by a seek (as before); with triggering play the
 *          playback restarts from the clicked time, after the loop region
 */
TEST_F(PlaybackControllerTests, Seek_WhenPaused_WithActiveLoop_PastTheLoopEnd_StopsAndPlaysFromThere)
{
    //! [GIVEN] Playback is paused with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The paused stream is stopped and playback starts from the seek time
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(70.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(70.0)))
    .Times(1);

    //! [WHEN] Seek past the loop region end, triggering play
    seek(70.0, true);
}

/**
 * @brief A seek past the loop region end while paused, without triggering play, only stops
 */
TEST_F(PlaybackControllerTests, Seek_WhenPaused_WithActiveLoop_PastTheLoopEnd_WithoutTriggerPlay_StopsOnly)
{
    //! [GIVEN] Playback is paused with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The paused stream is stopped and the playhead moved; nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(70.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek past the loop region end without triggering play
    seek(70.0, false);
}

/**
 * @brief A seek beyond the playable end while paused stops and does not play
 */
TEST_F(PlaybackControllerTests, Seek_WhenPaused_WithActiveLoop_BeyondThePlayableEnd_DoesNotPlay)
{
    //! [GIVEN] Playback is paused with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The paused stream is stopped and the playhead moved; nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(150.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek beyond the playable end, triggering play
    seek(150.0, true);
}

/**
 * @brief SPEC (issue #13021, PR #12755): a seek past the loop region end while stopped plays from there
 * @details The ruler click after the loop region starts playback from the clicked time
 *          (which then runs to the playable end). Before, the seek counted as outside the
 *          play region and nothing played
 */
TEST_F(PlaybackControllerTests, Seek_WhenStopped_WithActiveLoop_PastTheLoopEnd_PlaysFromThere)
{
    //! [GIVEN] Playback is stopped with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] Playback starts from the seek time; no stop
    EXPECT_CALL(*m_player, seek(secs_t(70.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(70.0)))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Seek past the loop region end, triggering play
    seek(70.0, true);
}

/**
 * @brief SPEC (PR #12755): a seek inside the loop region while stopped plays from the seek time
 * @details With an active loop region the player's play region is the loop region, so a
 *          play without an explicit start would begin at the loop start, not where the
 *          user clicked
 */
TEST_F(PlaybackControllerTests, Seek_WhenStopped_WithActiveLoop_InsideTheLoop_PlaysFromTheSeekTime)
{
    //! [GIVEN] Playback is stopped with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] Playback starts from the seek time, not from the loop start
    EXPECT_CALL(*m_player, seek(secs_t(45.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(45.0)))
    .Times(1);

    //! [WHEN] Seek inside the loop region, triggering play
    seek(45.0, true);
}

/**
 * @brief A seek beyond the playable end while stopped does not play
 */
TEST_F(PlaybackControllerTests, Seek_WhenStopped_WithActiveLoop_BeyondThePlayableEnd_DoesNotPlay)
{
    //! [GIVEN] Playback is stopped with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The playhead is moved; nothing plays
    EXPECT_CALL(*m_player, seek(secs_t(150.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek beyond the playable end, triggering play
    seek(150.0, true);
}

/**
 * @brief A seek past the loop region end while stopped, without triggering play, only moves the playhead
 */
TEST_F(PlaybackControllerTests, Seek_WhenStopped_WithActiveLoop_PastTheLoopEnd_WithoutTriggerPlay_OnlyMovesThePlayhead)
{
    //! [GIVEN] Playback is stopped with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setActiveLoopRegion(40.0, 60.0);

    //! [THEN] The playhead is moved; no stop, no play
    EXPECT_CALL(*m_player, seek(secs_t(70.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek past the loop region end without triggering play
    seek(70.0, false);

    //! [THEN] The cursor moved there
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(70.0));
}

/**
 * @brief Rewind to start
 * @details User clicked rewind to start button
 *         Selection should be cleared
 */
TEST_F(PlaybackControllerTests, Rewind_ToStart_CheckSelectionReset)
{
    //! [GIVEN] No matter of current clip/range selection

    //! [THEN]
    //! Time (clip or range) selection is reset
    EXPECT_CALL(*m_selectionController, resetTimeSelection())
    .Times(1);

    //! [WHEN] Rewind to start
    rewindToStart();
}

/**
 * @brief Rewind to end
 * @details User clicked rewind to end button
 *          Selection should be cleared
 */
TEST_F(PlaybackControllerTests, Rewind_ToEnd_CheckSelectionReset)
{
    //! [GIVEN] No matter of current clip/range selection

    //! [THEN]
    //! Time (clip or range) selection is reset
    EXPECT_CALL(*m_selectionController, resetTimeSelection())
    .Times(1);

    //! [WHEN] Rewind to end
    rewindToEnd();
}

/**
 * @brief Seek then stop should keep the cursor.
 * @details User clicks the cursor at 42s, then presses Stop. The player
 *          should be seeked back to the cursor, not to an empty position.
 */
TEST_F(PlaybackControllerTests, Stop_PreservesSeekPosition)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] No active playback region (seek-validity check uses totalPlayTime)
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion {}));

    const secs_t cursor = 42.0;

    //! [THEN] Player is seeked to the cursor (once by the click, once by
    //! the subsequent stop-and-seek)
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(2);

    //! [THEN] Stop stops the player
    EXPECT_CALL(*m_player, stop())
    .Times(1);

    //! [WHEN] User clicks the cursor at 42s
    seek(cursor, false);

    //! [WHEN] Then presses Stop
    stop();
}

/**
 * @brief A region change during regular playback only moves the seek anchor
 * @details Playback is running from the cursor to the project end (no selection is
 *          being played): a region change does not re-bound or restart it; only the
 *          seek anchor follows the new start, so stopping returns the playhead there
 */
TEST_F(PlaybackControllerTests, ChangePlaybackRegion_WhileRegularPlayback_OnlyMovesSeekAnchor)
{
    //! [GIVEN] Regular playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    togglePlayStop();
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] The played region is untouched — no push, no stop, no restart
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    bool seekTimeChangeNotified = false;
    m_controller->lastPlaybackSeekTimeChanged().onNotify(nullptr, [&seekTimeChangeNotified]() {
        seekTimeChangeNotified = true;
    });

    //! [WHEN] The playback region change action arrives with {10, 20}
    changePlaybackRegion(10.0, 20.0);

    //! [THEN] The seek anchor is at the new start and the change was notified
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(10.0));
    EXPECT_TRUE(seekTimeChangeNotified);
}

/**
 * @brief Dragging the selection end while playing it updates the playback region live
 * @details A selection is being played and the user drags its end: the new selection
 *          is pushed to the player as the playback region without stopping or
 *          restarting playback
 */
TEST_F(PlaybackControllerTests, SelectionEndChange_WhilePlayingSelection_UpdatesPlaybackRegion)
{
    //! [GIVEN] The selection {10, 20} is being played
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setTimeSelection(secs_t(10.0), secs_t(20.0));
    playSelection();

    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] The new selection is pushed as the playback region — no stop, no restart
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(10.0), secs_t(25.0) }))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] User drags the selection end to 25
    dragSelectionEnd(secs_t(25.0));
}

/**
 * @brief The selection end dragged over the playhead bounds the playback again after a seek past the selection
 * @details The user seeked past the played selection, so playback runs on to the playable end;
 *          extending the selection past the playhead makes its end the playback end again
 */
TEST_F(PlaybackControllerTests, SelectionEndChange_WhilePlayingSelection_DraggedOverThePlayhead_BoundsPlaybackAgain)
{
    //! [GIVEN] The selection {10, 20} is being played, the user seeked past it, the playhead is at 35
    startPlayingSelection(10.0, 20.0);
    seek(30.0, true);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(35.0)));

    //! [WHEN] User drags the selection end to 40, over the playhead
    dragSelectionEnd(secs_t(40.0));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(40.0) }));

    //! [THEN] Reaching the new selection end stops playback there
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position reached the new selection end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(40.0)));
    m_playbackPositionChanged.send(secs_t(40.0));
}

/**
 * @brief The selection end dragged behind the playhead, after a seek past the selection, keeps playback running on
 */
TEST_F(PlaybackControllerTests, SelectionEndChange_WhilePlayingSelection_DraggedBehindThePlayheadAfterASeekPastTheEnd_KeepsRunningOn)
{
    //! [GIVEN] The selection {10, 20} is being played, the user seeked past it, the playhead is at 35
    startPlayingSelection(10.0, 20.0);
    seek(30.0, true);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(35.0)));

    //! [WHEN] User drags the selection end to 18, still behind the playhead
    dragSelectionEnd(secs_t(18.0));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(18.0) }));

    //! [THEN] Playback keeps running on
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Playback position changed
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(50.0)));
    m_playbackPositionChanged.send(secs_t(50.0));
}

/**
 * @brief The selection end dragged behind the playhead ends the selection playback at the next position update
 */
TEST_F(PlaybackControllerTests, SelectionEndChange_WhilePlayingSelection_DraggedBehindThePlayhead_Stops)
{
    //! [GIVEN] The selection {10, 20} is being played, the playhead is at 15
    startPlayingSelection(10.0, 20.0);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(15.0)));

    //! [WHEN] User drags the selection end to 12, behind the playhead
    dragSelectionEnd(secs_t(12.0));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(12.0) }));

    //! [THEN] Playback is stopped where the playhead is
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(15.0));
}

/**
 * @brief Selection changes during regular playback do not affect it
 * @details Playback is running from the cursor to the project end (no selection is
 *          being played): dragging a selection neither re-bounds the played region
 *          nor stops playback
 */
TEST_F(PlaybackControllerTests, SelectionChange_WhileRegularPlayback_DoesNotTouchPlaybackRegion)
{
    //! [GIVEN] Regular playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    togglePlayStop();
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [GIVEN] The selection is {10, 20}
    setTimeSelection(secs_t(10.0), secs_t(20.0));

    //! [THEN] Nothing is pushed to the player and playback keeps running
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] User drags the selection end to 25
    dragSelectionEnd(secs_t(25.0));
}

/**
 * @brief Dragging the selection start while playing moves the seek anchor
 * @details The user drags the selection start during playback: the new selection is
 *          pushed to the player as the playback region and the seek anchor follows
 *          the new start, so stopping returns the playhead there
 */
TEST_F(PlaybackControllerTests, SelectionStartChange_WhilePlayingSelection_MovesSeekAnchor)
{
    //! [GIVEN] The selection {10, 25} is being played (the anchor is at its start)
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setTimeSelection(secs_t(10.0), secs_t(25.0));
    playSelection();

    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] The new selection is pushed as the playback region — no stop, no restart
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(5.0), secs_t(25.0) }))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    bool seekTimeChangeNotified = false;
    m_controller->lastPlaybackSeekTimeChanged().onNotify(nullptr, [&seekTimeChangeNotified]() {
        seekTimeChangeNotified = true;
    });

    //! [WHEN] User drags the selection start to 5
    dragSelectionStart(secs_t(5.0));

    //! [THEN] The seek anchor follows the new start and the change was notified
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(5.0));
    EXPECT_TRUE(seekTimeChangeNotified);
}

/**
 * @brief Selection changes while stopped do not touch the playback region
 * @details The playback region is derived from the selection when playback starts;
 *          only an active playback follows selection changes live
 */
TEST_F(PlaybackControllerTests, SelectionChange_WhenStopped_DoesNotTouchPlaybackRegion)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] The selection is {10, 20}
    setTimeSelection(secs_t(10.0), secs_t(20.0));

    //! [THEN] Nothing is pushed to the player
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);

    //! [WHEN] User drags the selection end to 25
    dragSelectionEnd(secs_t(25.0));
}

/**
 * @brief Shrinking the selection behind the playhead stops selection playback
 * @details A selection is being played and its end is dragged to before the
 *          current playback position, so the next position update stops the player
 */
TEST_F(PlaybackControllerTests, SelectionShrunkBehindPlayhead_WhilePlayingSelection_Stops)
{
    //! [GIVEN] The selection {10, 60} is being played and the playhead is at 50
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setTimeSelection(secs_t(10.0), secs_t(60.0));
    playSelection();

    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(50.0)));

    //! [THEN] The shrunken selection reaches the player as the playback region
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(10.0), secs_t(20.0) }))
    .Times(1);

    //! [WHEN] User drags the selection end to 20, behind the playhead
    dragSelectionEnd(secs_t(20.0));

    //! [GIVEN] The player now reports the shrunken region
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(20.0) }));

    //! [THEN] Player is stopped on the next position update
    EXPECT_CALL(*m_player, stop())
    .Times(1);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(50.0));
}

/**
 * @brief Toggle play with no selection plays from the cursor to project end.
 * @details Cursor is at 30s (e.g. just after recording finished), nothing
 *          is selected. Pressing Space should set the playback region to
 *          {cursor, totalPlayTime} and start playing.
 */
TEST_F(PlaybackControllerTests, TogglePlay_AfterRecord_PlaysFromSeekToProjectEnd)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] Cursor is at 30s
    const secs_t recordEnd = 30.0;
    m_controller->setLastPlaybackSeekTime(recordEnd);

    //! [GIVEN] Playhead is at the cursor (not at project end)
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(recordEnd));

    //! [GIVEN] The selection is never consulted for playback
    EXPECT_CALL(*m_selectionController, timeSelectionIsEmpty())
    .Times(0);

    //! [THEN] Playback region is {cursor, totalPlayTime}
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { recordEnd, PROJECT_END }))
    .Times(1);

    //! [THEN] Player starts playing
    EXPECT_CALL(*m_player, play(_))
    .Times(1);

    //! [WHEN] User presses Space
    togglePlayStop();
}

/**
 * @brief Playback does not stop when passing a former selection end
 * @details Playback runs with region {5, 100} (playhead to project end).
 *          Reaching a position in the middle (e.g. the end of a time selection
 *          at 20s) must not stop the player.
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_InsideRegion_DoesNotStop)
{
    //! [GIVEN] Playback is running with region {5, 100}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(5.0), PROJECT_END }));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));

    //! [GIVEN] Playback position is at 20s (inside the region)
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] Player is not stopped
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(20.0));
}

/**
 * @brief Playback stops at the end of the playback region / project
 * @details The region {5, 100} ends on the project end, so the playhead also returns
 *          to the cursor (the region start) when it is reached
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnRegionEnd_Stops)
{
    //! [GIVEN] The playback region is {5, 100}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    changePlaybackRegion(5.0, PROJECT_END);

    //! [GIVEN] Playback is running with that region
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(5.0), PROJECT_END }));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));

    //! [GIVEN] Playback position reached the region end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));

    //! [THEN] Player is stopped and the playhead returns to the cursor
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(5.0), false))
    .Times(1);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(PROJECT_END);
}

/**
 * @brief Loop playback is not stopped at the loop region end
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnLoopRegionEnd_DoesNotStop)
{
    //! [GIVEN] Playback is running with an active loop region {10, 20}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(10.0, 20.0);

    //! [GIVEN] Playback position reached the loop region end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] Player is not stopped (the loop wraps around)
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(20.0));
}

/**
 * @brief Loop playback is not stopped when the loop region ends on the project end
 * @details Loop region {90, 100} is active and the project ends at 100. A position
 *          update that lands exactly on the project end must not stop the player:
 *          the engine wraps to the loop start by itself (issue #12683)
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnProjectEnd_WithActiveLoopEndingOnProjectEnd_DoesNotStop)
{
    //! [GIVEN] Playback is running with an active loop region {90, 100}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(90.0, PROJECT_END);

    //! [GIVEN] Playback position landed exactly on the project end (totalTime = 100)
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));

    //! [THEN] Player is not stopped (the loop wraps around)
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(PROJECT_END);
}

/**
 * @brief Loop playback is not stopped when the loop region extends past the project end
 * @details Loop region {90, 120} is active and the project ends at 100. Neither a
 *          position update on the project end nor one beyond it (the player plays
 *          silence up to the loop end) must stop the player (issue #12683)
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnProjectEnd_WithActiveLoopPastProjectEnd_DoesNotStop)
{
    //! [GIVEN] Playback is running with an active loop region {90, 120}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(90.0, 120.0);

    //! [THEN] Player is never stopped
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Playback position landed exactly on the project end (totalTime = 100)
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));
    m_playbackPositionChanged.send(PROJECT_END);

    //! [WHEN] Playback position is past the project end, inside the loop region
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(110.0)));
    m_playbackPositionChanged.send(secs_t(110.0));
}

/**
 * @brief SPEC (PR #12755): a run past the loop region ends at the playable end, back at the cursor
 * @details The cursor sits after the active loop region {40, 60} (or a seek went there), so
 *          the stream runs on without looping. Reaching the playable end ends playback like
 *          any run to the end: the player is stopped and the playhead returns to the cursor.
 *          Before, an active loop region exempted every position update and the playhead
 *          was left on the end
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_PastActiveLoop_OnThePlayableEnd_StopsAndReturnsToLastSeekPosition)
{
    //! [GIVEN] The cursor is at 70s, after the active loop region {40, 60}, and playback is running
    const secs_t cursor = 70.0;
    m_controller->setLastPlaybackSeekTime(cursor);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(40.0, 60.0);

    //! [GIVEN] Playback position reached the playable end (totalTime = 100)
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));

    //! [THEN] Player is stopped and the playhead returns to the cursor
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(1);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(PROJECT_END);

    //! [THEN] The cursor is preserved
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), cursor);
}

/**
 * @brief A run past the loop region is not stopped before the playable end
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_PastActiveLoop_BeforeThePlayableEnd_DoesNotStop)
{
    //! [GIVEN] Playback is running past the active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(40.0, 60.0);

    //! [GIVEN] Playback position is between the loop region and the playable end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(80.0)));

    //! [THEN] Player is not stopped and the playhead is not moved
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(80.0));
}

/**
 * @brief A position within the 1 ms tolerance past the loop region end still counts as looping
 * @details Pins the tolerance that keeps a wrap on the loop end from being taken for a run
 *          past it; the loop region {90, 100} ends on the playable end
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_JustPastActiveLoopEnd_WithinTolerance_DoesNotStop)
{
    //! [GIVEN] Playback is running with an active loop region {90, 100} ending on the playable end
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    setActiveLoopRegion(90.0, PROJECT_END);

    //! [GIVEN] Playback position is half a millisecond past the loop region end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(100.0005)));

    //! [THEN] Player is not stopped (the loop wraps around)
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(100.0005));
}

/**
 * @brief Toggle play after a run past the loop region reached the playable end restarts from the cursor
 */
TEST_F(PlaybackControllerTests, TogglePlay_WhenStopped_PastActiveLoop_OnThePlayableEnd_RestartsFromLastSeekPosition)
{
    //! [GIVEN] Playback is stopped with an active loop region {40, 60}
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    setActiveLoopRegion(40.0, 60.0);

    //! [GIVEN] The cursor is at 70s, after the loop region, and the playhead on the playable end
    const secs_t cursor = 70.0;
    m_controller->setLastPlaybackSeekTime(cursor);
    EXPECT_CALL(*m_player, playbackPosition())
    .WillRepeatedly(Return(PROJECT_END));

    //! [THEN] The playhead is moved back to the cursor and playback starts from there
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(cursor)))
    .Times(1);

    //! [WHEN] Toggle play
    togglePlayStop();
}

/**
 * @brief SPEC (issue #11477): playback is not stopped on the project end inside an inactive loop region
 * @details The loop region {90, 120} exists but looping is off; the project ends at 100.
 *          A disabled loop region still marks how far playback goes: neither a position
 *          update on the clip end nor one beyond it (the player plays silence up to the
 *          loop region end) may stop the player. Keep this behaviour: it is the expected
 *          one, not a side effect
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnProjectEnd_WithInactiveLoopPastProjectEnd_DoesNotStop)
{
    //! [GIVEN] An inactive loop region {90, 120} extends past the project end (totalTime = 100)
    setInactiveLoopRegion(90.0, 120.0);

    //! [GIVEN] Playback is running from the cursor (30) to the loop region end
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(30.0), secs_t(120.0) }));

    //! [THEN] Player is never stopped and the playhead is not moved
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position landed exactly on the project end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));
    m_playbackPositionChanged.send(PROJECT_END);

    //! [WHEN] Playback position is past the project end, inside the loop region
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(110.0)));
    m_playbackPositionChanged.send(secs_t(110.0));
}

/**
 * @brief SPEC (issue #11477): reaching an inactive loop region end past the last clip ends playback at the cursor
 * @details Playback ran from the cursor (30) through the clip end (100) to the end of
 *          the inactive loop region {90, 120}. There is nothing more to play: the player
 *          is stopped and the playhead returns to the cursor, as on the project end
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnInactiveLoopRegionEnd_PastProjectEnd_StopsAndReturnsToLastSeekPosition)
{
    //! [GIVEN] An inactive loop region {90, 120} extends past the project end (totalTime = 100)
    setInactiveLoopRegion(90.0, 120.0);

    //! [GIVEN] The cursor is at 30s and the playback region runs to the loop region end
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    const secs_t cursor = 30.0;
    changePlaybackRegion(cursor, 120.0);

    //! [GIVEN] Playback is running with that region
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { cursor, secs_t(120.0) }));

    //! [GIVEN] Playback position reached the loop region end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(120.0)));

    //! [THEN] Player is stopped and the playhead returns to the cursor
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(1);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(120.0));

    //! [THEN] The cursor is preserved
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), cursor);
}

/**
 * @brief SPEC (issue #11477): an inactive loop region inside the project does not cut playback short
 * @details The loop region {40, 60} exists but looping is off, and the project runs on
 *          to 100. A disabled loop region only extends the play range when it lies past
 *          the last clip; it never stops playback on its own end mid-project
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnInactiveLoopRegionEnd_InsideProject_DoesNotStop)
{
    //! [GIVEN] An inactive loop region {40, 60} inside the project (totalTime = 100)
    setInactiveLoopRegion(40.0, 60.0);

    //! [GIVEN] Playback is running from the cursor (30) to the project end
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(30.0), PROJECT_END }));

    //! [GIVEN] Playback position reached the loop region end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(60.0)));

    //! [THEN] Player is not stopped and the playhead is not moved
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(60.0));
}

/**
 * @brief Reaching the project end stops playback and returns the playhead to the cursor
 * @details The user placed the cursor at 30s and playback ran to the project end.
 *          The player is stopped and the playhead goes back to the cursor, as the
 *          Stop button does (issue #12171)
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnProjectEnd_StopsAndReturnsToLastSeekPosition)
{
    //! [GIVEN] The cursor is at 30s and the playback region runs to the project end
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    const secs_t cursor = 30.0;
    changePlaybackRegion(cursor, PROJECT_END);

    //! [GIVEN] Playback is running with that region
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { cursor, PROJECT_END }));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));

    //! [GIVEN] Playback position reached the project end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));

    //! [THEN] Player is stopped and the playhead returns to the cursor
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(cursor, false))
    .Times(1);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(PROJECT_END);

    //! [THEN] The cursor is preserved
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), cursor);
}

/**
 * @brief Turning looping off with the playhead inside the loop region runs on to the playable end (issue #13035)
 * @details The player's play region keeps the loop bounds once looping is off; the controller
 *          gives the running playback its own range back, so the loop region end is no end
 */
TEST_F(PlaybackControllerTests, LoopTurnedOff_WhilePlayingInsideTheLoop_RunsOnPastTheLoopEnd)
{
    //! [GIVEN] Playback runs from the cursor 30 with an active loop region {40, 60}, the playhead inside it
    letTheLoopRegionReportItsState();
    setActiveLoopRegion(40.0, 60.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    m_controller->setLastPlaybackSeekTime(30.0);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(50.0)));

    //! [THEN] The play region runs from the cursor to the playable end again
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(30.0), PROJECT_END }))
    .Times(1);

    //! [WHEN] Looping is turned off
    toggleLoop();

    //! [THEN] Reaching the loop region end does not stop playback
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(60.0)));
    m_playbackPositionChanged.send(secs_t(60.0));
}

/**
 * @brief After looping was turned off mid-play, reaching the playable end returns the playhead to the cursor
 */
TEST_F(PlaybackControllerTests, LoopTurnedOff_WhilePlayingInsideTheLoop_EndsAtThePlayableEndBackAtTheCursor)
{
    //! [GIVEN] Playback runs from the cursor 30 with an active loop region {40, 60}, and looping was turned off
    letTheLoopRegionReportItsState();
    setActiveLoopRegion(40.0, 60.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    m_controller->setLastPlaybackSeekTime(30.0);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(50.0)));
    toggleLoop();

    //! [THEN] Player is stopped and the playhead returns to the cursor
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(30.0), false))
    .Times(1);

    //! [WHEN] Playback position reached the playable end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));
    m_playbackPositionChanged.send(PROJECT_END);
}

/**
 * @brief Turning looping off with the playhead past the loop region keeps playing (issue #13035)
 * @details Before, the loop region end became the playback end at once, and the playhead past
 *          it stopped playback on the next position update
 */
TEST_F(PlaybackControllerTests, LoopTurnedOff_WhilePlayingPastTheLoop_KeepsPlaying)
{
    //! [GIVEN] Playback runs from the cursor 30 past the active loop region {40, 60}, the playhead at 70
    letTheLoopRegionReportItsState();
    setActiveLoopRegion(40.0, 60.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    m_controller->setLastPlaybackSeekTime(30.0);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(70.0)));

    //! [THEN] Playback is not stopped
    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] Looping is turned off and the next position update arrives
    toggleLoop();
    m_playbackPositionChanged.send(secs_t(70.0));
}

/**
 * @brief Turning looping off while paused gives the playback its range back for the resume
 */
TEST_F(PlaybackControllerTests, LoopTurnedOff_WhilePaused_RestoresThePlaybackRange)
{
    //! [GIVEN] Playback from the cursor 30 is paused inside the active loop region {40, 60}
    letTheLoopRegionReportItsState();
    setActiveLoopRegion(40.0, 60.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));
    m_controller->setLastPlaybackSeekTime(30.0);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(50.0)));

    //! [THEN] The play region runs from the cursor to the playable end again
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(30.0), PROJECT_END }))
    .Times(1);

    //! [WHEN] Looping is turned off
    toggleLoop();
}

/**
 * @brief Turning looping off while playing a selection keeps the selection as the playback end
 * @details With looping on, the selection plays as a one-shot range and the play region is the
 *          loop region; once looping is off, the selection must bound the playback, not the loop
 */
TEST_F(PlaybackControllerTests, LoopTurnedOff_WhilePlayingASelection_KeepsTheSelectionEnd)
{
    //! [GIVEN] The selection {10, 20} is being played with the active loop region {40, 60}
    letTheLoopRegionReportItsState();
    setActiveLoopRegion(40.0, 60.0);
    startPlayingSelection(10.0, 20.0);

    //! [THEN] The selection is the play region again
    EXPECT_CALL(*m_player, setPlaybackRegion(PlaybackRegion { secs_t(10.0), secs_t(20.0) }))
    .Times(1);

    //! [WHEN] Looping is turned off
    toggleLoop();

    //! [THEN] Reaching the selection end stops playback there
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(20.0)));
    m_playbackPositionChanged.send(secs_t(20.0));
}

/**
 * @brief A seek past a selection whose playback started with looping on restarts from there, even once looping is off
 * @details With looping on, the selection plays as a one-shot range (Au3Player::playRange), whose
 *          stream cannot run past the selection end: its policy (au3's PlaybackPolicy) clamps a seek
 *          to the range and ends there.
 *          Turning looping off does not replace that stream, so a seek past the selection must
 *          restart playback from the seek time, as while looping is on, not seek in-stream.
 *          Review comment on PR #12755: discussion_r4910550174
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_StartedWithActiveLoop_ThenLoopTurnedOff_PastTheSelectionEnd_RestartsFromThere)
{
    //! [GIVEN] The selection {10, 20} is being played as a one-shot range, with the active loop region {40, 60}
    letTheLoopRegionReportItsState();
    setActiveLoopRegion(40.0, 60.0);
    EXPECT_CALL(*m_player, playRange(PlaybackRegion { secs_t(10.0), secs_t(20.0) }))
    .Times(1);
    startPlayingSelection(10.0, 20.0);

    //! [GIVEN] Looping is turned off while it plays
    toggleLoop();
    ASSERT_FALSE(m_player->isLoopRegionActive());

    //! [THEN] The one-shot stream is not seeked in-stream: it would land on the selection end and stop
    EXPECT_CALL(*m_player, seek(secs_t(30.0), true))
    .Times(0);

    //! [THEN] Playback is restarted from the seek time
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(30.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(30.0)))
    .Times(1);

    //! [WHEN] Seek past the selection end, continuing playback
    seek(30.0, true);
}

/**
 * @brief Turning looping off while stopped leaves the play region alone
 */
TEST_F(PlaybackControllerTests, LoopTurnedOff_WhileStopped_LeavesThePlayRegionAlone)
{
    //! [GIVEN] Playback is stopped with an active loop region {40, 60}
    letTheLoopRegionReportItsState();
    setActiveLoopRegion(40.0, 60.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [THEN] The play region is not touched
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);

    //! [WHEN] Looping is turned off
    toggleLoop();
}

/**
 * @brief Turning looping on while playing leaves the play region alone: the loop region is the play region
 */
TEST_F(PlaybackControllerTests, LoopTurnedOn_WhilePlaying_LeavesThePlayRegionAlone)
{
    //! [GIVEN] Playback runs from the cursor with an inactive loop region {40, 60}
    letTheLoopRegionReportItsState();
    setInactiveLoopRegion(40.0, 60.0);
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] Looping is turned on and the play region is not touched
    EXPECT_CALL(*m_player, setLoopRegionActive(true))
    .Times(1);
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);

    //! [WHEN] Looping is turned on
    toggleLoop();
}

/**
 * @brief Reaching the end of a played selection stops playback and leaves the playhead there
 * @details Unlike the project end, the end of a played selection/region mid-project
 *          keeps the playhead where playback stopped, so the next play continues
 *          from there (see TogglePlay_WhenStopped_OnTheEndOfPlaybackRegion)
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnSelectionEnd_StopsAndStaysThere)
{
    //! [GIVEN] Playback is running with the played selection {10, 20} as region
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));
    ON_CALL(*m_player, playbackRegion())
    .WillByDefault(Return(PlaybackRegion { secs_t(10.0), secs_t(20.0) }));
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(false));

    //! [GIVEN] Playback position reached the selection end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] Player is stopped without moving the playhead
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(20.0));
}

/**
 * @brief SPEC (PR #12755): reaching the selection end after a seek inside the played selection stops and stays there
 * @details The seek did not end the selection playback: the selection end still ends it, the
 *          playhead stays there and the cursor is the seek time
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnTheSelectionEnd_AfterASeekInside_StopsAndStaysThere)
{
    //! [GIVEN] The selection {10, 20} is being played, and the user seeked inside it
    startPlayingSelection(10.0, 20.0);
    seek(15.0, true);

    //! [GIVEN] Playback position reached the selection end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] Player is stopped without moving the playhead
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(20.0));

    //! [THEN] The cursor is the seek time
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(15.0));
}

/**
 * @brief SPEC (PR #12755): seeked past the played selection and back inside, its end ends playback again
 * @details The selection bounds its playback until it stops, however many seeks in between:
 *          past the end playback runs on to the playable end, back inside it stops at the
 *          selection end again
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnTheSelectionEnd_AfterASeekPastItsEndAndBack_StopsAndStaysThere)
{
    //! [GIVEN] The selection {10, 20} is being played, and the user seeked past it, then back inside
    startPlayingSelection(10.0, 20.0);
    seek(30.0, true);
    seek(15.0, true);

    //! [GIVEN] Playback position reached the selection end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] Player is stopped without moving the playhead
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(20.0));
}

/**
 * @brief Past a played selection by a seek, reaching the playable end stops and returns to the cursor
 * @details The run past the selection ends like any run to the playable end: the playhead
 *          returns to the cursor, which the seek placed past the selection
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_PastThePlayedSelection_OnThePlayableEnd_StopsAndReturnsToTheCursor)
{
    //! [GIVEN] The selection {10, 20} is being played, and the user seeked past it
    startPlayingSelection(10.0, 20.0);
    seek(30.0, true);

    //! [GIVEN] Playback position reached the playable end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));

    //! [THEN] Player is stopped and the playhead returns to the cursor
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(30.0), false))
    .Times(1);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(PROJECT_END);
}

/**
 * @brief A seek beyond the playable end while playing a selection stops and parks the playhead there
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_BeyondThePlayableEnd_StopsAndMovesThePlayhead)
{
    //! [GIVEN] The selection {10, 20} is being played (no loop region)
    startPlayingSelection(10.0, 20.0);

    //! [THEN] Playback is stopped and the playhead moved; nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(150.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek beyond the playable end
    seek(150.0, true);
}

/**
 * @brief A played selection reaching past the playable end is not stopped at the playable end
 * @details Play-selection plays the selection to its end even past the last clip (a normal play
 *          still stops at the playable end). The selection {90, 120} reaches past the playable
 *          end (100): reaching 100 does not stop playback
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnThePlayableEnd_WhilePlayingASelectionReachingPastIt_DoesNotStop)
{
    //! [GIVEN] The selection {90, 120}, reaching past the playable end (100), is being played
    startPlayingSelection(90.0, 120.0);

    //! [GIVEN] Playback position reached the playable end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));

    //! [THEN] Playback goes on
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(PROJECT_END);
}

/**
 * @brief The end of a played selection past the playable end stops playback, the playhead staying there
 * @details The selection {90, 120} reaches past the playable end (100). Its end ends the
 *          playback like any selection end: the playhead stays there, it does not return to
 *          the cursor as it does at the playable end
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnTheSelectionEnd_PastThePlayableEnd_StopsAndStaysThere)
{
    //! [GIVEN] The selection {90, 120}, reaching past the playable end (100), is being played
    startPlayingSelection(90.0, 120.0);

    //! [GIVEN] Playback position reached the selection end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(secs_t(120.0)));

    //! [THEN] Player is stopped without moving the playhead
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(secs_t(120.0));
}

/**
 * @brief A played selection ending exactly on the playable end stops there, the playhead staying there
 * @details The selection end wins over the playable end: play-selection ends like any selection,
 *          with the playhead at the selection end, instead of returning to the cursor
 */
TEST_F(PlaybackControllerTests, PlaybackPosition_OnTheSelectionEnd_OnThePlayableEnd_StopsAndStaysThere)
{
    //! [GIVEN] The selection {10, 100}, ending on the playable end, is being played
    startPlayingSelection(10.0, PROJECT_END);

    //! [GIVEN] Playback position reached the selection end
    ON_CALL(*m_player, playbackPosition())
    .WillByDefault(Return(PROJECT_END));

    //! [THEN] Player is stopped without moving the playhead
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);

    //! [WHEN] Playback position changed
    m_playbackPositionChanged.send(PROJECT_END);
}

/**
 * @brief A seek inside a played selection, past the playable end, continues playback from there
 * @details The selection {90, 120} reaches past the playable end (100): a ruler click at 110 is
 *          within the played selection, so playback continues in-stream from there, up to the
 *          selection end
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_InsideTheSelectionPastThePlayableEnd_SeeksInStream)
{
    //! [GIVEN] The selection {90, 120}, reaching past the playable end (100), is being played
    startPlayingSelection(90.0, 120.0);

    //! [THEN] The stream is seeked, nothing is stopped or restarted
    EXPECT_CALL(*m_player, seek(secs_t(110.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek inside the selection, past the playable end
    seek(110.0, true);
}

/**
 * @brief Play selection plays a selection lying entirely past the playable end
 * @details The selection {110, 120} lies past the last clip (100). Play-selection plays it to
 *          its end like any selection (silence), instead of refusing a start past the playable end
 */
TEST_F(PlaybackControllerTests, PlaySelection_EntirelyPastThePlayableEnd_PlaysIt)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] There is a selection from 110 to 120 secs, past the playable end (100)
    PlaybackRegion selectionRegion = { secs_t(110.0), secs_t(120.0) };
    setTimeSelection(selectionRegion.start, selectionRegion.end);

    //! [THEN] The playback region is the selection and the player starts playing
    EXPECT_CALL(*m_player, setPlaybackRegion(selectionRegion))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(1);

    //! [WHEN] Play selection
    playSelection();
}

/**
 * @brief A seek beyond the end of a played selection reaching past the playable end stops and parks the playhead
 * @details Beyond the selection end there is nothing to play: the seek is handled like one beyond
 *          the playable end
 */
TEST_F(PlaybackControllerTests, Seek_WhilePlayingSelection_BeyondTheSelectionEndPastThePlayableEnd_StopsAndMovesThePlayhead)
{
    //! [GIVEN] The selection {90, 120}, reaching past the playable end (100), is being played
    startPlayingSelection(90.0, 120.0);

    //! [THEN] Playback is stopped and the playhead moved; nothing plays
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(130.0), true))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Seek beyond the selection end
    seek(130.0, true);
}

/**
 * @brief Play selection plays exactly the selected time range
 * @details User triggered the "play-selection" action with a selection of 10-20 secs
 *          Playback region should be the selection, so playback starts at 10s
 *          and stops at 20s (via the end-of-region check)
 */
TEST_F(PlaybackControllerTests, PlaySelection_WithSelection)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] There is selection from 10 to 20 secs
    PlaybackRegion selectionRegion = { secs_t(10.0), secs_t(20.0) };
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, dataSelectedStartTime())
    .WillByDefault(Return(selectionRegion.start));
    ON_CALL(*m_selectionController, dataSelectedEndTime())
    .WillByDefault(Return(selectionRegion.end));

    //! [THEN] The playback region is the selection
    EXPECT_CALL(*m_player, setPlaybackRegion(selectionRegion))
    .Times(1);

    //! [THEN] Player should start playing
    EXPECT_CALL(*m_player, play(_))
    .Times(1);

    //! [WHEN] Play selection
    playSelection();

    //! [THEN] The playback cursor is at the selection start
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), selectionRegion.start);
}

/**
 * @brief Play selection with an active loop region plays the selection, not the loop
 * @details The play region cannot be updated while a loop region is active, so the
 *          selection must be played as an explicit range (issue #9393)
 */
TEST_F(PlaybackControllerTests, PlaySelection_WithActiveLoop_PlaysSelectionRange)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] A loop region is active
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(true));

    //! [GIVEN] There is selection from 5 to 7 secs
    PlaybackRegion selectionRegion = { secs_t(5.0), secs_t(7.0) };
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, dataSelectedStartTime())
    .WillByDefault(Return(selectionRegion.start));
    ON_CALL(*m_selectionController, dataSelectedEndTime())
    .WillByDefault(Return(selectionRegion.end));

    //! [THEN] The selection is played as an explicit range, not via the play region
    EXPECT_CALL(*m_player, playRange(selectionRegion))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Play selection
    playSelection();
}

/**
 * @brief Play selection while playing with an active loop restarts with the selection range
 * @details Active playback is stopped first, then the selection is played as an
 *          explicit range because the loop region blocks play region updates
 */
TEST_F(PlaybackControllerTests, PlaySelection_WhilePlaying_WithActiveLoop_Restarts)
{
    //! [GIVEN] Playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [GIVEN] A loop region is active
    ON_CALL(*m_player, isLoopRegionActive())
    .WillByDefault(Return(true));

    //! [GIVEN] There is selection from 5 to 7 secs
    PlaybackRegion selectionRegion = { secs_t(5.0), secs_t(7.0) };
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, dataSelectedStartTime())
    .WillByDefault(Return(selectionRegion.start));
    ON_CALL(*m_selectionController, dataSelectedEndTime())
    .WillByDefault(Return(selectionRegion.end));

    //! [THEN] Player is stopped, then the selection is played as an explicit range
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, playRange(selectionRegion))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Play selection
    playSelection();
}

/**
 * @brief Play selection does nothing without a time selection
 */
TEST_F(PlaybackControllerTests, PlaySelection_WithoutSelection_DoesNothing)
{
    //! [GIVEN] Playback is stopped
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [GIVEN] No time selection
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(true));

    //! [THEN] Nothing happens
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Play selection
    playSelection();
}

/**
 * @brief Play selection without a selection stops active playback
 */
TEST_F(PlaybackControllerTests, PlaySelection_WhilePlaying_NoSelection_Stops)
{
    //! [GIVEN] Playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [GIVEN] No time selection
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(true));

    //! [THEN] Player is stopped and not restarted
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Play selection
    playSelection();
}

/**
 * @brief Play selection does nothing while recording
 */
TEST_F(PlaybackControllerTests, PlaySelection_WhileRecording_DoesNothing)
{
    //! [GIVEN] Recording is in progress
    EXPECT_CALL(*m_recordController, isRecording())
    .WillRepeatedly(Return(true));

    //! [GIVEN] There is selection from 10 to 20 secs
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, dataSelectedStartTime())
    .WillByDefault(Return(secs_t(10.0)));
    ON_CALL(*m_selectionController, dataSelectedEndTime())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] Nothing happens
    EXPECT_CALL(*m_player, setPlaybackRegion(_))
    .Times(0);
    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    //! [WHEN] Play selection
    playSelection();
}

/**
 * @brief Play selection while playing restarts playback from the selection
 */
TEST_F(PlaybackControllerTests, PlaySelection_WhilePlaying_Restarts)
{
    //! [GIVEN] Playback is running
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [GIVEN] There is selection from 10 to 20 secs
    ON_CALL(*m_selectionController, timeSelectionIsEmpty())
    .WillByDefault(Return(false));
    ON_CALL(*m_selectionController, dataSelectedStartTime())
    .WillByDefault(Return(secs_t(10.0)));
    ON_CALL(*m_selectionController, dataSelectedEndTime())
    .WillByDefault(Return(secs_t(20.0)));

    //! [THEN] Player is stopped, then restarted
    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(1);

    //! [WHEN] Play selection
    playSelection();

    //! [THEN] The playback cursor is at the selection start
    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(10.0));
}

TEST_F(PlaybackControllerTests, PlayFromStart_WhenStopped_PlaysFromZero)
{
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    seek(30.0);

    EXPECT_CALL(*m_player, seek(secs_t(0.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, play(std::optional<muse::secs_t>(secs_t(0.0))))
    .Times(1);

    playFromStart();

    EXPECT_EQ(m_controller->lastPlaybackSeekTime(), secs_t(0.0));
}

TEST_F(PlaybackControllerTests, PlayFromStart_WhilePlaying_Restarts)
{
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    EXPECT_CALL(*m_player, stop())
    .Times(1);
    EXPECT_CALL(*m_player, seek(secs_t(0.0), false))
    .Times(1);
    EXPECT_CALL(*m_player, play(_))
    .Times(1);

    playFromStart();
}

TEST_F(PlaybackControllerTests, PlayFromStart_WhileRecording_DoesNothing)
{
    EXPECT_CALL(*m_recordController, isRecording())
    .WillRepeatedly(Return(true));

    EXPECT_CALL(*m_player, seek(_, _))
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    playFromStart();
}

TEST_F(PlaybackControllerTests, SuspendPlayback_RestoresAtInterruptedPosition)
{
    PlaybackStatus status = PlaybackStatus::Running;
    ON_CALL(*m_player, playbackStatus()).WillByDefault([&status]() { return status; });
    ON_CALL(*m_player, playbackPosition()).WillByDefault(Return(secs_t(30.0)));

    EXPECT_CALL(*m_player, stop()).WillOnce([&status]() { status = PlaybackStatus::Stopped; });
    auto restoreStream = suspend(audio::AudioStreamKind::Playback);

    ASSERT_TRUE(restoreStream);
    EXPECT_EQ(status, PlaybackStatus::Stopped);
    EXPECT_CALL(*m_player, play(std::optional<secs_t>(secs_t(30.0))))
    .WillOnce([&status](std::optional<secs_t>) { status = PlaybackStatus::Running; });
    EXPECT_TRUE(restoreStream());
    EXPECT_EQ(status, PlaybackStatus::Running);
}

TEST_F(PlaybackControllerTests, SuspendRunningPlayback_TransportStateTakesPrecedenceOverPhysicalKind)
{
    PlaybackStatus status = PlaybackStatus::Running;
    ON_CALL(*m_player, playbackStatus()).WillByDefault([&status]() { return status; });
    ON_CALL(*m_player, playbackPosition()).WillByDefault(Return(secs_t(30.0)));

    EXPECT_CALL(*m_player, stop()).WillOnce([&status]() { status = PlaybackStatus::Stopped; });
    EXPECT_CALL(*m_record, stop()).Times(0);
    auto restoreStream = suspend(audio::AudioStreamKind::Recording);

    ASSERT_TRUE(restoreStream);
    EXPECT_CALL(*m_player, play(std::optional<secs_t>(secs_t(30.0))))
    .WillOnce([&status](std::optional<secs_t>) { status = PlaybackStatus::Running; });
    EXPECT_TRUE(restoreStream());
    EXPECT_EQ(status, PlaybackStatus::Running);
}

TEST_F(PlaybackControllerTests, SuspendPausedPlayback_NextPlayUsesDurablePausePosition)
{
    PlaybackStatus status = PlaybackStatus::Paused;
    ON_CALL(*m_player, playbackStatus()).WillByDefault([&status]() { return status; });
    ON_CALL(*m_player, playbackPosition()).WillByDefault(Return(secs_t(30.0)));

    EXPECT_CALL(*m_player, stop()).WillOnce([&status]() { status = PlaybackStatus::Stopped; });
    auto restoreStream = suspend(audio::AudioStreamKind::Playback);

    ASSERT_TRUE(restoreStream);
    EXPECT_TRUE(restoreStream());
    //! The resume path no longer consults the selection: any explicit
    //! reposition since the teardown clears the pending position instead.
    EXPECT_CALL(*m_selectionController, timeSelectionIsEmpty()).Times(0);
    EXPECT_CALL(*m_player, play(std::optional<secs_t>(secs_t(30.0)))).Times(1);

    playFromCurrentState();
}

TEST_F(PlaybackControllerTests, SuspendRecording_UsesPhysicalBackstopWhenControllerStateLags)
{
    const audio::AudioStreamDescriptor recordingStream { audio::AudioStreamKind::Recording, nullptr, 44100.0 };
    EXPECT_CALL(*m_recordController, isRecording()).WillRepeatedly(Return(false));
    EXPECT_CALL(*m_record, stop()).WillOnce(Return(muse::make_ok()));
    EXPECT_CALL(*m_audioEngine, currentStream())
    .WillOnce(Return(recordingStream))
    .WillOnce(Return(std::nullopt));
    EXPECT_CALL(*m_audioEngine, stopTransport()).Times(1);
    EXPECT_CALL(*m_record, start()).Times(0);

    auto restoreStream = suspend(audio::AudioStreamKind::Recording);

    ASSERT_TRUE(restoreStream);
    EXPECT_TRUE(restoreStream());
}

TEST_F(PlaybackControllerTests, SuspendRecording_FailsWhenTheStreamCannotBeStopped)
{
    EXPECT_CALL(*m_record, stop()).WillOnce(Return(muse::make_ret(muse::Ret::Code::UnknownError)));
    EXPECT_CALL(*m_audioEngine, currentStream()).Times(0);

    EXPECT_FALSE(suspend(audio::AudioStreamKind::Recording));
}

TEST_F(PlaybackControllerTests, SuspendRecording_FailsClosedWhenPhysicalBackstopDoesNotStopStream)
{
    const audio::AudioStreamDescriptor recordingStream { audio::AudioStreamKind::Recording, nullptr, 44100.0 };
    EXPECT_CALL(*m_record, stop()).WillOnce(Return(muse::make_ok()));
    EXPECT_CALL(*m_audioEngine, currentStream()).WillRepeatedly(Return(recordingStream));
    EXPECT_CALL(*m_audioEngine, stopTransport()).Times(1);

    EXPECT_FALSE(suspend(audio::AudioStreamKind::Recording));
}

TEST_F(PlaybackControllerTests, SuspendPlaybackStopsTransportDuringTeardown)
{
    const audio::AudioStreamDescriptor playbackStream { audio::AudioStreamKind::Playback, nullptr, 44100.0 };
    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));
    EXPECT_CALL(*m_audioEngine, currentStream())
    .WillOnce(Return(playbackStream))
    .WillOnce(Return(std::nullopt));
    EXPECT_CALL(*m_audioEngine, stopTransport()).Times(1);

    EXPECT_NE(suspend(audio::AudioStreamKind::Playback), nullptr);
}

TEST_F(PlaybackControllerTests, SuspendMonitoring_RestoresTheOwningProject)
{
    static int dummyProject;
    ON_CALL(*m_currentProject, au3ProjectPtr())
    .WillByDefault(Return(reinterpret_cast<uintptr_t>(&dummyProject)));
    ON_CALL(*m_audioEngine, isMonitoring()).WillByDefault(Return(true));
    ON_CALL(*m_audioDriverController, inputDevices())
    .WillByDefault(Return(std::vector<std::string> { "Built-in microphone" }));
    ON_CALL(*m_audioDriverController, inputChannelsAvailable())
    .WillByDefault(Return(2));

    EXPECT_CALL(*m_audioEngine, stopMonitoring()).Times(1);
    auto restoreStream = suspend(audio::AudioStreamKind::Monitoring);

    ASSERT_TRUE(restoreStream);
    EXPECT_CALL(*m_audioEngine, startMonitoring(_)).Times(1);
    EXPECT_TRUE(restoreStream());
}

TEST_F(PlaybackControllerTests, SuspendMonitoring_WithoutRecordDevice_DoesNotRestartMonitoring)
{
    static int dummyProject;
    ON_CALL(*m_currentProject, au3ProjectPtr())
    .WillByDefault(Return(reinterpret_cast<uintptr_t>(&dummyProject)));
    ON_CALL(*m_audioEngine, isMonitoring()).WillByDefault(Return(true));
    ON_CALL(*m_audioDriverController, inputDevices())
    .WillByDefault(Return(std::vector<std::string> {}));

    EXPECT_CALL(*m_audioEngine, stopMonitoring()).Times(1);
    auto restoreStream = suspend(audio::AudioStreamKind::Monitoring);

    ASSERT_TRUE(restoreStream);
    EXPECT_CALL(*m_audioEngine, startMonitoring(_)).Times(0);
    EXPECT_TRUE(restoreStream());
}

TEST_F(PlaybackControllerTests, ChangeAudioApi_SubmitsACompleteTypedChange)
{
    ON_CALL(*m_audioDriverController, apis())
    .WillByDefault(Return(std::vector<std::string> { "Core Audio", "JACK" }));

    audio::AudioConfigurationChange captured;
    EXPECT_CALL(*m_audioDriverController, apply(muse::modularity::globalCtx(), _))
    .WillOnce([&captured](const muse::modularity::ContextPtr&, const audio::AudioConfigurationChange& change) {
        captured = change;
        return audio::ApplyResult { audio::ApplyStatus::Applied };
    });

    changeAudioApi(1);

    ASSERT_TRUE(captured.api.has_value());
    EXPECT_EQ(*captured.api, "JACK");
    EXPECT_FALSE(captured.outputDevice.has_value());
    EXPECT_FALSE(captured.inputDevice.has_value());
}

TEST_F(PlaybackControllerTests, ChangeInputDevice_RejectedChangeReportsError)
{
    ON_CALL(*m_audioDriverController, inputDevices())
    .WillByDefault(Return(std::vector<std::string> { "Built-in microphone", "USB microphone" }));

    EXPECT_CALL(*m_audioDriverController, apply(muse::modularity::globalCtx(), _))
    .WillOnce(Return(audio::ApplyResult { audio::ApplyStatus::OwnerUnavailable }));
    EXPECT_CALL(*m_interactive, error(_, _, _, _, _, _))
    .WillOnce(Return(muse::async::make_promise<muse::IInteractive::Result>(
                         [](const auto& resolve) { return resolve(muse::IInteractive::Result {}); },
                         muse::async::PromiseType::AsyncByBody)));

    changeInputDevice(1);
}

TEST_F(PlaybackControllerTests, RescanAudioDevices_DelegatesToGlobalController)
{
    EXPECT_CALL(*m_audioDriverController, rescan())
    .WillOnce(Return(audio::ApplyResult { audio::ApplyStatus::Applied }));

    rescanAudioDevices();
}

TEST_F(PlaybackControllerTests, Stop_WhenRecording_StopsTheRecorder)
{
    //! [GIVEN] Recording is running
    setRecording(true);

    //! [THEN] The recorder is stopped, not the player
    EXPECT_CALL(*m_commandDispatcher, dispatch(::testing::Field(&muse::rcommand::Request::command, record::RECORD_STOP_COMMAND), _))
    .Times(1);

    EXPECT_CALL(*m_player, stop())
    .Times(0);

    //! [WHEN] User presses the Stop button
    stop();
}

TEST_F(PlaybackControllerTests, TogglePlayStop_WhenRecording_StopsTheRecorder)
{
    setRecording(true);

    EXPECT_CALL(*m_commandDispatcher, dispatch(::testing::Field(&muse::rcommand::Request::command, record::RECORD_STOP_COMMAND), _))
    .Times(1);

    EXPECT_CALL(*m_player, stop())
    .Times(0);
    EXPECT_CALL(*m_player, play(_))
    .Times(0);

    togglePlayStop();
}

TEST_F(PlaybackControllerTests, TogglePlayPause_WhenRecording_PausesTheRecorder)
{
    //! [GIVEN] Recording is running (not in lead-in)
    setRecording(true, false /* isLeadIn */);

    //! [THEN] The recorder is paused, not the player
    EXPECT_CALL(*m_commandDispatcher, dispatch(::testing::Field(&muse::rcommand::Request::command, record::RECORD_PAUSE_COMMAND), _))
    .Times(1);

    EXPECT_CALL(*m_player, pause())
    .Times(0);

    //! [WHEN] User presses the Play/Pause button
    togglePlayPause();
}

TEST_F(PlaybackControllerTests, TogglePlayPause_DuringLeadIn_PausesThePlayback)
{
    //! [GIVEN] The record lead-in pre-roll is playing back. The audio is driven by the
    //! record stream, not the player, so the player status is not Running.
    setRecording(true, true /* isLeadIn */);

    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Stopped));

    //! [THEN] The shared stream is paused, the recorder is not touched
    EXPECT_CALL(*m_player, pause())
    .Times(1);

    EXPECT_CALL(*m_commandDispatcher, dispatch(::testing::Field(&muse::rcommand::Request::command, record::RECORD_PAUSE_COMMAND), _))
    .Times(0);

    //! [WHEN] User presses the Play/Pause button during lead-in
    togglePlayPause();
}

TEST_F(PlaybackControllerTests, TogglePlayPause_DuringLeadInWhenPaused_ResumesThePlayback)
{
    //! [GIVEN] The lead-in pre-roll has been paused (player status is Paused, but the
    //! recorder is still in lead-in)
    setRecording(true, true /* isLeadIn */);

    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Paused));

    //! [THEN] The shared stream resumes, the recorder is not touched
    EXPECT_CALL(*m_player, resume())
    .Times(1);

    EXPECT_CALL(*m_commandDispatcher, dispatch(::testing::Field(&muse::rcommand::Request::command, record::RECORD_PAUSE_COMMAND), _))
    .Times(0);

    //! [WHEN] User presses the Play/Pause button to resume the lead-in
    togglePlayPause();
}

TEST_F(PlaybackControllerTests, IsPlaying_WhileRecording_ReportsFalse)
{
    //! [GIVEN] Recording is running while the player is left "running" (e.g. after
    //! resuming a lead-in through the shared stream)
    setRecording(true);

    ON_CALL(*m_player, playbackStatus())
    .WillByDefault(Return(PlaybackStatus::Running));

    //! [THEN] The controller reports not-playing, matching the normal record path where
    //! the player stays stopped (so the record button etc. are not treated as playback)
    EXPECT_FALSE(m_controller->isPlaying());
}

TEST_F(PlaybackControllerTests, StepPlaybackSpeed_FromBetweenPresets_GoesToTheNextPreset)
{
    //! [GIVEN] A speed that is not one of the presets
    ON_CALL(*m_playbackConfiguration, playbackSpeed()).WillByDefault(Return(0.8));

    //! [THEN] The speed goes to the presets around it
    EXPECT_CALL(*m_playbackConfiguration, setPlaybackSpeed(1.0)).Times(1);
    EXPECT_CALL(*m_playbackConfiguration, setPlaybackSpeed(0.75)).Times(1);

    //! [WHEN] Stepping the speed up and down
    stepPlaybackSpeed(true);
    stepPlaybackSpeed(false);
}

TEST_F(PlaybackControllerTests, StepPlaybackSpeed_AtTheLastPreset_KeepsTheSpeed)
{
    //! [THEN] The speed is not set
    EXPECT_CALL(*m_playbackConfiguration, setPlaybackSpeed(_)).Times(0);

    //! [WHEN] Stepping past the fastest and the slowest preset
    ON_CALL(*m_playbackConfiguration, playbackSpeed()).WillByDefault(Return(PLAYBACK_SPEED_PRESETS.back()));
    stepPlaybackSpeed(true);

    ON_CALL(*m_playbackConfiguration, playbackSpeed()).WillByDefault(Return(PLAYBACK_SPEED_PRESETS.front()));
    stepPlaybackSpeed(false);
}

TEST_F(PlaybackControllerTests, ToggleNormalPlaybackSpeed_SwitchesBetweenNormalAndTheLastAlteredSpeed)
{
    ON_CALL(*m_playbackConfiguration, lastAlteredPlaybackSpeed()).WillByDefault(Return(2.0));

    //! [GIVEN] Playback at an altered speed
    ON_CALL(*m_playbackConfiguration, playbackSpeed()).WillByDefault(Return(2.0));

    //! [THEN] Toggling goes to the normal speed
    EXPECT_CALL(*m_playbackConfiguration, setPlaybackSpeed(NORMAL_PLAYBACK_SPEED)).Times(1);
    toggleNormalPlaybackSpeed();

    //! [GIVEN] Playback at the normal speed
    ON_CALL(*m_playbackConfiguration, playbackSpeed()).WillByDefault(Return(NORMAL_PLAYBACK_SPEED));

    //! [THEN] Toggling goes back to the altered speed
    EXPECT_CALL(*m_playbackConfiguration, setPlaybackSpeed(2.0)).Times(1);
    toggleNormalPlaybackSpeed();
}
}
