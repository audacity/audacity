/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "au3audio/tests/mocks/audioenginemock.h"
#include "audio/tests/mocks/audiometersmock.h"
#include "context/tests/mocks/globalcontextmock.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "project/tests/testtools.h"
#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"

#include "au3wrap/au3types.h"
#include "au3wrap/internal/au3project.h"
#include "au3wrap/tests/tracktemplatefactory.h"

#include "au3-time-frequency-selection/ViewInfo.h"

#include "../internal/au3/au3player.h"

#include <cmath>

using ::testing::_;
using ::testing::DoubleNear;
using ::testing::NiceMock;
using ::testing::Return;

namespace au::playback {
constexpr double SAMPLE_RATE = 44100.0;
constexpr double TRACK_DURATION = 0.5;
constexpr double TIME_TOLERANCE = 1e-3;

class Au3PlayerTests : public ::testing::Test, public muse::async::Asyncable
{
public:
    void SetUp() override
    {
        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_selectionController = std::make_shared<NiceMock<trackedit::SelectionControllerMock> >();
        m_audioEngine = std::make_shared<NiceMock<audio::AudioEngineMock> >();
        m_currentProject = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        m_trackeditProject = std::make_shared<NiceMock<trackedit::TrackeditProjectMock> >();

        //! NOTE: Au3Player subscribes to the global context in its constructor,
        //! so the mocks must be resolvable from the IoC before construction.
        //! Context-scoped interfaces live in a per-context IoC, global ones in the global IoC.
        m_ctx = std::make_shared<muse::modularity::Context>(301);
        muse::modularity::ioc(m_ctx)->registerExport<context::IGlobalContext>("utests", m_globalContext);
        muse::modularity::ioc(m_ctx)->registerExport<trackedit::ISelectionController>("utests", m_selectionController);
        muse::modularity::ioc(m_ctx)->registerExport<audio::IAudioMeters>("utests", std::make_shared<NiceMock<audio::AudioMetersMock> >());
        muse::modularity::globalIoc()->registerExport<audio::IAudioEngine>("utests", m_audioEngine);

        ON_CALL(*m_globalContext, currentProject())
        .WillByDefault(Return(m_currentProject));
        ON_CALL(*m_globalContext, currentTrackeditProject())
        .WillByDefault(Return(m_trackeditProject));

        //! NOTE: a real, headless au3 project provides ViewInfo (loop region),
        //! the track list and the audio IO token storage
        m_projectAccessor = std::make_shared<au3::Au3ProjectAccessor>(muse::modularity::globalCtx());

        const std::string source
            = (muse::String::fromUtf8(playback_tests_DATA_ROOT) + "/../../trackedit/tests/data/empty.aup4").toStdString();
        m_workingProjectPath = (muse::String::fromUtf8(playback_tests_DATA_ROOT) + "/au3player_working.aup4").toStdString();
        testtools::removeProjectIfExists(m_workingProjectPath);
        ASSERT_TRUE(testtools::copyFile(source, m_workingProjectPath));

        constexpr auto discardAutosave = false;
        muse::Ret ret = m_projectAccessor->load(muse::io::path_t(m_workingProjectPath), discardAutosave);
        ASSERT_TRUE(ret);

        ON_CALL(*m_currentProject, au3ProjectPtr())
        .WillByDefault(Return(m_projectAccessor->au3ProjectPtr()));

        m_player = std::make_shared<Au3Player>(m_ctx);

        //! [GIVEN] The project has one track with audio
        au3::TrackTemplateFactory factory(projectRef(), SAMPLE_RATE);
        factory.addTrackFromTemplate("track", {
                { 0.0, { { TRACK_DURATION, au3::TrackTemplateFactory::createNoise } } }
            });

        //! [GIVEN] The audio engine is idle and startable by default
        ON_CALL(*m_audioEngine, isBusy())
        .WillByDefault(Return(false));
        ON_CALL(*m_audioEngine, canStopTransport(_))
        .WillByDefault(Return(true));
        ON_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
        .WillByDefault(Return(1));
    }

    void TearDown() override
    {
        m_player.reset();

        au3::Au3TrackList::Get(projectRef()).Clear();
        m_projectAccessor->clearSavedState();
        m_projectAccessor->close();
        m_projectAccessor.reset();
        testtools::removeProjectIfExists(m_workingProjectPath);

        muse::modularity::globalIoc()->unregister<audio::IAudioEngine>("utests");
        muse::modularity::removeIoC(m_ctx);
    }

    au3::Au3Project& projectRef() const
    {
        return *reinterpret_cast<au3::Au3Project*>(m_projectAccessor->au3ProjectPtr());
    }

    //! NOTE: the loop region is au3's ViewInfo::loopRegion in its active state
    void setLoopRegion(double start, double end)
    {
        auto& loopRegion = ViewInfo::Get(projectRef()).loopRegion;
        loopRegion.SetAllTimes(start, end);
        loopRegion.SetActive(true);
    }

    muse::modularity::ContextPtr m_ctx;
    std::shared_ptr<NiceMock<context::GlobalContextMock> > m_globalContext;
    std::shared_ptr<NiceMock<trackedit::SelectionControllerMock> > m_selectionController;
    std::shared_ptr<NiceMock<audio::AudioEngineMock> > m_audioEngine;
    std::shared_ptr<NiceMock<project::AudacityProjectMock> > m_currentProject;
    std::shared_ptr<NiceMock<trackedit::TrackeditProjectMock> > m_trackeditProject;

    std::shared_ptr<au3::Au3ProjectAccessor> m_projectAccessor;
    std::string m_workingProjectPath;

    std::shared_ptr<Au3Player> m_player;
};

/**
 * @brief Play with an active loop region streams from the playback position to the playable end
 * @details The mapper given to the engine loops the loop region
 */
TEST_F(Au3PlayerTests, Play_WithActiveLoopRegion_StreamsFromThePlaybackPositionToThePlayableEnd)
{
    //! [GIVEN] An active loop region inside the track
    setLoopRegion(0.1, 0.2);

    //! [THEN] The transport runs from the playback position to the track end
    EXPECT_CALL(*m_audioEngine, startTransport(_,
                                               DoubleNear(0.0, TIME_TOLERANCE),
                                               DoubleNear(TRACK_DURATION, TIME_TOLERANCE),
                                               DoubleNear(TRACK_DURATION, TIME_TOLERANCE), _, _))
    .WillOnce(Return(1));

    //! [WHEN] Play
    m_player->play();

    //! [THEN] The player is running
    EXPECT_EQ(m_player->playbackStatus(), PlaybackStatus::Running);
}

/**
 * @brief Play with an explicit start time forwards it as the stream start
 * @details With an active loop region, the playhead must start where the caller asked (issue #11074 mechanism)
 */
TEST_F(Au3PlayerTests, Play_WithExplicitStartTime_ForwardsStreamStartTime)
{
    //! [GIVEN] An active loop region inside the track
    setLoopRegion(0.1, 0.2);

    //! [THEN] The transport starts at the requested time
    EXPECT_CALL(*m_audioEngine, startTransport(_,
                                               DoubleNear(0.05, TIME_TOLERANCE),
                                               DoubleNear(TRACK_DURATION, TIME_TOLERANCE),
                                               _, _,
                                               testing::Field(&audio::IAudioEngine::StartTransportOptions::streamStartTime,
                                                              testing::Optional(DoubleNear(0.05, TIME_TOLERANCE)))))
    .WillOnce(Return(1));

    //! [WHEN] Play from 0.05 secs
    m_player->play(muse::secs_t(0.05));
}

/**
 * @brief Play with an explicit start time past the loop region end runs to the track end
 */
TEST_F(Au3PlayerTests, Play_WithExplicitStartTimePastTheLoopEnd_RunsToTheTrackEnd)
{
    //! [GIVEN] An active loop region inside the track
    setLoopRegion(0.1, 0.2);

    //! [THEN] The transport starts at the requested time and runs to the track end
    EXPECT_CALL(*m_audioEngine, startTransport(_,
                                               DoubleNear(0.3, TIME_TOLERANCE),
                                               DoubleNear(TRACK_DURATION, TIME_TOLERANCE),
                                               DoubleNear(TRACK_DURATION, TIME_TOLERANCE), _,
                                               testing::Field(&audio::IAudioEngine::StartTransportOptions::streamStartTime,
                                                              testing::Optional(DoubleNear(0.3, TIME_TOLERANCE)))))
    .WillOnce(Return(1));

    //! [WHEN] Play from 0.3 secs, after the loop region
    m_player->play(muse::secs_t(0.3));
}

TEST_F(Au3PlayerTests, Play_WithActiveLoopRegion_GivesTheEngineAMapperThatLoopsIt)
{
    //! [GIVEN] An active loop region inside the track
    constexpr auto loopStart = 0.1;
    constexpr auto loopEnd = 0.2;
    setLoopRegion(loopStart, loopEnd);

    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        // As the engine does when it starts
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });

    //! [WHEN] Play from 0.15 secs
    constexpr auto streamStart = 0.15;
    m_player->play(muse::secs_t(streamStart));

    //! [THEN] The engine reads to the loop end, then from the loop start
    ASSERT_TRUE(mapper);
    const auto frames = [](double time) { return static_cast<int64_t>(std::llround(time * SAMPLE_RATE)); };
    const auto toLoopEnd = frames(loopEnd) - frames(streamStart);
    EXPECT_EQ(mapper->deviceToProjectPeriod({ 0 }), (audio::ProjectPeriod { frames(streamStart), toLoopEnd, false /*endsPlayback*/ }));
    EXPECT_EQ(mapper->deviceToProjectPeriod({ toLoopEnd }).sample, frames(loopStart));
}

TEST_F(Au3PlayerTests, PlayedSelectionExtendedWhilePlaying_MovesWhereTheEngineStops)
{
    constexpr double selectionStart = 0.1;
    constexpr double selectionEnd = 0.2;
    constexpr double newSelectionEnd = 0.4;

    //! [GIVEN] Playing a selection
    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        // As the engine does when it starts
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });
    m_player->playSelection({ muse::secs_t(selectionStart), muse::secs_t(selectionEnd) });
    ASSERT_TRUE(mapper);

    //! [WHEN] The selection is extended
    static_assert(newSelectionEnd > selectionEnd);
    m_player->setPlayedSelection(PlaybackRegion { muse::secs_t(selectionStart), muse::secs_t(newSelectionEnd) });
    mapper->advanceDeviceClock(0); // As on the engine's next callback

    //! [THEN] The engine plays on to there
    const auto frames = [](double time) { return static_cast<int64_t>(std::llround(time * SAMPLE_RATE)); };
    EXPECT_EQ(mapper->deviceToProjectPeriod({ 0 }),
              (audio::ProjectPeriod { frames(selectionStart), frames(newSelectionEnd) - frames(selectionStart),
                                      true /*endsPlayback*/ }));
}

TEST_F(Au3PlayerTests, PlayedSelectionDropped_LetsTheEnginePlayOnToThePlayableEnd)
{
    constexpr double selectionStart = 0.1;
    constexpr double selectionEnd = 0.2;

    //! [GIVEN] Playing a selection
    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        // As the engine does when it starts
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });
    m_player->playSelection({ muse::secs_t(selectionStart), muse::secs_t(selectionEnd) });
    ASSERT_TRUE(mapper);

    //! [WHEN] The selection is dropped
    m_player->setPlayedSelection(std::nullopt);
    mapper->advanceDeviceClock(0); // As on the engine's next callback

    //! [THEN] The engine plays on to the end of the track
    const auto frames = [](double time) { return static_cast<int64_t>(std::llround(time * SAMPLE_RATE)); };
    EXPECT_EQ(mapper->deviceToProjectPeriod({ 0 }),
              (audio::ProjectPeriod { frames(selectionStart), frames(TRACK_DURATION) - frames(selectionStart),
                                      true /*endsPlayback*/ }));
}

TEST_F(Au3PlayerTests, LoopRegionClearedWhilePlaying_LetsTheEnginePlayOnToTheTrackEnd)
{
    //! [GIVEN] Playing with an active loop region {0.3, 0.8} reaching past the track end
    auto& loopRegion = ViewInfo::Get(projectRef()).loopRegion;
    loopRegion.SetAllTimes(0.3, 0.8);
    loopRegion.SetActive(true);
    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        // As the engine does when it starts
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });
    m_player->play(muse::secs_t(0.0));
    ASSERT_TRUE(mapper);

    //! [WHEN] The loop region is cleared
    m_player->clearLoopRegion();
    mapper->advanceDeviceClock(0); // As on the engine's next callback

    //! [THEN] The engine plays on to the end of the track
    const auto frames = [](double time) { return static_cast<int64_t>(std::llround(time * SAMPLE_RATE)); };
    EXPECT_EQ(mapper->deviceToProjectPeriod({ 0 }),
              (audio::ProjectPeriod { 0, frames(TRACK_DURATION), true /*endsPlayback*/ }));
}

/**
 * @brief Play with an inactive loop region streams from the cursor to the track end
 */
TEST_F(Au3PlayerTests, Play_WithInactiveLoopRegion_CoversFromCursorToTrackEnd)
{
    //! [GIVEN] The cursor is at 0.1 secs (an inactive, empty loop region)
    m_player->seek(muse::secs_t(0.1));

    //! [THEN] The transport runs from the cursor to the track end
    EXPECT_CALL(*m_audioEngine, startTransport(_,
                                               DoubleNear(0.1, TIME_TOLERANCE),
                                               DoubleNear(TRACK_DURATION, TIME_TOLERANCE),
                                               DoubleNear(TRACK_DURATION, TIME_TOLERANCE), _, _))
    .WillOnce(Return(1));

    //! [WHEN] Play
    m_player->play();
}

/**
 * @brief Play with an inactive loop region past the track end streams up to the loop region end
 * @details SPEC (issue #11477): a loop region marks the play range even when looping is off,
 *          so both the stream end and the mixer end are the loop region end, not the track end
 */
TEST_F(Au3PlayerTests, Play_WithInactiveLoopRegionPastTrackEnd_RunsToTheLoopEnd)
{
    //! [GIVEN] An inactive loop region {0.3, 0.8} reaching past the track end (0.5)
    auto& loopRegion = ViewInfo::Get(projectRef()).loopRegion;
    loopRegion.SetAllTimes(0.3, 0.8);
    loopRegion.SetActive(false);

    //! [GIVEN] The cursor is at 0.1 secs
    m_player->seek(muse::secs_t(0.1));

    //! [THEN] The transport runs from the cursor to the loop region end
    EXPECT_CALL(*m_audioEngine, startTransport(_,
                                               DoubleNear(0.1, TIME_TOLERANCE),
                                               DoubleNear(0.8, TIME_TOLERANCE),
                                               DoubleNear(0.8, TIME_TOLERANCE), _, _))
    .WillOnce(Return(1));

    //! [WHEN] Play
    m_player->play();
}

/**
 * @brief A selection reaching past the track end is played to its end
 * @details The selection {0.3, 0.8} reaches past the track end (0.5), and there is no loop region.
 *          Both the stream end and the mixer end are the selection end, not the track end
 */
TEST_F(Au3PlayerTests, PlaySelection_PastTheTrackEnd_RunsToTheSelectionEnd)
{
    //! [THEN] The transport runs from the selection start to its end
    EXPECT_CALL(*m_audioEngine, startTransport(_,
                                               DoubleNear(0.3, TIME_TOLERANCE),
                                               DoubleNear(0.8, TIME_TOLERANCE),
                                               DoubleNear(0.8, TIME_TOLERANCE), _, _))
    .WillOnce(Return(1));

    //! [WHEN] The selection {0.3, 0.8} is played
    m_player->playSelection({ muse::secs_t(0.3), muse::secs_t(0.8) });
}

/**
 * @brief playSelection plays the selection once, even with an active loop region (issue #9393)
 */
TEST_F(Au3PlayerTests, PlaySelection_WithActiveLoopRegion_GivesTheEngineAMapperThatPlaysTheSelectionOnce)
{
    //! [GIVEN] An active loop region elsewhere in the track
    setLoopRegion(0.3, 0.4);

    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        // As the engine does when it starts
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });

    //! [WHEN] Play the selection 0.1-0.2 secs
    m_player->playSelection({ muse::secs_t(0.1), muse::secs_t(0.2) });

    //! [THEN] The player is running, and the engine plays the selection, then ends
    EXPECT_EQ(m_player->playbackStatus(), PlaybackStatus::Running);
    ASSERT_TRUE(mapper);
    const auto frames = [](double time) { return static_cast<int64_t>(std::llround(time * SAMPLE_RATE)); };
    EXPECT_EQ(mapper->deviceToProjectPeriod({ 0, 1000000 }), (audio::ProjectPeriod { frames(0.1), frames(0.2) - frames(0.1), true }));
}

/**
 * @brief Seek while a loop region is active does not change it
 */
TEST_F(Au3PlayerTests, Seek_WhileLoopRegionActive_DoesNotChangeIt)
{
    //! [GIVEN] An active loop region
    constexpr auto loopStart = 0.1;
    constexpr auto loopEnd = 0.2;
    setLoopRegion(loopStart, loopEnd);

    //! [WHEN] Seek outside of it
    m_player->seek(muse::secs_t(0.05));

    //! [THEN] The loop region is unchanged, only the position moved
    const auto& loopRegion = ViewInfo::Get(projectRef()).loopRegion;
    EXPECT_NEAR(loopRegion.GetStart(), 0.1, TIME_TOLERANCE);
    EXPECT_NEAR(loopRegion.GetEnd(), 0.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_player->playbackPosition().to_double(), 0.05, TIME_TOLERANCE);
}

/**
 * @brief SPEC (PR #12755): an in-stream seek keeps the inactive loop region
 * @details Collapsing the region onto the seek position used to make the engine run on to the
 *          playable end from any seek
 */
TEST_F(Au3PlayerTests, Seek_WhilePlaying_KeepsTheLoopRegion)
{
    //! [GIVEN] An inactive loop region {0.1, 0.3}, and playing
    auto& loopRegion = ViewInfo::Get(projectRef()).loopRegion;
    loopRegion.SetStart(0.1);
    loopRegion.SetEnd(0.3);
    loopRegion.SetActive(false);
    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        // As the engine does when it starts
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });
    m_player->play();
    ASSERT_EQ(m_player->playbackStatus(), PlaybackStatus::Running);
    ASSERT_TRUE(mapper);

    //! [WHEN] Seek inside the loop region, applied to the running stream
    m_player->seek(muse::secs_t(0.2), true);

    //! [THEN] The engine is asked to seek
    EXPECT_TRUE(mapper->hasPendingSeek());

    //! [THEN] The loop region is unchanged, the position moved
    EXPECT_NEAR(loopRegion.GetStart(), 0.1, TIME_TOLERANCE);
    EXPECT_NEAR(loopRegion.GetEnd(), 0.3, TIME_TOLERANCE);
    EXPECT_NEAR(m_player->playbackPosition().to_double(), 0.2, TIME_TOLERANCE);
}

/**
 * @brief A seek while stopped moves the playback position, where the next play() starts, and leaves the loop region alone
 */
TEST_F(Au3PlayerTests, Seek_WhileStopped_MovesThePlaybackPositionOnly)
{
    //! [GIVEN] An inactive loop region {0.1, 0.3}, nothing plays
    auto& loopRegion = ViewInfo::Get(projectRef()).loopRegion;
    loopRegion.SetStart(0.1);
    loopRegion.SetEnd(0.3);
    loopRegion.SetActive(false);
    ASSERT_EQ(m_player->playbackStatus(), PlaybackStatus::Stopped);

    //! [WHEN] Seek
    m_player->seek(muse::secs_t(0.2), true);

    //! [THEN] The playback position moves, the loop region does not
    EXPECT_NEAR(m_player->playbackPosition().to_double(), 0.2, TIME_TOLERANCE);
    EXPECT_NEAR(loopRegion.GetStart(), 0.1, TIME_TOLERANCE);
    EXPECT_NEAR(loopRegion.GetEnd(), 0.3, TIME_TOLERANCE);
}

/**
 * @brief SPEC (PR #12755): the position stays on the seek target until the engine applies the seek
 * @details The engine applies a seek in its audio callback; until then its transport time still
 *          advances from the position before the seek. Reporting that stale time moves the
 *          playhead back where it came from for a moment, and makes the controller take a
 *          position past a played selection end (seeked back into) for its end
 */
TEST_F(Au3PlayerTests, UpdatePlaybackPosition_WhileTheSeekIsPending_KeepsTheSeekPosition)
{
    //! [GIVEN] Playback is running and the user seeked back to 0.2 while the stream was at 0.4
    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        // As the engine does when it starts
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });
    m_player->play();
    ASSERT_TRUE(mapper);
    ASSERT_EQ(m_player->playbackStatus(), PlaybackStatus::Running);
    ON_CALL(*m_audioEngine, isStreamActive(_))
    .WillByDefault(Return(true));
    m_player->seek(muse::secs_t(0.2), true);
    ASSERT_NEAR(m_player->playbackPosition().to_double(), 0.2, TIME_TOLERANCE);

    //! [GIVEN] The engine has not applied the seek yet: its transport time still runs on from 0.4
    ON_CALL(*m_audioEngine, transportTime())
    .WillByDefault(Return(0.42));

    //! [WHEN] The position timer fires
    m_player->updatePlaybackPosition();

    //! [THEN] The reported position stays on the seek target
    EXPECT_NEAR(m_player->playbackPosition().to_double(), 0.2, TIME_TOLERANCE);

    //! [WHEN] The engine has applied the seek and the timer fires again
    mapper->applyPendingSeek();
    ON_CALL(*m_audioEngine, transportTime())
    .WillByDefault(Return(0.21));
    m_player->updatePlaybackPosition();

    //! [THEN] The reported position follows the engine again
    EXPECT_NEAR(m_player->playbackPosition().to_double(), 0.21, TIME_TOLERANCE);
}

/**
 * @brief A stream that went inactive while running flips the status to stopped
 * @details This is the drain-detection seam of updateStreamState(), reached through
 *          the public updatePlaybackPosition()
 */
TEST_F(Au3PlayerTests, UpdatePlaybackPosition_WhenStreamInactive_WhileRunning_Stops)
{
    //! [GIVEN] Playback is running
    m_player->play();
    ASSERT_EQ(m_player->playbackStatus(), PlaybackStatus::Running);

    //! [GIVEN] The stream has drained on its own
    ON_CALL(*m_audioEngine, isStreamActive(_))
    .WillByDefault(Return(false));

    //! [THEN] The engine stream is fully stopped, releasing the stream token;
    //! otherwise isBusy() would stay true and no new playback could ever start
    EXPECT_CALL(*m_audioEngine, stopTransport())
    .Times(1);

    //! [WHEN] The position poll runs
    m_player->updatePlaybackPosition();

    //! [THEN] The player is stopped
    EXPECT_EQ(m_player->playbackStatus(), PlaybackStatus::Stopped);
}

/**
 * @brief A stream that ended on its own tells where it ended: the selection end of a played selection
 */
TEST_F(Au3PlayerTests, UpdatePlaybackPosition_WhenAPlayedSelectionEndedOnItsOwn_TellsItEndedAtTheSelectionEnd)
{
    //! [GIVEN] A selection is being played
    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        // As the engine does when it starts, keeping the mapper while it plays
        mapper = options.playbackMapper;
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });
    m_player->playSelection({ muse::secs_t(0.1), muse::secs_t(0.2) });
    std::optional<PlaybackEnd> end;
    m_player->playbackEnded().onReceive(this, [&](PlaybackEnd e) { end = e; });

    //! [WHEN] The stream ended on its own
    ON_CALL(*m_audioEngine, isStreamActive(_))
    .WillByDefault(Return(false));
    m_player->updatePlaybackPosition();

    //! [THEN] The player stopped, having reached the selection end
    EXPECT_EQ(m_player->playbackStatus(), PlaybackStatus::Stopped);
    EXPECT_EQ(end, PlaybackEnd::SelectionEnd);
}

/**
 * @brief A stream that ended on its own tells where it ended: the playable end of a plain play
 */
TEST_F(Au3PlayerTests, UpdatePlaybackPosition_WhenAPlayEndedOnItsOwn_TellsItEndedAtThePlayableEnd)
{
    //! [GIVEN] Playback is running
    std::shared_ptr<audio::IPlaybackMapper> mapper;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce([&](auto&, double, double, double, auto&, const audio::IAudioEngine::StartTransportOptions& options) {
        mapper = options.playbackMapper;
        mapper->setSampleRate(options.sampleRate);
        mapper->applyPendingSeek();
        return 1;
    });
    m_player->play();
    std::optional<PlaybackEnd> end;
    m_player->playbackEnded().onReceive(this, [&](PlaybackEnd e) { end = e; });

    //! [WHEN] The stream ended on its own
    ON_CALL(*m_audioEngine, isStreamActive(_))
    .WillByDefault(Return(false));
    m_player->updatePlaybackPosition();

    //! [THEN] The player stopped, having reached the playable end
    EXPECT_EQ(m_player->playbackStatus(), PlaybackStatus::Stopped);
    EXPECT_EQ(end, PlaybackEnd::PlayableEnd);
}

/**
 * @brief A stream that went inactive while paused only updates the status
 * @details E.g. a device change tore the stream down while paused — that flow owns
 *          the stream lifecycle, so no full stop must be issued
 */
TEST_F(Au3PlayerTests, UpdatePlaybackPosition_WhenStreamInactive_WhilePaused_DoesNotStopStream)
{
    //! [GIVEN] Playback is running, then paused
    m_player->play();
    ASSERT_EQ(m_player->playbackStatus(), PlaybackStatus::Running);
    m_player->pause();
    ASSERT_EQ(m_player->playbackStatus(), PlaybackStatus::Paused);

    //! [GIVEN] The stream went inactive
    ON_CALL(*m_audioEngine, isStreamActive(_))
    .WillByDefault(Return(false));

    //! [THEN] No full stop is issued
    EXPECT_CALL(*m_audioEngine, stopTransport())
    .Times(0);

    //! [WHEN] The position poll runs
    m_player->updatePlaybackPosition();

    //! [THEN] Only the status is updated
    EXPECT_EQ(m_player->playbackStatus(), PlaybackStatus::Stopped);
}

/**
 * @brief The position poll reads the playback time from the audio engine
 */
TEST_F(Au3PlayerTests, UpdatePlaybackPosition_UsesEngineStreamTime)
{
    //! [GIVEN] Playback is running
    m_player->play();
    ASSERT_EQ(m_player->playbackStatus(), PlaybackStatus::Running);

    //! [GIVEN] The transport is active at 0.123 secs
    ON_CALL(*m_audioEngine, isStreamActive(_))
    .WillByDefault(Return(true));
    ON_CALL(*m_audioEngine, transportTime())
    .WillByDefault(Return(0.123));

    //! [WHEN] The position poll runs
    m_player->updatePlaybackPosition();

    //! [THEN] The playback position reflects the engine's stream time
    EXPECT_NEAR(m_player->playbackPosition().to_double(), 0.123, TIME_TOLERANCE);
}
}
