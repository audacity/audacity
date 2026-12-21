/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "au3-audio-devices/AudioIOBase.h"
#include "au3-audio-io/PlaybackSchedule.h"
#include "au3-time-frequency-selection/ViewInfo.h"
#include "au3-track/Track.h"

#include "au3wrap/au3types.h"
#include "au3wrap/internal/au3project.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/tests/tracktemplatefactory.h"
#include "project/tests/testtools.h"

#include "au3audio/internal/au3audioengine.h"
#include "au3audio/internal/defaultplaybackpolicy.h"

namespace au::au3audio {
constexpr double SAMPLE_RATE = 44100.0;
constexpr double TRACK_DURATION = 0.5;
constexpr double LOOP_START = 0.3;
constexpr double LOOP_END = 0.8;
//! A longer track and a loop region inside it, for playback past the loop region: the tail
//! must clear the policy's 0.5 s allowance after the loop end
constexpr double LONG_TRACK_DURATION = 3.0;
constexpr double TAIL_LOOP_START = 1.0;
constexpr double TAIL_LOOP_END = 1.5;
constexpr double TIME_TOLERANCE = 1e-9;

/**
 * @brief Fixture driving a DefaultPlaybackPolicy the way AudioIO does, without a stream
 * @details The policy comes from Au3AudioEngine::defaultTransportOptions, so the values the
 *          engine feeds it (end times, loop state) are under test too. A real headless
 *          project provides the play region and the track list. The track ends at 0.5 and
 *          the loop region {0.3, 0.8} reaches past it; addLongTrack() extends the project
 *          to 3.0 for the tests that play on past a loop region inside it
 */
class DefaultPlaybackPolicyTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_projectAccessor = std::make_shared<au3::Au3ProjectAccessor>(muse::modularity::globalCtx());
        const std::string source = std::string(au3audio_tests_DATA_ROOT) + "/../../trackedit/tests/data/empty.aup4";
        m_workingProjectPath = std::string(au3audio_tests_DATA_ROOT) + "/playbackpolicy_working.aup4";
        testtools::removeProjectIfExists(m_workingProjectPath);
        ASSERT_TRUE(testtools::copyFile(source, m_workingProjectPath));
        constexpr auto discardAutosave = false;
        ASSERT_TRUE(m_projectAccessor->load(muse::io::path_t(m_workingProjectPath), discardAutosave));

        //! [GIVEN] The project has one track with audio ending at TRACK_DURATION
        au3::TrackTemplateFactory factory(projectRef(), SAMPLE_RATE);
        factory.addTrackFromTemplate("track", {
                { 0.0, { { TRACK_DURATION, au3::TrackTemplateFactory::createNoise } } }
            });

        m_schedule = std::make_unique<PlaybackSchedule>();
    }

    void TearDown() override
    {
        //! NOTE: the policy subscribes to the project's play region, so it goes first
        m_schedule.reset();

        au3::Au3TrackList::Get(projectRef()).Clear();
        m_projectAccessor->clearSavedState();
        m_projectAccessor->close();
        m_projectAccessor.reset();
        testtools::removeProjectIfExists(m_workingProjectPath);
    }

    au3::Au3Project& projectRef() const
    {
        return *reinterpret_cast<au3::Au3Project*>(m_projectAccessor->au3ProjectPtr());
    }

    PlayRegion& playRegion() const
    {
        return ViewInfo::Get(projectRef()).playRegion;
    }

    //! NOTE: the loop region is au3's play region remembered as "last active"; `active` is the loop toggle
    void setLoopRegion(double start, double end, bool active)
    {
        playRegion().SetAllTimes(start, end);
        playRegion().SetActive(active);
    }

    //! A second track ending at LONG_TRACK_DURATION, so the playable end moves there
    void addLongTrack()
    {
        au3::TrackTemplateFactory factory(projectRef(), SAMPLE_RATE);
        factory.addTrackFromTemplate("long track", {
                { 0.0, { { LONG_TRACK_DURATION, au3::TrackTemplateFactory::createNoise } } }
            });
    }

    double playableEndTime() const
    {
        return au3::DomAccessor::playableEndTime(projectRef());
    }

    //! Start a default-policy stream from `streamStartTime`, as Au3Player::play and
    //! AudioIO::StartStream do: the stream covers the play region, or runs to the playable
    //! end when it starts at or past the region end
    DefaultPlaybackPolicy& startStream(double streamStartTime)
    {
        AudioIOStartTransportOptions options = Au3AudioEngine::defaultTransportOptions(projectRef(), true);
        options.pStartTime = streamStartTime;

        const double t0 = playRegion().GetStart();
        const double t1 = streamStartTime >= playRegion().GetEnd() ? playableEndTime() : playRegion().GetEnd();
        m_schedule->Init(t0, t1, options, nullptr);
        PlaybackPolicy& policy = m_schedule->GetPolicy();
        policy.Initialize(*m_schedule, SAMPLE_RATE);

        m_schedule->SetSequenceTime(streamStartTime);
        policy.OffsetSequenceTime(*m_schedule, 0.0);
        m_schedule->mTimeQueue.Prime(m_schedule->GetSequenceTime());

        return static_cast<DefaultPlaybackPolicy&>(policy);
    }

    //! The producer thread's pass that picks up a play region change
    void reposition(PlaybackPolicy& policy)
    {
        const PlaybackPolicy::Mixers noMixers;
        policy.RepositionPlayback(*m_schedule, noMixers, 0, 0);
    }

    //! An in-stream seek to `target`, as AudioIO::CallbackDoSeek drives the policy, followed
    //! by the producer's pass; returns where the seek landed
    double seek(PlaybackPolicy& policy, double target)
    {
        const double landed = policy.OffsetSequenceTime(*m_schedule, target - m_schedule->GetSequenceTime());
        m_schedule->SetSequenceTime(landed);
        m_schedule->mTimeQueue.Prime(landed);
        reposition(policy);
        return landed;
    }

    std::shared_ptr<au3::Au3ProjectAccessor> m_projectAccessor;
    std::string m_workingProjectPath;
    std::unique_ptr<PlaybackSchedule> m_schedule;
};

/**
 * @brief A seek exactly onto the loop end while looping restarts the time queue at the loop start
 * @details The schedule wraps at once (nothing is left to play before the end); the time queue
 *          must follow, or the producer stamps the next slices from the loop end on, past it
 */
TEST_F(DefaultPlaybackPolicyTests, SeekOntoTheLoopEndWhileLooping_RestartsTheTimeQueueAtTheLoopStart)
{
    //! [GIVEN] An active loop region and a stream looping inside it
    setLoopRegion(LOOP_START, LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(LOOP_START);
    m_schedule->SetSequenceTime(LOOP_START + 0.1);

    //! [WHEN] The user seeks exactly onto the loop end, and the producer takes its pass
    const double landed = seek(policy, LOOP_END);
    EXPECT_NEAR(landed, LOOP_END, TIME_TOLERANCE);

    //! [THEN] The schedule restarts at the loop start, and so does the time queue
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), LOOP_END - LOOP_START, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mTimeQueue.GetLastTime(), LOOP_START, TIME_TOLERANCE);
    EXPECT_TRUE(policy.Looping(*m_schedule));
}

/**
 * @brief SPEC (issues #11477, #13035; PR #12755): turning looping off mid-stream continues to the playable end
 * @details The loop region {0.3, 0.8} reaches past the track end (0.5). When the user turns
 *          looping off while the stream runs, playback must go on to the loop region end,
 *          because a disabled loop region still marks the play range. Ending at the track
 *          end here is the bug, not the spec
 */
TEST_F(DefaultPlaybackPolicyTests, LoopTurnedOffWhilePlaying_ContinuesToThePlayableEnd)
{
    //! [GIVEN] An active loop region reaching past the track end
    setLoopRegion(LOOP_START, LOOP_END, true);

    //! [GIVEN] A stream started before the loop region is looping
    DefaultPlaybackPolicy& policy = startStream(0.1);
    ASSERT_NEAR(m_schedule->mT1, LOOP_END, TIME_TOLERANCE);

    //! [WHEN] Looping is turned off (the play region keeps its times) and the producer sees it
    playRegion().SetActive(false);
    reposition(policy);

    //! [THEN] The stream ends at the loop region end, not at the track end
    EXPECT_NEAR(m_schedule->mT1, LOOP_END, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Looping(*m_schedule));
}

/**
 * @brief SPEC (issue #11477, PR #12755): a seek during non-looped playback keeps the playable end
 * @details With an inactive loop region past the track end, the player collapses the play
 *          region onto the seek position. The policy picks that up as a region change and
 *          must keep running to the loop region end, not fall back to the track end
 */
TEST_F(DefaultPlaybackPolicyTests, SeekWithAnInactiveLoopRegion_ContinuesToThePlayableEnd)
{
    //! [GIVEN] An inactive loop region reaching past the track end
    setLoopRegion(LOOP_START, LOOP_END, false);

    //! [GIVEN] The play region runs from the cursor (0.1) to the loop region end, as the player sets it
    playRegion().SetStart(0.1);
    playRegion().SetEnd(LOOP_END);
    DefaultPlaybackPolicy& policy = startStream(0.1);
    ASSERT_NEAR(m_schedule->mT1, LOOP_END, TIME_TOLERANCE);

    //! [WHEN] A seek collapses the inactive play region onto the new position (Au3Player::seek)
    //! and the producer sees it
    playRegion().SetStart(0.2);
    playRegion().SetEnd(0.2);
    reposition(policy);

    //! [THEN] The stream still ends at the loop region end, not at the track end
    EXPECT_NEAR(m_schedule->mT1, LOOP_END, TIME_TOLERANCE);
}

/**
 * @brief A seek into the silent tail of an inactive loop region lands there and keeps the playable end
 * @details The loop region reaches past the track end (0.5) and looping is off: a seek to 0.65, past
 *          the last clip, is not clamped to the track end, and the stream still ends at the loop
 *          region end
 */
TEST_F(DefaultPlaybackPolicyTests, SeekIntoTheTailOfAnInactiveLoopRegion_LandsThereAndKeepsThePlayableEnd)
{
    //! [GIVEN] An inactive loop region reaching past the track end, the play region from the cursor to its end
    setLoopRegion(LOOP_START, LOOP_END, false);
    playRegion().SetStart(0.1);
    playRegion().SetEnd(LOOP_END);
    DefaultPlaybackPolicy& policy = startStream(0.1);
    ASSERT_NEAR(m_schedule->mT1, LOOP_END, TIME_TOLERANCE);

    //! [WHEN] The user seeks past the track end, into the loop region's silent tail
    const double landed = seek(policy, 0.65);

    //! [THEN] The seek lands there and the stream still ends at the loop region end
    EXPECT_NEAR(landed, 0.65, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, LOOP_END, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), LOOP_END - 0.65, TIME_TOLERANCE);
}

/**
 * @brief SPEC (PR #12755): a seek before the loop region while looping lands where asked
 * @details A ruler click before the loop must not be clamped onto the loop start: playback
 *          continues from the clicked position, runs into the loop region and loops from there,
 *          exactly like a stream started from a cursor before the loop
 */
TEST_F(DefaultPlaybackPolicyTests, SeekBeforeTheLoopWhileLooping_LandsThere)
{
    //! [GIVEN] An active loop region and a stream started before it
    setLoopRegion(LOOP_START, LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(0.1);

    //! [GIVEN] Playback has entered the loop region
    m_schedule->SetSequenceTime(0.5);

    //! [WHEN] The user seeks back before the loop region (AudioIO::CallbackDoSeek)
    const double landed = policy.OffsetSequenceTime(*m_schedule, -0.4);

    //! [THEN] The seek lands where asked, not on the loop start
    EXPECT_NEAR(landed, 0.1, TIME_TOLERANCE);

    //! [THEN] The current pass runs from there to the loop end before wrapping
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), LOOP_END - 0.1, TIME_TOLERANCE);
}

/**
 * @brief SPEC (issue #13028, PR #12755): a seek past the loop region end while looping runs on to the playable end
 * @details The loop region {1.0, 1.5} lies inside a 3 s project. A ruler click after the loop
 *          region must land there and play on to the playable end without looping, exactly
 *          like a stream started from a cursor after the loop region. AU3 clamped the seek
 *          to the loop end, which wrapped it back to the loop start
 */
TEST_F(DefaultPlaybackPolicyTests, SeekPastTheLoopEndWhileLooping_RunsOnToThePlayableEnd)
{
    //! [GIVEN] A loop region inside a 3 s project, and a stream looping inside it
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(1.2);

    //! [WHEN] The user seeks past the loop region end
    const double landed = seek(policy, 2.2);

    //! [THEN] The seek lands there, the stream runs on to the playable end, no longer looping
    EXPECT_NEAR(landed, 2.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), LONG_TRACK_DURATION - 2.2, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Looping(*m_schedule));
    EXPECT_FALSE(policy.Done(*m_schedule, 0));

    //! [THEN] It is done at the playable end
    m_schedule->SetSequenceTime(LONG_TRACK_DURATION);
    EXPECT_TRUE(policy.Done(*m_schedule, 0));
}

/**
 * @brief SPEC (issue #13028, PR #12755): a seek past the loop region end from before it runs on to the playable end
 * @details Same as from inside the loop region: the playhead had not entered it yet
 */
TEST_F(DefaultPlaybackPolicyTests, SeekPastTheLoopEndFromBeforeTheLoop_RunsOnToThePlayableEnd)
{
    //! [GIVEN] A loop region inside a 3 s project, and a stream started before it, not there yet
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(0.7);

    //! [WHEN] The user seeks past the loop region end
    const double landed = seek(policy, 2.2);

    //! [THEN] The seek lands there and the stream runs on to the playable end
    EXPECT_NEAR(landed, 2.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Looping(*m_schedule));
}

/**
 * @brief SPEC (PR #12755): a seek past the end of a played selection runs on to the playable end
 * @details Playing the selection {0.5, 1.5} in a 3 s project, no loop region. A ruler click
 *          after the selection lands there and plays on to the playable end, the play region
 *          staying the selection, as the player keeps it while the stream runs
 */
TEST_F(DefaultPlaybackPolicyTests, SeekPastTheSelectionEndWhilePlayingASelection_RunsOnToThePlayableEnd)
{
    //! [GIVEN] A stream playing the selection {0.5, 1.5} of a 3 s project
    addLongTrack();
    playRegion().SetStart(0.5);
    playRegion().SetEnd(1.5);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    ASSERT_NEAR(m_schedule->mT1, 1.5, TIME_TOLERANCE);
    m_schedule->SetSequenceTime(1.2);

    //! [WHEN] The user seeks past the selection end
    const double landed = seek(policy, 2.2);

    //! [THEN] The seek lands there and the stream runs on to the playable end
    EXPECT_NEAR(landed, 2.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Looping(*m_schedule));
}

/**
 * @brief A seek beyond the playable end while looping is clamped to the playable end
 * @details Pins the upper bound that stays: nothing can play past the playable end. The
 *          controller stops such seeks before they reach the engine; this is the engine's
 *          own guard
 */
TEST_F(DefaultPlaybackPolicyTests, SeekBeyondThePlayableEndWhileLooping_IsClampedToThePlayableEnd)
{
    //! [GIVEN] A loop region inside a 3 s project, and a stream looping inside it
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(1.2);

    //! [WHEN] The user seeks beyond the playable end
    const double landed = seek(policy, 5.0);

    //! [THEN] The seek is clamped to the playable end, not to the loop region end
    EXPECT_NEAR(landed, LONG_TRACK_DURATION, TIME_TOLERANCE);
}

/**
 * @brief SPEC (issue #13021, PR #12755): a seek just past the loop region end runs on, it does not snap back
 * @details The policy tolerates a loop end dragged up to 0.5 s left of a looping playhead.
 *          That allowance must not capture a playhead that lands just past the loop end by
 *          a seek: after the loop region the cursor wins and playback runs on
 */
TEST_F(DefaultPlaybackPolicyTests, SeekJustPastTheLoopEnd_WithinTheOldAllowance_RunsOn)
{
    //! [GIVEN] A loop region inside a 3 s project, and a stream looping inside it
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(1.2);

    //! [WHEN] The user seeks to 0.2 s past the loop region end
    const double landed = seek(policy, TAIL_LOOP_END + 0.2);

    //! [THEN] The playhead stays there and the stream runs on to the playable end
    EXPECT_NEAR(landed, TAIL_LOOP_END + 0.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mTimeQueue.GetLastTime(), TAIL_LOOP_END + 0.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Looping(*m_schedule));
}

/**
 * @brief SPEC (issue #13021, PR #12755): playback started just past the loop region end runs on, it does not snap back
 * @details Same allowance, from Play with the cursor 0.2 s after the loop region end
 */
TEST_F(DefaultPlaybackPolicyTests, PlayFromJustPastTheLoopEnd_WithinTheOldAllowance_RunsOn)
{
    //! [GIVEN] A loop region inside a 3 s project
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);

    //! [WHEN] A stream starts 0.2 s past the loop region end and the producer runs its first pass
    DefaultPlaybackPolicy& policy = startStream(TAIL_LOOP_END + 0.2);
    reposition(policy);

    //! [THEN] The playhead stays there and the stream runs on to the playable end
    EXPECT_NEAR(m_schedule->mTimeQueue.GetLastTime(), TAIL_LOOP_END + 0.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Looping(*m_schedule));
}

/**
 * @brief Playback started past the loop region runs to the playable end without looping (issue #13021)
 * @details Pins the engine behaviour the seek rules build on: Play with the cursor after
 *          the loop region is a plain run to the playable end
 */
TEST_F(DefaultPlaybackPolicyTests, StreamStartedPastTheLoop_RunsToThePlayableEnd)
{
    //! [GIVEN] A loop region inside a 3 s project
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);

    //! [WHEN] A stream starts after the loop region and the producer runs its first pass
    DefaultPlaybackPolicy& policy = startStream(2.2);
    reposition(policy);

    //! [THEN] The stream runs to the playable end, not looping, and is done there
    EXPECT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Looping(*m_schedule));
    EXPECT_FALSE(policy.Done(*m_schedule, 0));
    m_schedule->SetSequenceTime(LONG_TRACK_DURATION);
    EXPECT_TRUE(policy.Done(*m_schedule, 0));
}

/**
 * @brief A seek back into the loop region from past it resumes looping
 * @details Pins the re-entry: the loop region captures a playhead seeked into it
 */
TEST_F(DefaultPlaybackPolicyTests, SeekBackIntoTheLoopFromTheTail_ResumesLooping)
{
    //! [GIVEN] A stream running past the loop region of a 3 s project
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(2.2);
    reposition(policy);
    ASSERT_FALSE(policy.Looping(*m_schedule));

    //! [WHEN] The user seeks back into the loop region
    const double landed = seek(policy, 1.2);

    //! [THEN] The seek lands there and the stream loops again, bounded by the loop region end
    EXPECT_NEAR(landed, 1.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mTimeQueue.GetLastTime(), 1.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, TAIL_LOOP_END, TIME_TOLERANCE);
    EXPECT_TRUE(policy.Looping(*m_schedule));
}

/**
 * @brief A seek before the loop region from past it runs into the loop region
 * @details Pins the re-entry from before: the playhead plays up to the loop region and loops
 */
TEST_F(DefaultPlaybackPolicyTests, SeekBeforeTheLoopFromTheTail_RunsIntoTheLoop)
{
    //! [GIVEN] A stream running past the loop region of a 3 s project
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, TAIL_LOOP_END, true);
    DefaultPlaybackPolicy& policy = startStream(2.2);
    reposition(policy);

    //! [WHEN] The user seeks before the loop region
    const double landed = seek(policy, 0.5);

    //! [THEN] The seek lands there, the current pass runs to the loop region end, then loops
    EXPECT_NEAR(landed, 0.5, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, TAIL_LOOP_END, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), TAIL_LOOP_END - 0.5, TIME_TOLERANCE);
    EXPECT_TRUE(policy.Looping(*m_schedule));
}

/**
 * @brief A loop end dragged left of the looping playhead keeps looping
 * @details Pins what the allowance is for: while looping, a loop end moved up to 0.5 s left
 *          of the playhead still captures it, and the playhead wraps to the loop start
 */
TEST_F(DefaultPlaybackPolicyTests, LoopEndDraggedLeftOfTheLoopingPlayhead_KeepsLooping)
{
    //! [GIVEN] A stream looping in {1.0, 2.0} of a 3 s project, playhead at 1.9
    addLongTrack();
    setLoopRegion(TAIL_LOOP_START, 2.0, true);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(1.9);
    m_schedule->mTimeQueue.SetLastTime(1.9);

    //! [WHEN] The user drags the loop end to 1.6, left of the playhead, and the producer sees it
    playRegion().SetEnd(1.6);
    reposition(policy);

    //! [THEN] The stream keeps looping in the new region, the playhead wrapped to its start
    EXPECT_TRUE(policy.Looping(*m_schedule));
    EXPECT_NEAR(m_schedule->mT1, 1.6, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mTimeQueue.GetLastTime(), TAIL_LOOP_START, TIME_TOLERANCE);
}

/**
 * @brief SPEC (PR #12755): a seek back into a played selection from past it ends at the selection end
 * @details A selection bounds its playback for as long as it runs, wherever the playhead is
 *          seeked meanwhile, like a loop region keeps looping wherever the seek lands inside it.
 *          Playing the selection {0.5, 1.5} of a 3 s project, a seek past the selection runs on
 *          to the playable end; a seek back inside is bounded by the selection end again
 */
TEST_F(DefaultPlaybackPolicyTests, SeekBackIntoAPlayedSelectionFromTheTail_EndsAtTheSelectionEnd)
{
    //! [GIVEN] A stream playing the selection {0.5, 1.5} of a 3 s project
    addLongTrack();
    playRegion().SetStart(0.5);
    playRegion().SetEnd(1.5);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(1.2);

    //! [GIVEN] The user seeked past the selection end: the stream runs on to the playable end
    seek(policy, 2.2);
    ASSERT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);

    //! [WHEN] The user seeks back inside the selection
    const double landed = seek(policy, 1.0);

    //! [THEN] The seek lands there and the stream ends at the selection end again
    EXPECT_NEAR(landed, 1.0, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, 1.5, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), 0.5, TIME_TOLERANCE);
    EXPECT_FALSE(policy.Done(*m_schedule, 0));
    m_schedule->SetSequenceTime(1.5);
    EXPECT_TRUE(policy.Done(*m_schedule, 0));
}

/**
 * @brief SPEC (PR #12755): a seek before a played selection from past it runs into it and ends at its end
 * @details Same as back inside: the playhead plays up to the selection, through it, and stops
 *          at the selection end
 */
TEST_F(DefaultPlaybackPolicyTests, SeekBeforeAPlayedSelectionFromTheTail_EndsAtTheSelectionEnd)
{
    //! [GIVEN] A stream playing the selection {0.5, 1.5} of a 3 s project, seeked past the selection
    addLongTrack();
    playRegion().SetStart(0.5);
    playRegion().SetEnd(1.5);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(1.2);
    seek(policy, 2.2);
    ASSERT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);

    //! [WHEN] The user seeks before the selection start
    const double landed = seek(policy, 0.2);

    //! [THEN] The seek lands there and the stream runs through the selection to its end
    EXPECT_NEAR(landed, 0.2, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, 1.5, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), 1.3, TIME_TOLERANCE);
}

/**
 * @brief A seek inside a played selection keeps the selection end
 * @details Pins the plain case the player relies on: the play region survives in-stream seeks,
 *          so the policy sees no region change and the stream still ends at the selection end
 */
TEST_F(DefaultPlaybackPolicyTests, SeekInsideAPlayedSelection_KeepsTheSelectionEnd)
{
    //! [GIVEN] A stream playing the selection {0.5, 1.5} of a 3 s project
    addLongTrack();
    playRegion().SetStart(0.5);
    playRegion().SetEnd(1.5);
    DefaultPlaybackPolicy& policy = startStream(0.5);
    m_schedule->SetSequenceTime(0.7);

    //! [WHEN] The user seeks inside the selection
    const double landed = seek(policy, 1.0);

    //! [THEN] The seek lands there and the stream still ends at the selection end
    EXPECT_NEAR(landed, 1.0, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, 1.5, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->RealTimeRemaining(), 0.5, TIME_TOLERANCE);
}

/**
 * @brief A seek backwards in a stream started from the cursor runs on to the playable end
 * @details Pins that a stream without a play range is never bounded: Play from a cursor at 1.0
 *          collapses the play region onto the cursor (Au3Player::seek while stopped), so the
 *          range end is the start; seeking past the cursor and back must not end at the cursor
 */
TEST_F(DefaultPlaybackPolicyTests, SeekBackwardsInAStreamStartedFromTheCursor_RunsOnToThePlayableEnd)
{
    //! [GIVEN] A stream started from the cursor at 1.0 in a 3 s project (collapsed play region)
    addLongTrack();
    playRegion().SetStart(1.0);
    playRegion().SetEnd(1.0);
    DefaultPlaybackPolicy& policy = startStream(1.0);
    ASSERT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);

    //! [WHEN] The user seeks forwards, then back before the cursor
    seek(policy, 2.0);
    const double landed = seek(policy, 0.5);

    //! [THEN] The seek lands there and the stream still runs to the playable end
    EXPECT_NEAR(landed, 0.5, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, LONG_TRACK_DURATION, TIME_TOLERANCE);
}

/**
 * @brief A played selection reaching past the playable end is playable to its end
 * @details Play-selection sets the selection {0.3, 0.8} as the play region of a track ending at
 *          0.5, with no loop region. The stream covers the selection, so the policy treats the
 *          selection end as the playable end: the track end does not end the stream, and a seek
 *          beyond the selection end is clamped to the selection end, not to the track end
 */
TEST_F(DefaultPlaybackPolicyTests, PlayedSelectionPastThePlayableEnd_IsPlayableToItsEnd)
{
    //! [GIVEN] A stream playing the selection {0.3, 0.8}, reaching past the track end (0.5)
    playRegion().SetStart(0.3);
    playRegion().SetEnd(0.8);
    DefaultPlaybackPolicy& policy = startStream(0.3);
    ASSERT_NEAR(playableEndTime(), TRACK_DURATION, TIME_TOLERANCE);
    ASSERT_NEAR(m_schedule->mT1, 0.8, TIME_TOLERANCE);

    //! [THEN] The track end does not end the stream, the selection end does
    m_schedule->SetSequenceTime(TRACK_DURATION);
    EXPECT_FALSE(policy.Done(*m_schedule, 0));
    m_schedule->SetSequenceTime(0.8);
    EXPECT_TRUE(policy.Done(*m_schedule, 0));

    //! [WHEN] A seek beyond the selection end (the engine's own guard: the controller stops such seeks)
    m_schedule->SetSequenceTime(0.4);
    const double landed = seek(policy, 0.9);

    //! [THEN] It is clamped to the selection end, not to the track end
    EXPECT_NEAR(landed, 0.8, TIME_TOLERANCE);
    EXPECT_NEAR(m_schedule->mT1, 0.8, TIME_TOLERANCE);
}

/**
 * @brief Looping turned on and off while playing a selection past the playable end keeps the selection end
 * @details The played selection {0.3, 0.8} reaches past the track end (0.5). Looping is turned on
 *          with a loop region ahead of the playhead, then off again, and the controller gives the
 *          selection back as the play region: the stream must end at the selection end again, not
 *          at the track end
 */
TEST_F(DefaultPlaybackPolicyTests, LoopTurnedOnAndOffWhilePlayingASelectionPastThePlayableEnd_KeepsTheSelectionEnd)
{
    //! [GIVEN] A stream playing the selection {0.3, 0.8}, reaching past the track end (0.5)
    playRegion().SetStart(0.3);
    playRegion().SetEnd(0.8);
    DefaultPlaybackPolicy& policy = startStream(0.3);

    //! [GIVEN] The user turned looping on with a loop region ahead of the playhead, and the producer saw it
    setLoopRegion(0.35, 0.45, true);
    reposition(policy);
    ASSERT_TRUE(policy.Looping(*m_schedule));
    ASSERT_NEAR(m_schedule->mT1, 0.45, TIME_TOLERANCE);

    //! [WHEN] Looping is turned off and the controller gives the selection back as the play region
    playRegion().SetActive(false);
    playRegion().SetStart(0.3);
    playRegion().SetEnd(0.8);
    reposition(policy);

    //! [THEN] The stream ends at the selection end again, not at the track end
    EXPECT_FALSE(policy.Looping(*m_schedule));
    EXPECT_NEAR(m_schedule->mT1, 0.8, TIME_TOLERANCE);
}
} // namespace au::au3audio
