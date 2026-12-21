/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <cmath>
#include <ostream>
#include <utility>

#include "audio/iplaybackmapper.h"
#include "playback/internal/playbackmapper.h"

using namespace au::playback;

using au::audio::ProjectPeriod;

namespace au::audio {
void PrintTo(const ProjectPeriod& p, std::ostream* os)
{
    *os << "{ sample " << p.sample << ", length " << p.length << (p.endsPlayback ? ", ends }" : " }");
}
}

namespace {
//! One sample a second, so that samples read as seconds
constexpr double sampleRate = 1.0;
constexpr bool endsPlayback = true;

ProjectPeriod projectPeriod(int64_t from, int64_t to, bool endsPlayback)
{
    return { from, to - from, endsPlayback };
}
}

class PlaybackMapperTests : public ::testing::Test
{
protected:
    //! The main thread configures it
    PlaybackMapper player;
    //! The audio threads consult it
    au::audio::IPlaybackMapper& engine = player;

    void SetUp() override { engine.setSampleRate(sampleRate); }

    //! As on the engine's next callback
    void engineTakesChanges() { engine.advanceDeviceClock(0); }

    //! As when the engine applies the seek right away, having nothing read ahead
    void seek(double time)
    {
        player.seek(time);
        engine.applyPendingSeek();
    }
};

TEST_F(PlaybackMapperTests, PlaysToThePlayableEnd)
{
    //! [GIVEN] A playable end
    constexpr int64_t playableEnd = 3;
    constexpr int64_t seekTime = 1;
    player.setPlayableEnd(playableEnd);

    //! [WHEN] Playback starts left of it
    seek(seekTime);

    //! [THEN] It plays to the playable end, and stays there
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, playableEnd, endsPlayback));
    EXPECT_EQ(engine.deviceToProjectPeriod({ playableEnd - seekTime }), projectPeriod(playableEnd, playableEnd, endsPlayback));
    EXPECT_EQ(engine.deviceToProjectPeriod({ playableEnd }), projectPeriod(playableEnd, playableEnd, endsPlayback));
    EXPECT_FALSE(player.endsAtTheSelectionEnd());
}

TEST_F(PlaybackMapperTests, SegmentIsAtMostTheLengthAskedFor)
{
    constexpr int64_t playableEnd = 3;
    constexpr int64_t seekTime = 1;
    constexpr int64_t askedFor = 1;

    //! [GIVEN] Playback with more to play than will be asked for
    player.setPlayableEnd(playableEnd);
    seek(seekTime);

    //! [WHEN] Less than what is left to play is asked for
    //! [THEN] Only that much is given, and playback goes on after it
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0, askedFor }), projectPeriod(seekTime, seekTime + askedFor, !endsPlayback));
}

TEST_F(PlaybackMapperTests, ChangesApplyFromWhereTheEngineHasAdvancedTo)
{
    constexpr int64_t playableEnd = 3;
    constexpr int64_t played = 1;
    constexpr int64_t seekTime = 2;

    //! [GIVEN] Playback from the start
    player.setPlayableEnd(playableEnd);
    seek(0);

    //! [WHEN] The engine has played a second, then playback is seeked
    engine.advanceDeviceClock(played);
    seek(seekTime);

    //! [THEN] The engine's next frame is the one seeked to
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(seekTime, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, ARequestedSeekWaitsForTheEngineToApplyIt)
{
    constexpr int64_t playableEnd = 5;
    constexpr int64_t played = 1;
    constexpr int64_t seekTime = 3;

    //! [GIVEN] Playback from the start
    player.setPlayableEnd(playableEnd);
    seek(0);

    //! [WHEN] A seek is requested, and the engine plays on
    player.seek(seekTime);
    engine.advanceDeviceClock(played);

    //! [THEN] It is pending, and the engine still reads where it was
    EXPECT_TRUE(player.isSeekPending());
    EXPECT_TRUE(engine.hasPendingSeek());
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(played, playableEnd, endsPlayback));

    //! [WHEN] The engine applies it
    engine.applyPendingSeek();

    //! [THEN] The engine's next frame is the one seeked to
    EXPECT_FALSE(player.isSeekPending());
    EXPECT_FALSE(engine.hasPendingSeek());
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(seekTime, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, OnlyTheLastRequestedSeekIsApplied)
{
    constexpr int64_t playableEnd = 5;

    //! [GIVEN] Two seeks requested before the engine applies any
    player.setPlayableEnd(playableEnd);
    seek(0);
    player.seek(2);
    player.seek(3);

    //! [WHEN] The engine applies the pending seek
    engine.applyPendingSeek();

    //! [THEN] It goes to the last one, and none is left pending
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(3, playableEnd, endsPlayback));
    EXPECT_FALSE(engine.hasPendingSeek());
}

TEST_F(PlaybackMapperTests, ShrinkingThePlayableEndWhilePlayingMovesTheEnd)
{
    constexpr int64_t played = 1;
    constexpr int64_t newPlayableEnd = 2;

    //! [GIVEN] Playback that has played a second
    player.setPlayableEnd(3);
    seek(0);
    engine.advanceDeviceClock(played);

    //! [WHEN] The playable end is moved left, as when the last clip is trimmed
    player.setPlayableEnd(newPlayableEnd);
    engineTakesChanges();

    //! [THEN] Playback goes on from where it is to the new end
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(played, newPlayableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, MapsInSamplesOfTheEngineRate)
{
    constexpr int64_t playableEnd = 3;
    constexpr int64_t seekTime = 1;
    constexpr int64_t newRate = 2;

    //! [GIVEN] A playable end
    player.setPlayableEnd(playableEnd);

    //! [WHEN] The engine's stream runs at another rate, and starts
    engine.setSampleRate(newRate);
    seek(seekTime);

    //! [THEN] The times play in samples of that rate
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime * newRate, playableEnd * newRate, endsPlayback));
}

TEST_F(PlaybackMapperTests, ANewStreamCountsItsDeviceSamplesFromZero)
{
    constexpr int64_t playableEnd = 5;
    constexpr int64_t seekTime = 1;
    constexpr int64_t played = 2;

    //! [GIVEN] A first stream played for a while
    player.setPlayableEnd(playableEnd);
    seek(0);
    engine.advanceDeviceClock(played);

    //! [WHEN] A new stream starts
    engine.setSampleRate(sampleRate);
    seek(seekTime);

    //! [THEN] Its first device sample plays where it was started
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, SelectionBoundsPlaybackEvenPastThePlayableEnd)
{
    //! [GIVEN] A selection reaching past the playable end
    constexpr Selection selection { 1, 3 };
    player.setPlayableEnd(2);
    player.setSelection(selection);

    //! [WHEN] It is played
    seek(selection.startTime);

    //! [THEN] It plays to its end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(selection.startTime, selection.endTime, endsPlayback));
    EXPECT_TRUE(player.endsAtTheSelectionEnd());
}

TEST_F(PlaybackMapperTests, SelectionWinsOverTheLoop)
{
    //! [GIVEN] An active loop inside a selection
    constexpr Selection selection { 0, 3 };
    player.setPlayableEnd(4);
    player.setLoop(Loop { 1, 2 });
    player.setSelection(selection);

    //! [WHEN] The selection is played
    seek(selection.startTime);

    //! [THEN] It plays through the loop to the selection end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(selection.startTime, selection.endTime, endsPlayback));
}

TEST_F(PlaybackMapperTests, ExtendingTheSelectionWhilePlayingItMovesTheEnd)
{
    constexpr int64_t played = 1;
    constexpr Selection extended { 0, 3 };

    //! [GIVEN] A selection being played
    player.setPlayableEnd(4);
    player.setSelection(Selection { 0, 2 });
    seek(0);
    engine.advanceDeviceClock(played);

    //! [WHEN] Its end is extended
    player.setSelection(extended);
    engineTakesChanges();

    //! [THEN] Playback goes on to the new end
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(played, extended.endTime, endsPlayback));
}

TEST_F(PlaybackMapperTests, SeekPastTheSelectionEndPlaysToThePlayableEnd)
{
    constexpr int64_t playableEnd = 3;
    constexpr int64_t seekTime = 2;

    //! [GIVEN] A selection ending left of the playable end
    player.setPlayableEnd(playableEnd);
    player.setSelection(Selection { 0, 1 });

    //! [WHEN] Playback is seeked past its end
    seek(seekTime);

    //! [THEN] It plays to the playable end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, playableEnd, endsPlayback));
    EXPECT_FALSE(player.endsAtTheSelectionEnd());
}

TEST_F(PlaybackMapperTests, SeekPastTheSelectionEndIntoTheLoopLoops)
{
    constexpr Loop loop { 3, 5 };
    constexpr int64_t seekTime = 4;

    //! [GIVEN] A selection being played, and a loop right of it
    player.setPlayableEnd(10);
    player.setSelection(Selection { 0, 1 });
    player.setLoop(loop);

    //! [WHEN] Playback is seeked into the loop
    seek(seekTime);

    //! [THEN] It plays to the loop end, then from the loop start
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, loop.endTime, !endsPlayback));
    EXPECT_EQ(engine.deviceToProjectPeriod({ 1 }), projectPeriod(loop.startTime, loop.endTime, !endsPlayback));
}

TEST_F(PlaybackMapperTests, LoopEditedAfterTheLoopWrappedBackIntoTheEscapedSelectionKeepsLooping)
{
    constexpr int64_t played = 5;

    //! [GIVEN] A selection being played, seeked past into a loop that wraps back into the selection range
    player.setPlayableEnd(20);
    player.setSelection(Selection { 0, 5 });
    player.setLoop(Loop { 0, 10 });
    seek(0);
    seek(6);
    engine.advanceDeviceClock(played);
    ASSERT_EQ(engine.deviceToProjectPeriod({ played }).sample, 1);

    //! [WHEN] The loop end is moved
    constexpr Loop extended { 0, 11 };
    player.setLoop(extended);
    engineTakesChanges();

    //! [THEN] It keeps looping, within the new loop
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(1, extended.endTime, !endsPlayback));
    EXPECT_FALSE(player.endsAtTheSelectionEnd());
}

TEST_F(PlaybackMapperTests, SeekBackIntoTheSelectionMakesItBoundPlaybackAgain)
{
    constexpr Selection selection { 0, 2 };
    constexpr int64_t seekTime = 1;

    //! [GIVEN] Playback seeked past the end of the selection being played
    player.setPlayableEnd(4);
    player.setSelection(selection);
    seek(3);

    //! [WHEN] It is seeked back into the selection
    seek(seekTime);

    //! [THEN] It stops at the selection end again
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, selection.endTime, endsPlayback));
    EXPECT_TRUE(player.endsAtTheSelectionEnd());
}

TEST_F(PlaybackMapperTests, SeekedPastTheSelectionPlaybackKeepsGoingOnAnotherChange)
{
    constexpr int64_t playableEnd = 5;
    constexpr int64_t seekTime = 2;

    //! [GIVEN] Playback seeked past the end of the selection being played
    player.setPlayableEnd(playableEnd);
    player.setSelection(Selection { 0, 1 });
    seek(seekTime);

    //! [WHEN] Something else changes, such as the playable end
    constexpr int64_t newPlayableEnd = 6;
    player.setPlayableEnd(newPlayableEnd);
    engineTakesChanges();

    //! [THEN] It still plays to the playable end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, newPlayableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, SelectionEndMovedBehindPlaybackEndsIt)
{
    constexpr int64_t played = 3;

    //! [GIVEN] A selection being played, 3 s in
    player.setPlayableEnd(5);
    player.setSelection(Selection { 0, 4 });
    seek(0);
    engine.advanceDeviceClock(played);

    //! [WHEN] Its end is moved behind the playback
    player.setSelection(Selection { 0, 2 });
    engineTakesChanges();

    //! [THEN] Playback has ended: only a seek lets it run past the selection end
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(2, 2, endsPlayback));
    EXPECT_TRUE(player.endsAtTheSelectionEnd());
}

TEST_F(PlaybackMapperTests, SelectionEndMovedPastPlaybackSeekedPastItBoundsPlaybackAgain)
{
    constexpr int64_t seekTime = 2;
    constexpr Selection extended { 0, 4 };

    //! [GIVEN] Playback seeked past the end of the selection being played
    player.setPlayableEnd(5);
    player.setSelection(Selection { 0, 1 });
    seek(seekTime);

    //! [WHEN] The selection end is moved past the playback
    player.setSelection(extended);
    engineTakesChanges();

    //! [THEN] Playback stops at the new selection end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, extended.endTime, endsPlayback));
}

TEST_F(PlaybackMapperTests, LoopWrapsAtItsEnd)
{
    constexpr int64_t loopStart = 1;
    constexpr int64_t loopEnd = 3;
    constexpr int64_t seekTime = 2;

    //! [GIVEN] An active loop
    player.setPlayableEnd(4);
    player.setLoop(Loop { loopStart, loopEnd });

    //! [WHEN] Playback starts inside it
    seek(seekTime);

    //! [THEN] It plays to the loop end, then from the loop start, never ending
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, loopEnd, !endsPlayback));
    EXPECT_EQ(engine.deviceToProjectPeriod({ loopEnd - seekTime }), projectPeriod(loopStart, loopEnd, !endsPlayback));
}

TEST_F(PlaybackMapperTests, PlaybackLeftOfTheLoopRollsIntoIt)
{
    //! [GIVEN] An active loop
    constexpr int64_t loopStart = 1;
    constexpr int64_t loopEnd = 2;
    player.setPlayableEnd(3);
    player.setLoop(Loop { loopStart, loopEnd });

    //! [WHEN] Playback starts left of it
    seek(0);

    //! [THEN] It plays into the loop, then loops
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(0, loopEnd, !endsPlayback));
    EXPECT_EQ(engine.deviceToProjectPeriod({ loopStart }), projectPeriod(loopStart, loopEnd, !endsPlayback));
    EXPECT_EQ(engine.deviceToProjectPeriod({ loopEnd }), projectPeriod(loopStart, loopEnd, !endsPlayback));
}

TEST_F(PlaybackMapperTests, SeekPastTheLoopEndPlaysToThePlayableEnd)
{
    constexpr int64_t playableEnd = 4;
    constexpr int64_t seekTime = 3;

    //! [GIVEN] An active loop ending left of the playable end
    player.setPlayableEnd(playableEnd);
    player.setLoop(Loop { 1, 2 });

    //! [WHEN] Playback is seeked past the loop end
    seek(seekTime);

    //! [THEN] It plays to the playable end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, SeekOntoTheLoopEndWrapsToItsStart)
{
    //! [GIVEN] An active loop
    constexpr Loop loop { 1, 2 };
    player.setPlayableEnd(3);
    player.setLoop(loop);

    //! [WHEN] Playback is seeked exactly onto the loop end
    seek(loop.endTime);

    //! [THEN] It plays from the loop start
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(loop.startTime, loop.endTime, !endsPlayback));
}

TEST_F(PlaybackMapperTests, LoopEndMovedLeftOfLoopingPlaybackWithinTheAllowanceWrapsIt)
{
    //! [GIVEN] Playback looping at 3 s
    player.setPlayableEnd(5);
    player.setLoop(Loop { 1, 4 });
    seek(3);

    //! [WHEN] The loop end is moved left of the playback by the allowance, half a second rounded to a sample
    constexpr Loop shortened { 1, 2 };
    player.setLoop(shortened);
    engineTakesChanges();

    //! [THEN] Playback wraps to the loop start
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(shortened.startTime, shortened.endTime, !endsPlayback));
}

TEST_F(PlaybackMapperTests, LoopEndMovedFurtherLeftOfLoopingPlaybackThanTheAllowanceReleasesIt)
{
    constexpr int64_t playableEnd = 6;
    constexpr int64_t seekTime = 4;

    //! [GIVEN] Playback looping at 4 s
    player.setPlayableEnd(playableEnd);
    player.setLoop(Loop { 1, 5 });
    seek(seekTime);

    //! [WHEN] The loop end is moved further left of the playback than the allowance
    player.setLoop(Loop { 1, 2 });
    engineTakesChanges();

    //! [THEN] Playback goes on to the playable end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, ActivatingTheLoopLeftOfPlaybackDoesNotCaptureIt)
{
    //! [GIVEN] Playback without loop at 3 s
    constexpr int64_t playableEnd = 4;
    constexpr int64_t seekTime = 3;
    player.setPlayableEnd(playableEnd);
    seek(seekTime);

    //! [WHEN] A loop ending within the allowance left of it is activated
    player.setLoop(Loop { 1, 2 });
    engineTakesChanges();

    //! [THEN] The allowance only applies to playback already looping: it plays on
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(seekTime, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, DeactivatingTheLoopPlaysOnToThePlayableEnd)
{
    constexpr int64_t playableEnd = 5;
    constexpr int64_t seekTime = 2;
    constexpr int64_t played = 1;

    //! [GIVEN] Playback looping
    player.setPlayableEnd(playableEnd);
    player.setLoop(Loop { 1, 4 });
    seek(seekTime);
    engine.advanceDeviceClock(played);

    //! [WHEN] Looping is turned off
    player.setLoop(std::nullopt);
    engineTakesChanges();

    //! [THEN] Playback goes on from where it is to the playable end
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(seekTime + played, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, DeactivatingTheLoopAfterItWrappedPlaysOnFromWhereItIs)
{
    constexpr int64_t playableEnd = 5;
    constexpr Loop loop { 1, 4 };
    constexpr int64_t played = 8;

    //! [GIVEN] Playback that has wrapped twice, and is now at 3 s
    player.setPlayableEnd(playableEnd);
    player.setLoop(loop);
    seek(loop.startTime);
    engine.advanceDeviceClock(played);

    //! [WHEN] Looping is turned off
    player.setLoop(std::nullopt);
    engineTakesChanges();

    //! [THEN] Playback goes on from 3 s to the playable end
    EXPECT_EQ(engine.deviceToProjectPeriod({ played }), projectPeriod(3, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, EmptyLoopIsIgnored)
{
    //! [GIVEN] An active loop of no length
    constexpr int64_t playableEnd = 3;
    player.setPlayableEnd(playableEnd);
    player.setLoop(Loop { 1, 1 });

    //! [WHEN] Playback starts left of it
    seek(0);

    //! [THEN] It plays through it to the playable end
    EXPECT_EQ(engine.deviceToProjectPeriod({ 0 }), projectPeriod(0, playableEnd, endsPlayback));
}

TEST_F(PlaybackMapperTests, VersionChangesWithEveryChange)
{
    //! [GIVEN] A mapper, and its version
    auto version = engine.version();

    const auto changed = [&] {
        const auto previous = std::exchange(version, engine.version());
        return version != previous;
    };

    //! [WHEN] Each input is changed, and the engine advances
    //! [THEN] The version changes once the engine took each change on, but not as the engine advances
    player.setPlayableEnd(3);
    EXPECT_FALSE(changed());
    engineTakesChanges();
    EXPECT_TRUE(changed());
    player.setLoop(Loop { 1, 2 });
    engineTakesChanges();
    EXPECT_TRUE(changed());
    player.setSelection(Selection { 0, 1 });
    engineTakesChanges();
    EXPECT_TRUE(changed());
    seek(1);
    EXPECT_TRUE(changed());
    engine.advanceDeviceClock(1);
    EXPECT_FALSE(changed());
}
