/*
 * Audacity: A Digital Audio Editor
 */
#include <limits>

#include <gtest/gtest.h>

#include "au3-audio-io/PlaybackQueueDepth.h"

namespace au::au3audio {
namespace {
//! As AudioIO has them at 44.1 kHz, for a device that is 100 ms late: a quarter of a second, the latency of the device,
//! and 50 ms
constexpr size_t nominalSize = 11025;
constexpr size_t nominalMinimum = 4410;
constexpr size_t batchSize = 2205;
}

TEST(PlaybackQueueDepthTests, AtRatioOneItIsAsDeepAsEver)
{
    //! WHEN the device callback asks for as many frames as the device plays
    const PlaybackQueueDepth depth = GetPlaybackQueueDepth(nominalSize, nominalMinimum, batchSize, 1.0);

    //! THEN the queue is kept as it is without a ratio
    EXPECT_EQ(depth.target, nominalSize);
    EXPECT_EQ(depth.minimum, nominalMinimum);
}

TEST(PlaybackQueueDepthTests, AtAHigherRatioItIsAsManyTimesDeeper)
{
    //! WHEN the device callback asks for three frames per frame that the device plays
    const PlaybackQueueDepth depth = GetPlaybackQueueDepth(nominalSize, nominalMinimum, batchSize, 3.0);

    //! THEN the queue is kept three times deeper, for it to last as long
    EXPECT_EQ(depth.target, 3 * nominalSize);
    //! THEN it is filled at once to all but the last batch: a callback of 100 ms, which asks for 300 ms, finds them
    EXPECT_EQ(depth.minimum, 3 * nominalSize - batchSize);
    EXPECT_GE(depth.minimum, 3 * nominalMinimum);
}

TEST(PlaybackQueueDepthTests, AtALowerRatioItIsShallowerButNotBelowItsMinimum)
{
    //! WHEN the device callback asks for half a frame per frame that the device plays
    const PlaybackQueueDepth half = GetPlaybackQueueDepth(nominalSize, nominalMinimum, batchSize, 0.5);

    //! THEN the queue is kept shallower, for what changes while playing not to be heard later than at ratio 1
    EXPECT_LT(half.target, nominalSize);
    //! THEN the minimum is as at ratio 1, and a batch still fits above it
    EXPECT_EQ(half.minimum, nominalMinimum);
    EXPECT_EQ(half.target, nominalMinimum + batchSize);

    //! WHEN the ratio is far lower
    const PlaybackQueueDepth hundredth = GetPlaybackQueueDepth(nominalSize, nominalMinimum, batchSize, 0.01);

    //! THEN it is no shallower than that
    EXPECT_EQ(hundredth.target, nominalMinimum + batchSize);
    EXPECT_EQ(hundredth.minimum, nominalMinimum);
}

TEST(PlaybackQueueDepthTests, ARatioThatMakesNoSenseIsTakenForOne)
{
    for (const double ratio : { 0.0, -2.0, std::numeric_limits<double>::quiet_NaN() }) {
        //! WHEN the ratio is no ratio
        const PlaybackQueueDepth depth = GetPlaybackQueueDepth(nominalSize, nominalMinimum, batchSize, ratio);

        //! THEN the queue is kept as at ratio 1
        EXPECT_EQ(depth.target, nominalSize);
        EXPECT_EQ(depth.minimum, nominalMinimum);
    }
}
}
