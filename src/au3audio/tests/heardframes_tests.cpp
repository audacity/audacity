/*
 * Audacity: A Digital Audio Editor
 */
#include <chrono>

#include <gtest/gtest.h>

#include "au3audio/internal/heardframes.h"

using namespace std::chrono_literals;

namespace au::au3audio {
namespace {
constexpr double sampleRate = 44100.0;
constexpr unsigned long numDeviceFrames = 441;
constexpr auto durationOfCallback = 10ms;
const std::chrono::steady_clock::time_point someTime { 1s };
}

TEST(HeardFramesTests, WhatWasHeardIsWhatTheEngineGaveLessWhatTheDeviceHolds)
{
    HeardFrames heardFrames;
    heardFrames.reset(sampleRate);

    //! WHEN the engine gave 1000 frames during a callback, of which the device still holds 300
    heardFrames.report(1000, 300, numDeviceFrames, someTime);

    //! THEN 700 were heard, over as long as the callback lasts
    const auto first = heardFrames.next();
    ASSERT_TRUE(first.has_value());
    EXPECT_EQ(first->numSamples, 700);
    EXPECT_EQ(first->dacTime, someTime);
    EXPECT_EQ(first->duration, durationOfCallback);
    EXPECT_FALSE(heardFrames.next().has_value());

    //! WHEN it gave 1000 more during the next, and the device then holds 100
    heardFrames.report(1000, 100, numDeviceFrames, someTime + durationOfCallback);

    //! THEN 1200 more were heard
    const auto second = heardFrames.next();
    ASSERT_TRUE(second.has_value());
    EXPECT_EQ(second->numSamples, 1200);
    EXPECT_EQ(second->dacTime, someTime + durationOfCallback);
}

TEST(HeardFramesTests, NothingIsReportedUntilSomethingMoreWasHeard)
{
    HeardFrames heardFrames;
    heardFrames.reset(sampleRate);

    //! WHEN the device holds all that the engine gave, as a speed changer that starts does
    heardFrames.report(1000, 1000, numDeviceFrames, someTime);
    //! THEN there is nothing to tell
    EXPECT_FALSE(heardFrames.next().has_value());

    //! WHEN some was heard, and then the device says it holds more than what the engine gave since
    heardFrames.report(1000, 1500, numDeviceFrames, someTime);
    heardFrames.report(100, 1700, numDeviceFrames, someTime);
    //! THEN what was heard isn't taken back
    EXPECT_EQ(heardFrames.next()->numSamples, 500);
    EXPECT_FALSE(heardFrames.next().has_value());

    //! WHEN the device has let it all out
    heardFrames.report(0, 0, numDeviceFrames, someTime);
    //! THEN all that the engine gave was heard, and no more
    EXPECT_EQ(heardFrames.next()->numSamples, 2100 - 500);
}

TEST(HeardFramesTests, AStreamThatOpensStartsAnew)
{
    HeardFrames heardFrames;
    heardFrames.reset(sampleRate);
    heardFrames.report(1000, 0, numDeviceFrames, someTime);

    //! WHEN another stream opens
    heardFrames.reset(sampleRate);

    //! THEN what was left to tell of the one before is forgotten
    EXPECT_FALSE(heardFrames.next().has_value());
    heardFrames.report(200, 0, numDeviceFrames, someTime);
    EXPECT_EQ(heardFrames.next()->numSamples, 200);
}
}
