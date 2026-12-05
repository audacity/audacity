/*
 * Audacity: A Digital Audio Editor
 */
#include <algorithm>
#include <cmath>
#include <memory>
#include <numbers>
#include <string>
#include <tuple>
#include <vector>

#include <gtest/gtest.h>

#include "au3-audio-devices/VarispeedDevice.h"
#include "au3-time-and-pitch/SpeedChangers/SpeedChangerSwitch.h"

#include "fakespeedchanger.h"

namespace au::au3audio {
namespace {
constexpr double sampleRate = 44100.0;
constexpr unsigned long deviceBufferSize = 512;
//! For the tests that tell each frame that plays
constexpr double noCrossfade = 0.0;

//! With fake speed changers for the other speeds
std::shared_ptr<SpeedChangerSwitch> makeSpeedChangerSwitch(FakeSpeedChangers& speedChangers, size_t numChannels, bool preservesPitch)
{
    auto speedChangerSwitch = std::make_shared<SpeedChangerSwitch>(speedChangers.factory(), noCrossfade);
    speedChangerSwitch->Prepare(sampleRate, numChannels);
    speedChangerSwitch->SetPreservePitch(preservesPitch);
    return speedChangerSwitch;
}

//! Each frame it gives tells its position, counting from 1: nothing it gives is silence
struct CountingEngine {
    size_t numChannels = 2;
    unsigned long long numFramesProduced = 0;
    unsigned long maxNumFramesAsked = 0;
    int numCalls = 0;
    //! After how many frames it says it has finished
    unsigned long long numFramesToPlay = ~0ull;
    int numCallsAfterFinishing = 0;

    static int callback(void* context, const void*, float* output, unsigned long numFrames)
    {
        auto& self = *static_cast<CountingEngine*>(context);
        if (self.numFramesProduced >= self.numFramesToPlay) {
            ++self.numCallsAfterFinishing;
        }
        ++self.numCalls;
        self.maxNumFramesAsked = std::max(self.maxNumFramesAsked, numFrames);
        for (unsigned long i = 0; i < numFrames; ++i) {
            for (size_t c = 0; c < self.numChannels; ++c) {
                output[i * self.numChannels + c] = frameAt(self.numFramesProduced + i + 1);
            }
        }
        self.numFramesProduced += numFrames;
        return self.numFramesProduced >= self.numFramesToPlay ? 1 : 0;
    }
};

struct PlayedPositions {
    //! The positions of the frames of the engine that the device played, or 0 for silence, or less for a priming frame
    std::vector<long long> positions;
    int result = 0;
};

//! Until the device says to stop, at most. Also expects every channel to play the same.
PlayedPositions play(VarispeedDevice& device, CountingEngine& engine, int numDeviceCallbacks, unsigned long bufferSize = deviceBufferSize)
{
    PlayedPositions played;
    bool channelsPlayTheSame = true;
    std::vector<float> output(bufferSize * engine.numChannels);
    for (int i = 0; i < numDeviceCallbacks && played.result == 0; ++i) {
        played.result = device.Process(nullptr, output.data(), bufferSize, &CountingEngine::callback, &engine);
        for (unsigned long j = 0; j < bufferSize; ++j) {
            played.positions.push_back(positionOf(output[j * engine.numChannels]));
            for (size_t c = 1; c < engine.numChannels; ++c) {
                channelsPlayTheSame = channelsPlayTheSame && output[j * engine.numChannels + c] == output[j * engine.numChannels];
            }
        }
    }
    EXPECT_TRUE(channelsPlayTheSame);
    return played;
}

void append(std::vector<long long>& positions, const PlayedPositions& played)
{
    positions.insert(positions.end(), played.positions.begin(), played.positions.end());
}

constexpr double sineFrequency = 441.0;

//! For the real speed changers, which don't give the frames they took as they were
struct SineEngine {
    size_t numChannels = 2;
    unsigned long long numFramesProduced = 0;

    static int callback(void* context, const void*, float* output, unsigned long numFrames)
    {
        auto& self = *static_cast<SineEngine*>(context);
        for (unsigned long i = 0; i < numFrames; ++i) {
            const auto sample = static_cast<float>(
                0.5 * std::sin(2 * std::numbers::pi * sineFrequency * (self.numFramesProduced + i) / sampleRate));
            for (size_t c = 0; c < self.numChannels; ++c) {
                output[i * self.numChannels + c] = sample;
            }
        }
        self.numFramesProduced += numFrames;
        return 0;
    }
};

//! The first channel of what the device played
std::vector<float> play(VarispeedDevice& device, SineEngine& engine, int numDeviceCallbacks)
{
    std::vector<float> firstChannel;
    std::vector<float> output(deviceBufferSize * engine.numChannels);
    for (int i = 0; i < numDeviceCallbacks; ++i) {
        device.Process(nullptr, output.data(), deviceBufferSize, &SineEngine::callback, &engine);
        for (unsigned long j = 0; j < deviceBufferSize; ++j) {
            firstChannel.push_back(output[j * engine.numChannels]);
        }
    }
    return firstChannel;
}

//! By its upward zero crossings, over the second half, where the speed changers have settled
double frequencyOf(const std::vector<float>& samples)
{
    const auto begin = samples.size() / 2;
    int numCrossings = 0;
    for (auto i = begin + 1; i < samples.size(); ++i) {
        if (samples[i - 1] < 0.f && samples[i] >= 0.f) {
            ++numCrossings;
        }
    }
    return numCrossings * sampleRate / (samples.size() - begin);
}
}

class VarispeedDeviceTest_MonoAndStereo : public testing::TestWithParam<size_t /*numChannels*/>
{
protected:
    size_t numChannels() const { return GetParam(); }
};

class VarispeedDeviceTest_MonoAndStereo_StretchingAndResampling : public testing::TestWithParam<std::tuple<size_t /*numChannels*/,
                                                                                                           bool /*preservePitch*/> >
{
protected:
    size_t numChannels() const { return std::get<0>(GetParam()); }
    bool preservesPitch() const { return std::get<1>(GetParam()); }
};

/**
 * With a fake speed changer, which gives the frames it took as they were, and an engine whose frames tell their
 * position: what the device does is known to the frame.
 */

TEST_P(VarispeedDeviceTest_MonoAndStereo, AtSpeedOneTheEngineGetsTheCallbacksOfTheDevice)
{
    constexpr int numDeviceCallbacks = 20;
    constexpr long long numDeviceFrames = numDeviceCallbacks * deviceBufferSize;

    //! GIVEN a device at speed 1, whose speed changer gives what it takes then
    FakeSpeedChangers speedChangers;
    VarispeedDevice device { makeSpeedChangerSwitch(speedChangers, numChannels(), true) };
    device.Prepare(sampleRate, numChannels());
    CountingEngine engine { numChannels() };

    //! WHEN it plays
    const PlayedPositions played = play(device, engine, numDeviceCallbacks);

    //! THEN the engine gets as many callbacks as the device gives, of as many frames
    EXPECT_EQ(engine.numCalls, numDeviceCallbacks);
    EXPECT_EQ(engine.numFramesProduced, numDeviceFrames);
    EXPECT_EQ(device.ClockRatio(), 1.0);
    //! THEN what plays is what the engine gave, as it gave it
    for (size_t i = 0; i < played.positions.size(); ++i) {
        ASSERT_EQ(played.positions[i], static_cast<long long>(i) + 1) << "frame " << i;
    }
    EXPECT_EQ(device.NumEngineFramesHeld(), 0.0);
    EXPECT_EQ(speedChangers.resampling->numFramesTaken(), 0);
    EXPECT_EQ(speedChangers.timeStretching->numFramesTaken(), 0);
}

namespace {
//! Tells what it was called with
struct WitnessEngine {
    const void* input = nullptr;
    float* output = nullptr;
    unsigned long numFrames = 0;
    int numCalls = 0;
    int result = 0;

    static int callback(void* context, const void* input, float* output, unsigned long numFrames)
    {
        auto& self = *static_cast<WitnessEngine*>(context);
        self.input = input;
        self.output = output;
        self.numFrames = numFrames;
        ++self.numCalls;
        return self.result;
    }
};
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, AtSpeedOneTheEngineGetsWhatTheDeviceRecorded)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 256;

    //! GIVEN a device at speed 1
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
    VarispeedDevice device { speedChanger };
    device.Prepare(sampleRate, numChannels());
    WitnessEngine engine;

    //! WHEN the device calls back with what it recorded
    const std::vector<short> input(deviceBufferSize);
    std::vector<float> output(deviceBufferSize * numChannels());
    device.Process(input.data(), output.data(), deviceBufferSize, &WitnessEngine::callback, &engine);

    //! THEN the engine gets it as it is, and gives to the device
    EXPECT_EQ(engine.numCalls, 1);
    EXPECT_EQ(engine.input, input.data());
    EXPECT_EQ(engine.output, output.data());
    EXPECT_EQ(engine.numFrames, deviceBufferSize);
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, WithWhatTheDeviceRecordedTheSpeedIsOne)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 256;

    //! GIVEN a device at another speed than 1
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
    VarispeedDevice device { speedChanger };
    device.SetSpeed(2.0);
    device.Prepare(sampleRate, numChannels());

    //! WHEN the device calls back with what it recorded
    WitnessEngine engine;
    const std::vector<short> input(deviceBufferSize);
    std::vector<float> output(deviceBufferSize * numChannels());
    device.Process(input.data(), output.data(), deviceBufferSize, &WitnessEngine::callback, &engine);

    //! THEN the engine gets the callback as it is: recording at another speed isn't supported yet
    EXPECT_EQ(engine.numCalls, 1);
    EXPECT_EQ(engine.input, input.data());
    EXPECT_EQ(engine.output, output.data());
    EXPECT_EQ(engine.numFrames, deviceBufferSize);
    EXPECT_EQ(device.ClockRatio(), 1.0);
    EXPECT_EQ(device.NumEngineFramesHeld(), 0.0);
    EXPECT_EQ(speedChanger->numFramesTaken(), 0);
}

TEST(VarispeedDeviceTest, AStreamThatPlaysNothingIsOnlyPassedAlong)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 256;
    constexpr size_t noChannels = 0;

    //! GIVEN a device for a stream that only records
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(2, fakeLatency, fakeBurstSize);
    VarispeedDevice device { speedChanger };
    device.Prepare(sampleRate, noChannels);

    //! WHEN the device calls back with only what it recorded
    WitnessEngine engine;
    engine.result = 1;
    const std::vector<short> input(deviceBufferSize);
    const int result = device.Process(input.data(), nullptr, deviceBufferSize, &WitnessEngine::callback, &engine);

    //! THEN the engine gets that, and the device what the engine returns
    EXPECT_EQ(engine.numCalls, 1);
    EXPECT_EQ(engine.input, input.data());
    EXPECT_EQ(engine.output, nullptr);
    EXPECT_EQ(engine.numFrames, deviceBufferSize);
    EXPECT_EQ(result, 1);
    EXPECT_EQ(device.NumEngineFramesHeld(), 0.0);
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, WhatPlaysIsWhatTheEngineGaveJustFasterOrSlower)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 256;
    constexpr int numDeviceCallbacks = 20;

    for (const double speed : { 0.25, 0.5, 1.5, 2.0, 3.0 }) {
        SCOPED_TRACE(testing::Message() << "speed " << speed);
        //! GIVEN a device at another speed
        const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
        VarispeedDevice device { speedChanger };
        device.SetSpeed(speed);
        device.Prepare(sampleRate, numChannels());
        CountingEngine engine { numChannels() };

        //! WHEN it plays
        const PlayedPositions played = play(device, engine, numDeviceCallbacks);

        //! THEN each frame that plays is `speed` frames of the engine further than the one before
        for (size_t i = 0; i < played.positions.size(); ++i) {
            ASSERT_EQ(played.positions[i], 1 + static_cast<long long>(i * speed)) << "frame " << i;
        }
        EXPECT_EQ(device.ClockRatio(), speed);
    }
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, BurstySpeedChangersDoNotDelayTheSignal)
{
    constexpr size_t fakeLatency = 0;

    //! GIVEN a device at another speed, whose speed changer gives nothing until it took a lot
    constexpr size_t largeBurstSize = 4096;
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, largeBurstSize);
    VarispeedDevice device { speedChanger };
    device.SetSpeed(2.0);
    device.Prepare(sampleRate, numChannels());
    CountingEngine engine { numChannels() };

    //! WHEN it plays for one callback
    const PlayedPositions played = play(device, engine, 1);

    //! THEN that callback isn't silent
    for (size_t i = 0; i < played.positions.size(); ++i) {
        ASSERT_EQ(played.positions[i], 1 + 2 * static_cast<long long>(i)) << "frame " << i;
    }
}

//! If we call the engine with untypically large buffer sizes, it may cause memory allocations.
//! Verify that we don't.
TEST_P(VarispeedDeviceTest_MonoAndStereo, TheEngineIsNeverAskedForMuchAtATime)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 256;
    constexpr unsigned long largeBufferSize = 8192;
    static_assert(largeBufferSize > VarispeedDevice::MaxEngineBlockSize);
    constexpr auto numDeviceCallbacks = 10;

    for (const double speed : { 0.25, 3.0 }) {
        SCOPED_TRACE(testing::Message() << "speed " << speed);
        //! GIVEN a device at another speed
        const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
        VarispeedDevice device { speedChanger };
        device.SetSpeed(speed);
        device.Prepare(sampleRate, numChannels());
        CountingEngine engine { numChannels() };

        //! WHEN it plays to large buffers
        play(device, engine, numDeviceCallbacks, largeBufferSize);

        //! THEN the engine was asked for all of it, in several times
        EXPECT_GT(engine.numFramesProduced, (numDeviceCallbacks * largeBufferSize - 1) * speed);
        EXPECT_LE(engine.maxNumFramesAsked, VarispeedDevice::MaxEngineBlockSize);
    }
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, WhereTheSpeedChangesWhatIsQueuedPlaysAtTheSpeedItWasTakenAt)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 16;
    constexpr unsigned long bufferSize = 4;
    using Positions = std::vector<long long>;

    //! GIVEN a device that plays at twice the speed. The engine is asked for no less than 64 frames at a time, as the
    //! speed changer gives in bursts: more than a callback's worth, of which the 63rd is the last to play
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
    VarispeedDevice device { speedChanger };
    device.SetSpeed(2.0);
    device.Prepare(sampleRate, numChannels());
    CountingEngine engine { numChannels() };
    EXPECT_EQ(play(device, engine, 1, bufferSize).positions, (Positions { 1, 3, 5, 7 }));
    EXPECT_EQ(engine.numFramesProduced, 64);

    //! WHEN the speed changes
    device.SetSpeed(3.0);

    //! THEN what the engine gave already still plays at the speed it was taken at
    EXPECT_EQ(play(device, engine, 1, bufferSize).positions, (Positions { 9, 11, 13, 15 }));
    EXPECT_EQ(play(device, engine, 5, bufferSize).positions.back(), 55);
    EXPECT_EQ(play(device, engine, 1, bufferSize).positions, (Positions { 57, 59, 61, 63 }));
    EXPECT_EQ(engine.numFramesProduced, 64);
    //! THEN what the engine gives from then on plays at the new speed, with nothing dropped nor added
    EXPECT_EQ(play(device, engine, 1, bufferSize).positions, (Positions { 65, 68, 71, 74 }));
    EXPECT_EQ(device.ClockRatio(), 3.0);
}

/**
 * With the switch between speed changers, of which the two that change the speed are fake: speed 1 is its business,
 * but the device is to go along.
 */

TEST_P(VarispeedDeviceTest_MonoAndStereo, BackAtSpeedOneWhatIsQueuedPlaysAtTheSpeedItWasTakenAt)
{
    constexpr int numDeviceCallbacks = 20;
    constexpr long long numDeviceFrames = numDeviceCallbacks * deviceBufferSize;

    //! GIVEN a device that plays at half speed
    FakeSpeedChangers speedChangers;
    VarispeedDevice device { makeSpeedChangerSwitch(speedChangers, numChannels(), true) };
    device.SetSpeed(0.5);
    device.Prepare(sampleRate, numChannels());
    CountingEngine engine { numChannels() };
    std::vector<long long> positions;
    append(positions, play(device, engine, numDeviceCallbacks));
    const auto numFramesGivenAtHalfSpeed = static_cast<long long>(engine.numFramesProduced);

    //! WHEN the speed is 1 again
    device.SetSpeed(1.0);
    append(positions, play(device, engine, numDeviceCallbacks));

    //! THEN each frame given at half speed plays twice, but the last, which the speed changer still held: it holds
    //! less than it gives at a time, each frame being half of one that it took
    constexpr long long maxNumFramesHeld = fakeTimeStretchingBurstSize / 2;
    size_t i = 0;
    for (long long position = 1; position <= numFramesGivenAtHalfSpeed - maxNumFramesHeld; ++position) {
        for (int j = 0; j < 2; ++j, ++i) {
            ASSERT_LT(i, positions.size());
            ASSERT_EQ(positions[i], position) << "frame " << i;
        }
    }
    //! THEN those play once, as does each given after, and there is nothing in between
    for (; i < positions.size(); ++i) {
        const auto step = positions[i] - positions[i - 1];
        ASSERT_GE(step, 0) << "frame " << i;
        ASSERT_LE(step, 1) << "frame " << i;
        if (positions[i - 1] > numFramesGivenAtHalfSpeed) {
            ASSERT_EQ(step, 1) << "frame " << i;
        }
    }
    EXPECT_GT(positions.back(), numFramesGivenAtHalfSpeed);
    EXPECT_EQ(device.ClockRatio(), 1.0);

    //! WHEN it plays on, what was left of the other speed having played
    const auto numFramesGivenBefore = static_cast<long long>(engine.numFramesProduced);
    play(device, engine, numDeviceCallbacks);

    //! THEN the speed changer goes on, at speed 1: the engine gives as much as plays, but for what the speed changer
    //! holds
    EXPECT_NEAR(static_cast<long long>(engine.numFramesProduced) - numFramesGivenBefore, numDeviceFrames,
                fakeTimeStretchingBurstSize);
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, WhereAnotherSpeedChangerTakesOverTheDeviceGoesAlong)
{
    constexpr int numDeviceCallbacks = 40;

    //! GIVEN a device that played at speed 1
    FakeSpeedChangers speedChangers;
    VarispeedDevice device { makeSpeedChangerSwitch(speedChangers, numChannels(), true) };
    device.Prepare(sampleRate, numChannels());
    CountingEngine engine { numChannels() };
    const PlayedPositions playedAtSpeedOne = play(device, engine, numDeviceCallbacks);

    //! WHEN it plays at another speed
    device.SetSpeed(2.0);
    const PlayedPositions played = play(device, engine, numDeviceCallbacks);

    //! THEN what plays goes on at speed 1 while the speed changer starts, and then at that speed: there is neither
    //! silence nor priming frames, and what plays jumps once, where the speed changer takes over
    int numJumps = 0;
    long long last = playedAtSpeedOne.positions.back();
    long long step = 1;
    for (size_t i = 0; i < played.positions.size(); ++i) {
        ASSERT_GT(played.positions[i], 0) << "frame " << i;
        if (played.positions[i] - last != step) {
            ++numJumps;
            step = 2;
        }
        last = played.positions[i];
    }
    EXPECT_EQ(numJumps, 1);
    EXPECT_EQ(step, 2);
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, RealSpeedChangers_WhereTheTimeStretcherStartsNoCallbackTakesMuchMoreFromTheEngine)
{
    for (const double speed : { 0.5, 1.5, 2.0 }) {
        SCOPED_TRACE(testing::Message() << "speed " << speed);

        //! GIVEN a device that plays at speed 1
        const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
        speedChanger->Prepare(sampleRate, numChannels());
        speedChanger->SetPreservePitch(true);
        VarispeedDevice device { speedChanger };
        device.Prepare(sampleRate, numChannels());
        SineEngine engine { numChannels() };
        play(device, engine, 20);

        //! WHEN the speed changes, and the time stretcher starts
        device.SetSpeed(speed);
        std::vector<unsigned long long> numFramesTaken;
        for (int i = 0; i < 200; ++i) {
            const auto numFramesBefore = engine.numFramesProduced;
            play(device, engine, 1);
            numFramesTaken.push_back(engine.numFramesProduced - numFramesBefore);
        }

        //! THEN no callback takes much more from the engine while it starts than once it goes on: the engine may not
        //! have it ready, and the time stretcher may not get through it in time
        const auto mostWhereItStarts = *std::max_element(numFramesTaken.begin(), numFramesTaken.begin() + 100);
        const auto mostWhereItGoesOn = *std::max_element(numFramesTaken.begin() + 100, numFramesTaken.end());
        EXPECT_LE(mostWhereItStarts, 2 * mostWhereItGoesOn);
    }
}

/**
 * With a fake speed changer again.
 */

TEST_P(VarispeedDeviceTest_MonoAndStereo, AFinishedEngineIsHeardToItsEndAndNotCalledAgain)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 256;
    constexpr int numDeviceCallbacks = 200;

    //! GIVEN a device at twice the speed, and an engine that finishes after a while
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
    VarispeedDevice device { speedChanger };
    device.SetSpeed(2.0);
    device.Prepare(sampleRate, numChannels());
    CountingEngine engine { numChannels() };
    engine.numFramesToPlay = 20000;

    //! WHEN it plays until it says to stop
    const PlayedPositions played = play(device, engine, numDeviceCallbacks);

    //! THEN it says what the engine said, which it didn't call again
    EXPECT_EQ(played.result, 1);
    EXPECT_EQ(engine.numCallsAfterFinishing, 0);
    //! THEN every other frame of the engine played, to the last, with only silence after, and not for long
    const size_t numFramesToHear = (engine.numFramesProduced + 1) / 2;
    ASSERT_GE(played.positions.size(), numFramesToHear);
    EXPECT_LT(played.positions.size(), numFramesToHear + 2 * deviceBufferSize);
    for (size_t i = 0; i < played.positions.size(); ++i) {
        ASSERT_EQ(played.positions[i], i < numFramesToHear ? 1 + 2 * static_cast<long long>(i) : 0) << "frame " << i;
    }
}

//! A speed changer may overshoot, as time stretching does, where the engine didn't
TEST_P(VarispeedDeviceTest_MonoAndStereo, WhatTheSpeedChangerGivesIsClampedBeforeItPlays)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 256;

    //! GIVEN a device at another speed, and a speed changer that gives beyond full scale: a fake one, which gives what
    //! it took as it was, of an engine that gives twice full scale, both ways
    struct LoudEngine {
        size_t numChannels = 2;
        unsigned long long numFramesProduced = 0;

        static int callback(void* context, const void*, float* output, unsigned long numFrames)
        {
            auto& self = *static_cast<LoudEngine*>(context);
            for (unsigned long i = 0; i < numFrames; ++i, ++self.numFramesProduced) {
                // Two frames each way, for one of each to be left at twice the speed
                const float sample = self.numFramesProduced % 4 < 2 ? 2.f : -2.f;
                std::fill_n(output + i * self.numChannels, self.numChannels, sample);
            }
            return 0;
        }
    };
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
    VarispeedDevice device { speedChanger };
    device.SetSpeed(2.0);
    device.Prepare(sampleRate, numChannels());
    LoudEngine engine { numChannels() };

    //! WHEN it plays
    std::vector<float> output(deviceBufferSize * numChannels());
    device.Process(nullptr, output.data(), deviceBufferSize, &LoudEngine::callback, &engine);

    //! THEN what plays is at full scale, both ways, and not beyond
    const auto [min, max] = std::minmax_element(output.begin(), output.end());
    EXPECT_EQ(*min, -1.f);
    EXPECT_EQ(*max, 1.f);
}

/**
 * With the real speed changers, and the switch between them: that they and the device go together.
 */

//! Or the time-stretching speed changer wouldn't be as late as it says, which is how much of what it gives is thrown away
TEST_P(VarispeedDeviceTest_MonoAndStereo_StretchingAndResampling, RealSpeedChangers_WhatTheEngineGivesFirstPlaysFirst)
{
    for (const double speed : { 0.5, 2.0, 3.0 }) {
        SCOPED_TRACE(testing::Message() << "speed " << speed);
        //! GIVEN a device at another speed
        const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
        speedChanger->Prepare(sampleRate, numChannels());
        VarispeedDevice device { speedChanger };
        device.SetSpeed(speed);
        speedChanger->SetPreservePitch(preservesPitch());
        device.Prepare(sampleRate, numChannels());
        SineEngine engine { numChannels() };

        //! WHEN it plays for two callbacks: far less than the time stretching is late by
        const std::vector<float> played = play(device, engine, 2);

        //! THEN what the engine gave is heard already
        double sumOfSquares = 0.0;
        for (size_t i = deviceBufferSize / 2; i < played.size(); ++i) {
            sumOfSquares += played[i] * played[i];
        }
        const double rms = std::sqrt(sumOfSquares / (played.size() - deviceBufferSize / 2));
        // That of the sine the engine plays is 0.35
        EXPECT_GT(rms, 0.2);
    }
}

TEST_P(VarispeedDeviceTest_MonoAndStereo_StretchingAndResampling, RealSpeedChangers_ThePitchFollowsTheSpeedUnlessPreserved)
{
    //! GIVEN a device at twice the speed
    const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
    speedChanger->Prepare(sampleRate, numChannels());
    VarispeedDevice device { speedChanger };
    device.SetSpeed(2.0);
    speedChanger->SetPreservePitch(preservesPitch());
    device.Prepare(sampleRate, numChannels());
    SineEngine engine { numChannels() };

    //! WHEN it plays
    const std::vector<float> played = play(device, engine, 200);

    //! THEN the sine of the engine is an octave higher, unless the pitch is preserved
    const auto expectedFrequency = preservesPitch() ? sineFrequency : sineFrequency * 2.0;
    EXPECT_NEAR(frequencyOf(played), expectedFrequency, 0.02 * expectedFrequency);
}

namespace {
//! Mostly silence, with a short burst every two seconds: when each plays tells how late the device is
struct BurstEngine {
    static constexpr long long spacing = 88200;
    static constexpr long long length = 512;
    size_t numChannels = 2;
    long long numFramesProduced = 0;

    static long long centreOfBurst(int index) { return (index + 1) * spacing + length / 2; }

    static int callback(void* context, const void*, float* output, unsigned long numFrames)
    {
        auto& self = *static_cast<BurstEngine*>(context);
        for (unsigned long i = 0; i < numFrames; ++i) {
            const long long position = self.numFramesProduced + i;
            const long long positionInBurst = position % spacing;
            const bool isInBurst = position >= spacing && positionInBurst < length;
            const auto sample = static_cast<float>(
                isInBurst ? 0.5 * std::sin(2 * std::numbers::pi * 1000.0 * positionInBurst / sampleRate) : 0.0);
            for (size_t c = 0; c < self.numChannels; ++c) {
                output[i * self.numChannels + c] = sample;
            }
        }
        self.numFramesProduced += numFrames;
        return 0;
    }
};

//! Where the energy is, in frames, between `begin` and `end`
double centreOfEnergy(const std::vector<float>& samples, long long begin, long long end)
{
    begin = std::max(begin, 0ll);
    end = std::min(end, static_cast<long long>(samples.size()));
    double energy = 0.0;
    double moment = 0.0;
    for (long long i = begin; i < end; ++i) {
        const double power = static_cast<double>(samples[i]) * samples[i];
        energy += power;
        moment += i * power;
    }
    return moment / energy;
}
}

//! For the playback position to follow what is heard
TEST_P(VarispeedDeviceTest_MonoAndStereo, TheDeviceKnowsHowMuchOfWhatTheEngineGaveItStillHolds)
{
    constexpr size_t fakeLatency = 0;
    constexpr size_t fakeBurstSize = 16;
    constexpr unsigned long bufferSize = 4;

    //! GIVEN a device at twice the speed, and an engine that counts what it gave
    const auto speedChanger = std::make_shared<FakeSpeedChanger>(numChannels(), fakeLatency, fakeBurstSize);
    VarispeedDevice device { speedChanger };
    device.SetSpeed(2.0);
    device.Prepare(sampleRate, numChannels());
    CountingEngine engine { numChannels() };
    const auto numEngineFramesHeard = [&] { return engine.numFramesProduced - device.NumEngineFramesHeld(); };

    //! WHEN it plays, the engine giving more at a time than plays
    play(device, engine, 1, bufferSize);
    //! THEN what was heard is what played, each frame that plays being two of the engine
    EXPECT_EQ(engine.numFramesProduced, 64);
    EXPECT_EQ(numEngineFramesHeard(), 2 * 4);

    //! WHEN the speed changes, with frames of the other speed left to play
    device.SetSpeed(3.0);
    play(device, engine, 1, bufferSize);
    //! THEN those count for what they are
    EXPECT_EQ(numEngineFramesHeard(), 2 * 8);

    //! WHEN those have all played, and the first of the new speed
    play(device, engine, 6, bufferSize);
    EXPECT_EQ(numEngineFramesHeard(), 64);
    play(device, engine, 1, bufferSize);
    //! THEN those count for three: to a frame of the engine or two, as each burst begins where the one before ended
    EXPECT_NEAR(numEngineFramesHeard(), 64 + 3 * 4, 2);
}

//! The real speed changers are late by an amount that depends on the speed, and take a while to give what they took
TEST_P(VarispeedDeviceTest_MonoAndStereo, RealSpeedChangers_WhatTheDeviceSaysWasHeardIsWhatWasHeard)
{
    struct Phase {
        double speed;
        bool preservesPitch;
        int numBursts;
    };
    const std::vector<std::vector<Phase> > scenarios {
        { { 0.5, true, 2 }, { 2.0, true, 3 }, { 0.5, true, 2 } },
        { { 0.25, true, 1 }, { 1.0, true, 3 }, { 3.0, true, 3 }, { 1.0, true, 2 } },
        { { 0.5, false, 2 }, { 2.0, false, 3 }, { 1.0, false, 2 }, { 3.0, false, 3 } },
        { { 2.0, true, 2 }, { 2.0, false, 2 }, { 0.5, false, 2 }, { 0.5, true, 2 } },
    };
    for (size_t scenarioIndex = 0; scenarioIndex < scenarios.size(); ++scenarioIndex) {
        const std::vector<Phase>& scenario = scenarios[scenarioIndex];

        //! GIVEN a device, and an engine that gives a burst every two seconds
        const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
        speedChanger->Prepare(sampleRate, numChannels());
        speedChanger->SetPreservePitch(scenario.front().preservesPitch);
        VarispeedDevice device { speedChanger };
        device.SetSpeed(scenario.front().speed);
        device.Prepare(sampleRate, numChannels());
        BurstEngine engine { numChannels() };

        //! WHEN the speed and the speed changer change as it plays
        std::vector<float> played;
        std::vector<double> numEngineFramesHeard;
        std::vector<double> speedOfBurst;
        std::vector<float> output(deviceBufferSize * numChannels());
        for (const Phase& phase : scenario) {
            device.SetSpeed(phase.speed);
            speedChanger->SetPreservePitch(phase.preservesPitch);
            speedOfBurst.insert(speedOfBurst.end(), phase.numBursts, phase.speed);
            // Until halfway between two bursts
            const long long numFramesToGive = speedOfBurst.size() * BurstEngine::spacing + BurstEngine::spacing / 2;
            while (engine.numFramesProduced < numFramesToGive) {
                device.Process(nullptr, output.data(), deviceBufferSize, &BurstEngine::callback, &engine);
                for (unsigned long i = 0; i < deviceBufferSize; ++i) {
                    played.push_back(output[i * numChannels()]);
                }
                numEngineFramesHeard.push_back(engine.numFramesProduced - device.NumEngineFramesHeld());
            }
        }

        //! THEN each burst is heard when the device says it is, to a millisecond
        for (size_t i = 0; i < speedOfBurst.size(); ++i) {
            const auto centre = static_cast<double>(BurstEngine::centreOfBurst(static_cast<int>(i)));
            const auto callback = static_cast<size_t>(
                std::lower_bound(numEngineFramesHeard.begin(), numEngineFramesHeard.end(), centre) - numEngineFramesHeard.begin());
            ASSERT_LT(callback, numEngineFramesHeard.size());
            const double heardBefore = callback == 0 ? 0.0 : numEngineFramesHeard[callback - 1];
            const double whenItSays = (callback + (centre - heardBefore) / (numEngineFramesHeard[callback] - heardBefore))
                                      * deviceBufferSize;
            const auto halfWindow = static_cast<long long>(0.2 * BurstEngine::spacing / std::max(speedOfBurst[i], 1.0));
            const double whenItPlayed = centreOfEnergy(played, static_cast<long long>(whenItSays) - halfWindow,
                                                       static_cast<long long>(whenItSays) + halfWindow);
            EXPECT_NEAR(whenItPlayed, whenItSays, sampleRate / 1000)
                << "scenario " << scenarioIndex << ", burst " << i << " at speed " << speedOfBurst[i];
        }
    }
}

namespace {
//! Of a sine of half scale, around where something changed after `numFramesBefore`
void expectNoClickNorGap(const std::vector<float>& played, size_t numFramesBefore, double highestFrequency)
{
    constexpr double amplitude = 0.5;

    //! THEN no two frames are further apart than those of a sine get, by much
    const size_t begin = numFramesBefore - static_cast<size_t>(0.3 * sampleRate);
    const size_t end = numFramesBefore + static_cast<size_t>(0.6 * sampleRate);
    const double largestStepOfSine = amplitude * 2 * std::numbers::pi * highestFrequency / sampleRate;
    float largestStep = 0.f;
    for (size_t i = begin; i < end; ++i) {
        largestStep = std::max(largestStep, std::abs(played[i] - played[i - 1]));
    }
    EXPECT_LT(largestStep, 1.3 * largestStepOfSine);

    //! THEN it never gets much quieter
    constexpr size_t windowSize = 128;
    double quietest = 1.0;
    for (size_t i = begin; i + windowSize <= end; i += windowSize) {
        double sum = 0.0;
        for (size_t j = i; j < i + windowSize; ++j) {
            sum += static_cast<double>(played[j]) * played[j];
        }
        quietest = std::min(quietest, std::sqrt(sum / windowSize));
    }
    const double steady = amplitude / std::numbers::sqrt2;
    EXPECT_GT(quietest, steady / 4);
}
}

TEST_P(VarispeedDeviceTest_MonoAndStereo_StretchingAndResampling, RealSpeedChangers_ToAndFromSpeedOneThereIsNoClickNorGap)
{
    const std::vector<std::pair<double, double> > speedChanges {
        { 1.0, 2.0 }, { 2.0, 1.0 }, { 1.0, 0.5 }, { 0.5, 1.0 }, { 1.0, 0.25 }, { 0.25, 1.0 }, { 1.0, 3.0 }, { 3.0, 1.0 },
        { 1.01, 1.0 }
    };
    for (const auto& [speedBefore, speedAfter] : speedChanges) {
        SCOPED_TRACE(testing::Message() << "from speed " << speedBefore << " to " << speedAfter);

        //! GIVEN a device that plays a sine
        const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
        speedChanger->Prepare(sampleRate, numChannels());
        speedChanger->SetPreservePitch(preservesPitch());
        VarispeedDevice device { speedChanger };
        device.SetSpeed(speedBefore);
        device.Prepare(sampleRate, numChannels());
        SineEngine engine { numChannels() };
        std::vector<float> played = play(device, engine, 100);
        const size_t numFramesBefore = played.size();

        //! WHEN the speed changes, to 1 or from 1
        device.SetSpeed(speedAfter);
        const std::vector<float> playedAfter = play(device, engine, 100);
        played.insert(played.end(), playedAfter.begin(), playedAfter.end());

        //! THEN around the change, there is no click nor gap
        const double highestFrequency = sineFrequency * (preservesPitch() ? 1.0 : std::max(speedBefore, speedAfter));
        expectNoClickNorGap(played, numFramesBefore, highestFrequency);
    }
}

TEST_P(VarispeedDeviceTest_MonoAndStereo, RealSpeedChangers_WherePitchPreservationChangesThereIsNoClickNorGap)
{
    for (const double speed : { 0.5, 2.0 }) {
        for (const bool preservesPitchBefore : { false, true }) {
            SCOPED_TRACE(testing::Message() << "at speed " << speed << ", pitch preservation " << preservesPitchBefore << " before");

            //! GIVEN a device that plays a sine at another speed
            const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
            speedChanger->Prepare(sampleRate, numChannels());
            speedChanger->SetPreservePitch(preservesPitchBefore);
            VarispeedDevice device { speedChanger };
            device.SetSpeed(speed);
            device.Prepare(sampleRate, numChannels());
            SineEngine engine { numChannels() };
            std::vector<float> played = play(device, engine, 100);
            const size_t numFramesBefore = played.size();

            //! WHEN pitch preservation changes
            speedChanger->SetPreservePitch(!preservesPitchBefore);
            const std::vector<float> playedAfter = play(device, engine, 100);
            played.insert(played.end(), playedAfter.begin(), playedAfter.end());

            //! THEN around the change, there is no click nor gap
            expectNoClickNorGap(played, numFramesBefore, sineFrequency * std::max(speed, 1.0));
        }
    }
}

//! Once the speed was another, one speed changer goes on, whatever the speed
TEST_P(VarispeedDeviceTest_MonoAndStereo, RealSpeedChangers_WhereTheSpeedOfTheTimeStretcherChangesItsLevelStays)
{
    constexpr double amplitude = 0.5;
    constexpr size_t windowSize = 128;

    const std::vector<std::pair<double, double> > speedChanges {
        { 1.5, 1.4 }, { 1.5, 2.0 }, { 1.5, 1.0 }, { 1.01, 1.0 }, { 1.0, 1.01 }, { 1.0, 1.5 }, { 0.5, 0.6 }, { 0.5, 0.25 }, { 0.5, 1.0 },
        { 1.0, 0.5 }, { 0.99, 1.01 }, { 1.01, 0.99 }, { 0.5, 1.5 }, { 1.5, 0.5 }
    };
    for (const auto& [speedBefore, speedAfter] : speedChanges) {
        SCOPED_TRACE(testing::Message() << "from speed " << speedBefore << " to " << speedAfter);

        //! GIVEN a device that plays a sine through a time stretcher: at speed 1, then at another, then at some speed
        const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
        speedChanger->Prepare(sampleRate, numChannels());
        speedChanger->SetPreservePitch(true);
        VarispeedDevice device { speedChanger };
        device.Prepare(sampleRate, numChannels());
        SineEngine engine { numChannels() };
        play(device, engine, 20);
        device.SetSpeed(0.8);
        play(device, engine, 100);
        device.SetSpeed(speedBefore);
        std::vector<float> played = play(device, engine, 100);
        const size_t numFramesBefore = played.size();

        //! WHEN the speed changes
        device.SetSpeed(speedAfter);
        const std::vector<float> playedAfter = play(device, engine, 100);
        played.insert(played.end(), playedAfter.begin(), playedAfter.end());

        //! THEN around the change, it never gets quieter than by a decibel and a half
        double quietest = 1.0;
        for (size_t i = numFramesBefore - 4096; i + windowSize <= numFramesBefore + static_cast<size_t>(0.5 * sampleRate);
             i += windowSize / 4) {
            double sum = 0.0;
            for (size_t j = i; j < i + windowSize; ++j) {
                sum += static_cast<double>(played[j]) * played[j];
            }
            quietest = std::min(quietest, std::sqrt(sum / windowSize));
        }
        EXPECT_GT(20 * std::log10(quietest / (amplitude / std::numbers::sqrt2)), -1.5);
    }
}

INSTANTIATE_TEST_SUITE_P(MonoAndStereo, VarispeedDeviceTest_MonoAndStereo, testing::Values(1u, 2u),
                         [](const testing::TestParamInfo<size_t>& info) { return info.param == 1 ? "Mono" : "Stereo"; });

INSTANTIATE_TEST_SUITE_P(MonoAndStereo, VarispeedDeviceTest_MonoAndStereo_StretchingAndResampling,
                         testing::Combine(testing::Values(1u, 2u), testing::Bool()),
                         [](const testing::TestParamInfo<std::tuple<size_t, bool> >& info) {
    return std::string(std::get<0>(info.param) == 1 ? "Mono" : "Stereo")
           + (std::get<1>(info.param) ? "_TimeStretching" : "_Resampling");
});
}
