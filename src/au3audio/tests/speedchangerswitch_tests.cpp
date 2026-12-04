/*
 * Audacity: A Digital Audio Editor
 */
#include <cmath>
#include <memory>
#include <string>
#include <tuple>
#include <vector>

#include <gtest/gtest.h>

#include "au3-time-and-pitch/SpeedChangers/SpeedChangerSwitch.h"

#include "fakespeedchanger.h"

namespace au::au3audio {
namespace {
constexpr double sampleRate = 44100.0;
constexpr size_t blockSize = 512;
//! For the tests that tell each frame that it gives
constexpr double noCrossfade = 0.0;

//! Gives a speed changer frames that tell their position, block after block, and keeps what it gives
struct Feeder {
    ISpeedChanger& speedChanger;
    size_t numChannels;
    unsigned long long numFramesFed = 0;
    ISpeedChanger::Channels output = ISpeedChanger::Channels(numChannels);

    void feed(int numBlocks)
    {
        std::vector<float> block(blockSize);
        const std::vector<const float*> channels(numChannels, block.data());
        for (int i = 0; i < numBlocks; ++i) {
            for (size_t j = 0; j < blockSize; ++j) {
                block[j] = frameAt(numFramesFed + j + 1);
            }
            speedChanger.Process(channels.data(), blockSize, output);
            numFramesFed += blockSize;
        }
    }

    //! The positions of the frames it gave, or 0 for silence, or less for a priming frame. Also expects every channel to
    //! have been given the same.
    std::vector<long long> positions() const
    {
        std::vector<long long> positions;
        for (const float frame : output[0]) {
            positions.push_back(positionOf(frame));
        }
        for (const std::vector<float>& channel : output) {
            EXPECT_EQ(channel, output[0]);
        }
        return positions;
    }
};
}

class SpeedChangerSwitchTest_MonoAndStereo : public testing::TestWithParam<size_t /*numChannels*/>
{
protected:
    size_t numChannels() const { return GetParam(); }
};

class SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling : public testing::TestWithParam<std::tuple<size_t /*numChannels*/,
                                                                                                              bool /*preservePitch*/> >
{
protected:
    size_t numChannels() const { return std::get<0>(GetParam()); }
    bool preservesPitch() const { return std::get<1>(GetParam()); }
};

TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, PitchPreservationSaysWhichSpeedChangerChangesTheSpeed)
{
    //! GIVEN a switch
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
    speedChangerSwitch.SetPreservePitch(preservesPitch());
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    speedChangerSwitch.SetSpeed(2.0);
    Feeder feeder { speedChangerSwitch, numChannels() };

    //! WHEN it is given frames
    feeder.feed(20);

    //! THEN all of them went to the time-stretching speed changer if the pitch is preserved, else to the resampling one
    const auto& used = preservesPitch() ? *speedChangers.timeStretching : *speedChangers.resampling;
    const auto& unused = preservesPitch() ? *speedChangers.resampling : *speedChangers.timeStretching;
    EXPECT_EQ(used.numFramesTaken(), feeder.numFramesFed);
    EXPECT_EQ(unused.numFramesTaken(), 0);
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, WhatItGivesFirstIsWhatItTookFirst)
{
    for (const double speed : { 0.25, 0.5, 1.5, 2.0, 3.0 }) {
        SCOPED_TRACE(testing::Message() << "speed " << speed);
        //! GIVEN a switch, whose speed changers are late
        FakeSpeedChangers speedChangers;
        SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
        speedChangerSwitch.SetPreservePitch(preservesPitch());
        speedChangerSwitch.Prepare(sampleRate, numChannels());
        speedChangerSwitch.SetSpeed(speed);
        Feeder feeder { speedChangerSwitch, numChannels() };

        //! WHEN it is given frames
        feeder.feed(40);

        //! THEN it gives none of the priming frames of its speed changer: each frame is `speed` frames further than the one
        //! before, from the first that it took
        const auto positions = feeder.positions();
        ASSERT_GT(positions.size(), 1000u);
        for (size_t i = 0; i < positions.size(); ++i) {
            ASSERT_EQ(positions[i], 1 + static_cast<long long>(i * speed)) << "frame " << i;
        }
        EXPECT_EQ(speedChangerSwitch.OutputLatencyFrames(speed), 0);
    }
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo, WhereASpeedChangerTakesOverWhatItGivesJumpsOnce)
{
    constexpr int speed = 2;

    //! GIVEN a switch that was given frames at twice the speed, which it resampled
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    speedChangerSwitch.SetSpeed(speed);
    Feeder feeder { speedChangerSwitch, numChannels() };
    feeder.feed(40);

    for (const bool preservesPitch : { true, false }) {
        SCOPED_TRACE(testing::Message() << "pitch preservation " << preservesPitch);
        const size_t numFramesGivenBefore = feeder.output[0].size();

        //! WHEN pitch preservation changes
        speedChangerSwitch.SetPreservePitch(preservesPitch);
        feeder.feed(40);

        //! THEN what it gives goes on at that speed, with neither silence nor priming frames, but once, where the other
        //! speed changer takes over: the two are not as late as each other
        const auto positions = feeder.positions();
        int numJumps = 0;
        for (size_t i = numFramesGivenBefore; i < positions.size(); ++i) {
            ASSERT_GT(positions[i], 0) << "frame " << i;
            numJumps += positions[i] - positions[i - 1] != speed;
        }
        EXPECT_EQ(numJumps, 1);
    }
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, ASpeedChangerThatIsToTakeOverOnlyTakesWhatTheSwitchTakes)
{
    //! GIVEN a switch that was given frames at twice the speed
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
    speedChangerSwitch.SetPreservePitch(!preservesPitch());
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    speedChangerSwitch.SetSpeed(2.0);
    Feeder feeder { speedChangerSwitch, numChannels() };
    feeder.feed(40);
    const FakeSpeedChanger& next = preservesPitch() ? *speedChangers.timeStretching : *speedChangers.resampling;
    const auto numFramesFedBefore = feeder.numFramesFed;
    const auto numFramesTakenBefore = next.numFramesTaken();

    //! WHEN pitch preservation changes
    speedChangerSwitch.SetPreservePitch(preservesPitch());
    for (int i = 0; i < 40; ++i) {
        const size_t numFramesGivenBefore = feeder.output[0].size();
        feeder.feed(1);

        //! THEN the other speed changer takes what the switch takes, and no more: starting it costs no more than having
        //! it go on
        ASSERT_EQ(next.numFramesTaken() - numFramesTakenBefore, feeder.numFramesFed - numFramesFedBefore);
        //! THEN the switch gives no more at a time than a speed changer does
        ASSERT_LE(feeder.output[0].size() - numFramesGivenBefore, blockSize / 2 + 2 * fakeTimeStretchingBurstSize);
    }
}

//! Passes through whatever the speed: two of these give the same
class SpeedChangerThatPassesThrough final : public ISpeedChanger
{
public:
    void SetSpeed(double) override {}
    double Speed() const override { return 1.0; }
    void Process(const float* const* input, size_t frames, Channels& output) override
    {
        for (size_t i = 0; i < output.size(); ++i) {
            output[i].insert(output[i].end(), input[i], input[i] + frames);
        }
    }

    size_t OutputLatencyFrames(double) const override { return 0; }
    size_t NumFramesHeld() const override { return 0; }
    size_t MaxPossibleLatency() const override { return 0; }
    size_t MaxInputFramesWithoutOutput() const override { return 0; }
    void Reset() override {}
};

TEST_P(SpeedChangerSwitchTest_MonoAndStereo, WhereOneSpeedChangerTakesOverFromAnotherThatGivesTheSameNothingChanges)
{
    //! GIVEN a switch that crossfades, between speed changers that all give what they take as they take it
    SpeedChangerSwitch speedChangerSwitch { [](SpeedChangerType, double, size_t) -> std::unique_ptr<ISpeedChanger> {
            return std::make_unique<SpeedChangerThatPassesThrough>();
        } };
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    ISpeedChanger::Channels output(numChannels());
    std::vector<float> taken;

    //! WHEN one takes over from another, again and again, while it is given a sine in blocks of all sizes
    struct Change {
        double speed;
        bool preservesPitch;
    };
    size_t numBlocks = 0;
    for (const Change& change : { Change { 1.0, false }, { 2.0, false }, { 2.0, true }, { 0.5, true }, { 0.5, false },
                                  { 1.0, true } }) {
        speedChangerSwitch.SetSpeed(change.speed);
        speedChangerSwitch.SetPreservePitch(change.preservesPitch);
        for (int i = 0; i < 300; ++i, ++numBlocks) {
            const size_t numFrames = 1 + (numBlocks * 37) % 700;
            std::vector<float> block(numFrames);
            for (float& frame : block) {
                frame = static_cast<float>(0.5 * std::sin(0.05 * static_cast<double>(taken.size())));
                taken.push_back(frame);
            }
            const std::vector<const float*> channels(numChannels(), block.data());
            speedChangerSwitch.Process(channels.data(), numFrames, output);
        }
    }

    //! THEN it gives what it took: where they crossfade, the two are given frame for frame, and add up to what either
    //! gives
    for (const std::vector<float>& channel : output) {
        ASSERT_EQ(channel.size(), taken.size());
        for (size_t i = 0; i < channel.size(); ++i) {
            ASSERT_NEAR(channel[i], taken[i], 1e-6) << "frame " << i;
        }
    }
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, AfterAResetItStartsAnew)
{
    //! GIVEN a switch that was given frames
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
    speedChangerSwitch.SetPreservePitch(preservesPitch());
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    speedChangerSwitch.SetSpeed(2.0);
    Feeder feeder { speedChangerSwitch, numChannels() };
    feeder.feed(20);
    const auto numFramesFedBefore = static_cast<long long>(feeder.numFramesFed);

    //! WHEN it is reset, and given more
    speedChangerSwitch.Reset();
    feeder.output = ISpeedChanger::Channels(numChannels());
    feeder.feed(40);

    //! THEN what it gives first is what it took first since: nothing of what it held, and no priming frames
    const auto positions = feeder.positions();
    ASSERT_GT(positions.size(), 1000u);
    for (size_t i = 0; i < positions.size(); ++i) {
        ASSERT_EQ(positions[i], numFramesFedBefore + 1 + 2 * static_cast<long long>(i)) << "frame " << i;
    }
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, AtSpeedOneItGivesWhatItTakesAsItTakesIt)
{
    //! GIVEN a switch at speed 1
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory() };
    speedChangerSwitch.SetPreservePitch(preservesPitch());
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    Feeder feeder { speedChangerSwitch, numChannels() };

    for (int i = 0; i < 20; ++i) {
        //! WHEN it is given frames
        feeder.feed(1);

        //! THEN it has given them all
        ASSERT_EQ(feeder.output[0].size(), feeder.numFramesFed);
        ASSERT_EQ(speedChangerSwitch.NumFramesHeld(), 0);
        ASSERT_EQ(speedChangerSwitch.MaxInputFramesWithoutOutput(), 0);
    }
    //! THEN as they were, and its other speed changers took nothing
    const auto positions = feeder.positions();
    for (size_t i = 0; i < positions.size(); ++i) {
        ASSERT_EQ(positions[i], static_cast<long long>(i) + 1) << "frame " << i;
    }
    EXPECT_EQ(speedChangers.resampling->numFramesTaken(), 0);
    EXPECT_EQ(speedChangers.timeStretching->numFramesTaken(), 0);
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, NothingIsDroppedNorAddedWhereTheSpeedBecomesOneOrAnother)
{
    //! GIVEN a switch
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
    speedChangerSwitch.SetPreservePitch(preservesPitch());
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    Feeder feeder { speedChangerSwitch, numChannels() };

    //! WHEN the speed becomes 1, and another, again and again
    constexpr int maxSpeed = 3;
    for (const int speed : { 2, 1, 3, 1, 1, 2, 1 }) {
        speedChangerSwitch.SetSpeed(speed);
        feeder.feed(40);
    }

    //! THEN what it gives only goes forward through what it took, with neither silence nor priming frames
    const auto positions = feeder.positions();
    ASSERT_EQ(positions.front(), 1);
    for (size_t i = 1; i < positions.size(); ++i) {
        // Where the speed changes, the one that stops may have taken a frame or two that it wouldn't have given yet
        const auto step = positions[i] - positions[i - 1];
        ASSERT_GE(step, 1) << "frame " << i;
        ASSERT_LE(step, maxSpeed + 1) << "frame " << i;
    }
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, OnceTheSpeedWasAnotherItNeverPassesThroughAgain)
{
    //! GIVEN a switch that was given frames at speed 1, and then at twice the speed
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
    speedChangerSwitch.SetPreservePitch(preservesPitch());
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    Feeder feeder { speedChangerSwitch, numChannels() };
    feeder.feed(20);
    speedChangerSwitch.SetSpeed(2.0);
    feeder.feed(20);
    const FakeSpeedChanger& speedChanger = preservesPitch() ? *speedChangers.timeStretching : *speedChangers.resampling;
    const auto numFramesTakenBefore = speedChanger.numFramesTaken();

    //! WHEN the speed is 1 again
    speedChangerSwitch.SetSpeed(1.0);
    feeder.feed(20);

    //! THEN the speed changer it had goes on, at speed 1: there is no handover to hear
    EXPECT_EQ(speedChanger.numFramesTaken() - numFramesTakenBefore, 20 * blockSize);
    EXPECT_EQ(speedChanger.Speed(), 1.0);

    //! WHEN it is reset, and given more
    speedChangerSwitch.Reset();
    feeder.feed(20);

    //! THEN that speed changer starts anew, at speed 1 still: it doesn't pass through
    EXPECT_EQ(speedChanger.numFramesTaken() - numFramesTakenBefore, 40 * blockSize);

    //! WHEN it is prepared again, as for another stream, and given more
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    feeder.feed(20);

    //! THEN it doesn't pass through either: the speed changer it now has for that took it all
    const FakeSpeedChanger& speedChangerAfter = preservesPitch() ? *speedChangers.timeStretching : *speedChangers.resampling;
    EXPECT_EQ(speedChangerAfter.numFramesTaken(), 20 * blockSize);
}

//! As when the speed is dragged across 1
TEST_P(SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling, NothingIsDroppedNorAddedWhereTheSpeedIsOneForAMoment)
{
    //! GIVEN a switch that was given frames at twice the speed
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory(), noCrossfade };
    speedChangerSwitch.SetPreservePitch(preservesPitch());
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    speedChangerSwitch.SetSpeed(2.0);
    Feeder feeder { speedChangerSwitch, numChannels() };
    feeder.feed(20);

    //! WHEN the speed is 1 for a moment, and then what it was again
    speedChangerSwitch.SetSpeed(1.0);
    feeder.feed(1);
    speedChangerSwitch.SetSpeed(2.0);
    feeder.feed(20);

    //! THEN what it gives only goes forward through what it took, with neither silence nor priming frames
    const auto positions = feeder.positions();
    ASSERT_GT(positions.size(), 1000u);
    ASSERT_EQ(positions.front(), 1);
    for (size_t i = 1; i < positions.size(); ++i) {
        const auto step = positions[i] - positions[i - 1];
        ASSERT_GE(step, 1) << "frame " << i;
        ASSERT_LE(step, 2) << "frame " << i;
    }
}

TEST_P(SpeedChangerSwitchTest_MonoAndStereo, WhereItGoesFromOneSpeedChangerToAnotherTheyCrossfade)
{
    constexpr float level = 0.5f;

    //! GIVEN a switch that crossfades, and is given the same frame again and again
    FakeSpeedChangers speedChangers;
    SpeedChangerSwitch speedChangerSwitch { speedChangers.factory() };
    speedChangerSwitch.Prepare(sampleRate, numChannels());
    const std::vector<float> block(blockSize, level);
    const std::vector<const float*> channels(numChannels(), block.data());
    ISpeedChanger::Channels output(numChannels());

    //! WHEN the speed and pitch preservation change again and again
    struct Change {
        double speed;
        bool preservesPitch;
    };
    for (const Change& change : { Change { 1.0, false }, { 2.0, true }, { 2.0, false }, { 1.0, false }, { 0.5, false }, { 0.5, true },
                                  { 1.0, true }, { 3.0, true } }) {
        speedChangerSwitch.SetSpeed(change.speed);
        speedChangerSwitch.SetPreservePitch(change.preservesPitch);
        for (int i = 0; i < 40; ++i) {
            speedChangerSwitch.Process(channels.data(), blockSize, output);
        }
    }

    //! THEN that frame is all that it gives: what fades out and what fades in add up, and nothing else gets in
    ASSERT_GT(output[0].size(), 1000u);
    for (const std::vector<float>& channel : output) {
        for (size_t i = 0; i < channel.size(); ++i) {
            ASSERT_NEAR(channel[i], level, 1e-6) << "frame " << i;
        }
    }
}

INSTANTIATE_TEST_SUITE_P(MonoAndStereo, SpeedChangerSwitchTest_MonoAndStereo, testing::Values(1u, 2u),
                         [](const testing::TestParamInfo<size_t>& info) { return info.param == 1 ? "Mono" : "Stereo"; });

INSTANTIATE_TEST_SUITE_P(MonoAndStereo, SpeedChangerSwitchTest_MonoAndStereo_StretchingAndResampling,
                         testing::Combine(testing::Values(1u, 2u), testing::Bool()),
                         [](const testing::TestParamInfo<std::tuple<size_t, bool> >& info) {
    return std::string(std::get<0>(info.param) == 1 ? "Mono" : "Stereo")
           + (std::get<1>(info.param) ? "_TimeStretching" : "_Resampling");
});
}
