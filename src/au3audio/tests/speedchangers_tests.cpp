/*
 * Audacity: A Digital Audio Editor
 */
#include <algorithm>
#include <cmath>
#include <numbers>
#include <vector>

#include <gtest/gtest.h>

#include "au3-time-and-pitch/SpeedChangers/ResamplingSpeedChanger.h"
#include "au3-time-and-pitch/SpeedChangers/TimeStretchingSpeedChanger.h"

namespace au::au3audio {
namespace {
constexpr double sampleRate = 44100.0;
constexpr double toneFrequency = 440.0;
constexpr size_t blockSize = 512;
constexpr size_t toneFrames = 4 * 44100;
constexpr float toneRms = 0.3536f;

float toneAt(const long long position)
{
    return static_cast<float>(0.5 * std::sin(2.0 * std::numbers::pi * toneFrequency * position / sampleRate));
}

std::vector<float> tone(const size_t frames)
{
    std::vector<float> samples(frames);
    for (size_t i = 0; i < frames; ++i) {
        samples[i] = toneAt(static_cast<long long>(i));
    }
    return samples;
}

//! The frequency of a tone in the middle half of the samples, from how often it goes up through zero
double frequencyOf(const std::vector<float>& samples)
{
    const size_t from = samples.size() / 4;
    const size_t to = samples.size() * 3 / 4;
    size_t crossings = 0;
    for (size_t i = from + 1; i < to; ++i) {
        if (samples[i - 1] < 0.0f && samples[i] >= 0.0f) {
            ++crossings;
        }
    }
    return crossings * sampleRate / (to - from);
}

double rmsOf(const std::vector<float>& samples, const size_t from, const size_t count)
{
    double sum = 0.0;
    for (size_t i = from; i < from + count; ++i) {
        sum += samples[i] * samples[i];
    }
    return std::sqrt(sum / count);
}

ISpeedChanger::Channels processed(ISpeedChanger& speedChanger, const std::vector<float>& input, const size_t numChannels)
{
    ISpeedChanger::Channels output(numChannels);
    for (size_t pos = 0; pos < input.size(); pos += blockSize) {
        const std::vector<const float*> channels(numChannels, input.data() + pos);
        speedChanger.Process(channels.data(), std::min(blockSize, input.size() - pos), output);
    }
    return output;
}
}

TEST(SpeedChangersTests, Resampling_TwiceAsFast_GivesHalfTheFramesAnOctaveHigher)
{
    //! GIVEN a resampling speed changer at twice the speed
    ResamplingSpeedChanger speedChanger(2);
    speedChanger.SetSpeed(2.0);

    //! WHEN it is given a tone
    const ISpeedChanger::Channels output = processed(speedChanger, tone(toneFrames), 2);

    //! THEN it gives half as many frames, an octave higher
    EXPECT_EQ(output[0].size(), output[1].size());
    EXPECT_NEAR(static_cast<double>(output[0].size()), toneFrames / 2.0, 2048.0);
    EXPECT_NEAR(frequencyOf(output[0]), toneFrequency * 2.0, toneFrequency * 0.02);
}

TEST(SpeedChangersTests, Resampling_HalfAsFast_GivesTwiceTheFramesAnOctaveLower)
{
    //! GIVEN a resampling speed changer at half the speed
    ResamplingSpeedChanger speedChanger(1);
    speedChanger.SetSpeed(0.5);

    //! WHEN it is given a tone
    const ISpeedChanger::Channels output = processed(speedChanger, tone(toneFrames), 1);

    //! THEN it gives twice as many frames, an octave lower
    EXPECT_NEAR(static_cast<double>(output[0].size()), toneFrames * 2.0, 2048.0);
    EXPECT_NEAR(frequencyOf(output[0]), toneFrequency / 2.0, toneFrequency * 0.02);
}

//! Or what is thrown away as its priming frames would be too little, or what the engine gave
TEST(SpeedChangersTests, Resampling_AtAnySpeed_IsAsLateAsItSays)
{
    for (const double speed : { 0.01, 0.05, 0.25, 0.5, 1.5, 2.0, 3.0, 32.0 }) {
        //! GIVEN a resampling speed changer at some speed
        ResamplingSpeedChanger speedChanger(1);
        speedChanger.SetSpeed(speed);

        //! WHEN it is given a click
        std::vector<float> click(64 * blockSize, 0.0f);
        click[0] = 1.0f;
        const ISpeedChanger::Channels output = processed(speedChanger, click, 1);

        //! THEN the click comes out as late as the speed changer says it is
        const auto peak = std::max_element(output[0].begin(), output[0].end(), [](const float a, const float b) {
            return std::abs(a) < std::abs(b);
        });
        EXPECT_EQ(static_cast<size_t>(peak - output[0].begin()), speedChanger.OutputLatencyFrames(speed)) << "speed " << speed;
    }
}

TEST(SpeedChangersTests, TimeStretching_TwiceAsFast_GivesHalfTheFramesAtTheSamePitch)
{
    //! GIVEN a time-stretching speed changer at twice the speed
    TimeStretchingSpeedChanger speedChanger(sampleRate, 2);
    speedChanger.SetSpeed(2.0);

    //! WHEN it is given a tone
    const ISpeedChanger::Channels output = processed(speedChanger, tone(toneFrames), 2);

    //! THEN it gives half as many frames, at the same pitch
    EXPECT_EQ(output[0].size(), output[1].size());
    EXPECT_NEAR(static_cast<double>(output[0].size()), toneFrames / 2.0, 8192.0);
    EXPECT_NEAR(frequencyOf(output[0]), toneFrequency, toneFrequency * 0.02);
}

TEST(SpeedChangersTests, TimeStretching_HalfAsFast_GivesTwiceTheFramesAtTheSamePitch)
{
    //! GIVEN a time-stretching speed changer at half the speed
    TimeStretchingSpeedChanger speedChanger(sampleRate, 1);
    speedChanger.SetSpeed(0.5);

    //! WHEN it is given a tone
    const ISpeedChanger::Channels output = processed(speedChanger, tone(toneFrames), 1);

    //! THEN it gives twice as many frames, at the same pitch
    EXPECT_NEAR(static_cast<double>(output[0].size()), toneFrames * 2.0, 16384.0);
    EXPECT_NEAR(frequencyOf(output[0]), toneFrequency, toneFrequency * 0.02);
}

TEST(SpeedChangersTests, TimeStretching_AtAnySpeed_IsAsLoudAsWhatItTakes)
{
    for (const double speed : { 0.5, 2.0 }) {
        //! GIVEN a time-stretching speed changer at some speed
        TimeStretchingSpeedChanger speedChanger(sampleRate, 1);
        speedChanger.SetSpeed(speed);

        //! WHEN it is given a tone
        const ISpeedChanger::Channels output = processed(speedChanger, tone(toneFrames), 1);

        //! THEN what it gives is as loud
        EXPECT_NEAR(rmsOf(output[0], output[0].size() / 2, 8192), toneRms, toneRms * 0.01) << "speed " << speed;
    }
}
}
