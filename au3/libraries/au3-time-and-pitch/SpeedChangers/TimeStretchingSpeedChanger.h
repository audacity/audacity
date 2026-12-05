/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "au3-time-and-pitch/ISpeedChanger.h"

#include <cstddef>
#include <memory>
#include <vector>

namespace staffpad {
class TimeAndPitch;
}

//! Changes the speed by time stretching, so that the pitch stays as it is
class TIME_AND_PITCH_API TimeStretchingSpeedChanger final : public ISpeedChanger
{
public:
    TimeStretchingSpeedChanger(double sampleRate, size_t numChannels);
    ~TimeStretchingSpeedChanger() override;

    void SetSpeed(double speed) override;
    double Speed() const override;
    void Process(const float* const* input, size_t frames, Channels& output) override;
    size_t OutputLatencyFrames(double speed) const override;
    size_t NumFramesHeld() const override;
    size_t MaxPossibleLatency() const override;
    size_t MaxInputFramesWithoutOutput() const override;
    void Reset() override;

private:
    std::unique_ptr<staffpad::TimeAndPitch> mTimeAndPitch;
    std::vector<std::vector<float> > mScratch;
    const double mSampleRate = 44100.0;
    const size_t mNumChannels;
    double mSpeed = 0.0;
};
