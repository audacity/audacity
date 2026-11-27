/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "au3-time-and-pitch/ISpeedChanger.h"

#include <cstddef>
#include <memory>
#include <vector>

class Resample;

//! Changes the speed by resampling, so that the pitch changes with it, like a tape played faster or slower
class TIME_AND_PITCH_API ResamplingSpeedChanger final : public ISpeedChanger
{
public:
    explicit ResamplingSpeedChanger(size_t numChannels);
    ~ResamplingSpeedChanger() override;

    void SetSpeed(double speed) override;
    double Speed() const override;
    void Process(const float* const* input, size_t frames, Channels& output) override;
    size_t OutputLatencyFrames(double speed) const override;
    size_t NumFramesHeld() const override;
    size_t MaxPossibleLatency() const override;
    size_t MaxInputFramesWithoutOutput() const override;
    void Reset() override;

private:
    std::vector<std::unique_ptr<Resample> > mResamplers;
    double mSpeed = 1.0;
    //! How many of the frames it took its resamplers didn't give anything for yet
    double mNumInputFramesHeld = 0.0;
};
