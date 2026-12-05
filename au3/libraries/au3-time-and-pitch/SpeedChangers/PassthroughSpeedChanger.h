/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "au3-time-and-pitch/ISpeedChanger.h"

//! Speed 1: gives what it takes, as it is and as it takes it
class TIME_AND_PITCH_API PassthroughSpeedChanger final : public ISpeedChanger
{
public:
    void SetSpeed(double speed) override;
    double Speed() const override;
    void Process(const float* const* input, size_t frames, Channels& output) override;
    size_t OutputLatencyFrames(double speed) const override;
    size_t NumFramesHeld() const override;
    size_t MaxPossibleLatency() const override;
    size_t MaxInputFramesWithoutOutput() const override;
    void Reset() override;
};
