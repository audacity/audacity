/*
 * Audacity: A Digital Audio Editor
 */
#include "PassthroughSpeedChanger.h"

#include <cassert>

void PassthroughSpeedChanger::SetSpeed(double speed)
{
    assert(speed == 1.0);
    (void)speed;
}

double PassthroughSpeedChanger::Speed() const
{
    return 1.0;
}

void PassthroughSpeedChanger::Process(const float* const* input, size_t frames, Channels& output)
{
    for (size_t i = 0; i < output.size(); ++i) {
        output[i].insert(output[i].end(), input[i], input[i] + frames);
    }
}

size_t PassthroughSpeedChanger::OutputLatencyFrames(double) const
{
    return 0;
}

size_t PassthroughSpeedChanger::NumFramesHeld() const
{
    return 0;
}

size_t PassthroughSpeedChanger::MaxPossibleLatency() const
{
    return 0;
}

size_t PassthroughSpeedChanger::MaxInputFramesWithoutOutput() const
{
    return 0;
}

void PassthroughSpeedChanger::Reset()
{
}
