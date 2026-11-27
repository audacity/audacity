/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <cstddef>
#include <vector>

class TIME_AND_PITCH_API ISpeedChanger
{
public:
    using Channels = std::vector<std::vector<float> >;

    virtual ~ISpeedChanger() = default;

    //! Twice as fast at 2, half as fast at 0.5. Must be thread-safe.
    virtual void SetSpeed(double speed) = 0;

    //! That which was set last, within what it can do
    virtual double Speed() const = 0;

    //! Takes `frames` of every channel of the input, and appends to the output what is ready by then.
    virtual void Process(const float* const* input, size_t frames, Channels& output) = 0;

    virtual size_t OutputLatencyFrames(double speed) const = 0;

    //! How many frames it has yet to give for all that it took to be out, at the speed it is at. Its priming frames
    //! are among them: after a reset, it is how many it gives before anything of what it takes next.
    virtual size_t NumFramesHeld() const = 0;

    //! The most it may hold of what it took, at any speed, in frames that it gives: no less than OutputLatencyFrames
    virtual size_t MaxPossibleLatency() const = 0;

    //! The most it may take in between two times that it gives something out
    virtual size_t MaxInputFramesWithoutOutput() const = 0;

    //! Forgets what it took in and didn't give out yet, or has it count as priming frames. Doesn't allocate.
    virtual void Reset() = 0;

protected:
    static constexpr double MinSpeed = 0.01;
    static constexpr double MaxSpeed = 32.0;
};
