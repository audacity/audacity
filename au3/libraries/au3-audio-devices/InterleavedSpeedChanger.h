/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "au3-time-and-pitch/ISpeedChanger.h"

#include <cstddef>
#include <memory>
#include <vector>

/**
 * @brief A speed changer that takes and gives interleaved frames, as audio devices do, where speed changers take and
 * give a buffer per channel.
 */
class InterleavedSpeedChanger final
{
public:
    explicit InterleavedSpeedChanger(std::shared_ptr<ISpeedChanger> speedChanger);

    /**
     * @brief Call before Process, the speed changer being ready for as many channels; allocates.
     * @param maxNumInputFrames the most it will be given at a time
     * @param maxNumOutputFrames the most it is expected to give at a time: more would allocate
     */
    void Prepare(size_t numChannels, size_t maxNumInputFrames, size_t maxNumOutputFrames);
    void Release();

    /**
     * @brief Takes `numFrames` of the input, and appends to the output what is ready by then.
     */
    void Process(const float* input, size_t numFrames, std::vector<float>& output);

    void SetSpeed(double speed);
    double Speed() const;
    size_t NumFramesHeld() const;
    size_t MaxPossibleLatency() const;
    size_t MaxInputFramesWithoutOutput() const;
    void Reset();

private:
    const std::shared_ptr<ISpeedChanger> mSpeedChanger;
    ISpeedChanger::Channels mInput;
    std::vector<const float*> mInputPointers;
    ISpeedChanger::Channels mOutput;
};
