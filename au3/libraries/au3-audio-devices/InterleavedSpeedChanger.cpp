/*
 * Audacity: A Digital Audio Editor
 */
#include "InterleavedSpeedChanger.h"

#include <cassert>
#include <utility>

InterleavedSpeedChanger::InterleavedSpeedChanger(std::shared_ptr<ISpeedChanger> speedChanger)
    : mSpeedChanger(std::move(speedChanger))
{
}

void InterleavedSpeedChanger::Prepare(size_t numChannels, size_t maxNumInputFrames, size_t maxNumOutputFrames)
{
    mInput.assign(numChannels, std::vector<float>(maxNumInputFrames));
    mInputPointers.resize(numChannels);
    for (size_t i = 0; i < numChannels; ++i) {
        mInputPointers[i] = mInput[i].data();
    }
    mOutput.assign(numChannels, {});
    for (std::vector<float>& channel : mOutput) {
        channel.reserve(maxNumOutputFrames);
    }
}

void InterleavedSpeedChanger::Release()
{
    mInput = {};
    mInputPointers = {};
    mOutput = {};
}

void InterleavedSpeedChanger::Process(const float* input, size_t numFrames, std::vector<float>& output)
{
    const size_t numChannels = mInput.size();
    if (numChannels == 0) {
        return;
    }
    assert(numFrames <= mInput.front().size());

    for (size_t i = 0; i < numChannels; ++i) {
        float* const channel = mInput[i].data();
        for (size_t j = 0; j < numFrames; ++j) {
            channel[j] = input[j * numChannels + i];
        }
    }

    for (std::vector<float>& channel : mOutput) {
        channel.clear();
    }
    mSpeedChanger->Process(mInputPointers.data(), numFrames, mOutput);

    const size_t numFramesProduced = mOutput.front().size();
    const size_t start = output.size();
    output.resize(start + numFramesProduced * numChannels);
    for (size_t i = 0; i < numChannels; ++i) {
        const std::vector<float>& channel = mOutput[i];
        for (size_t j = 0; j < numFramesProduced; ++j) {
            output[start + j * numChannels + i] = channel[j];
        }
    }
}

void InterleavedSpeedChanger::SetSpeed(double speed)
{
    mSpeedChanger->SetSpeed(speed);
}

double InterleavedSpeedChanger::Speed() const
{
    return mSpeedChanger->Speed();
}

size_t InterleavedSpeedChanger::NumFramesHeld() const
{
    return mSpeedChanger->NumFramesHeld();
}

size_t InterleavedSpeedChanger::MaxPossibleLatency() const
{
    return mSpeedChanger->MaxPossibleLatency();
}

size_t InterleavedSpeedChanger::MaxInputFramesWithoutOutput() const
{
    return mSpeedChanger->MaxInputFramesWithoutOutput();
}

void InterleavedSpeedChanger::Reset()
{
    mSpeedChanger->Reset();
}
