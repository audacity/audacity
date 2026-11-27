/*
 * Audacity: A Digital Audio Editor
 */
#include "ResamplingSpeedChanger.h"

#include "au3-math/Resample.h"

#include <algorithm>
#include <cassert>
#include <cmath>

ResamplingSpeedChanger::ResamplingSpeedChanger(size_t numChannels)
{
    mResamplers.reserve(numChannels);
    for (size_t i = 0; i < numChannels; ++i) {
        mResamplers.push_back(std::make_unique<Resample>(false, 1.0 / MaxSpeed, 1.0 / MinSpeed));
    }
}

ResamplingSpeedChanger::~ResamplingSpeedChanger() = default;

void ResamplingSpeedChanger::SetSpeed(double speed)
{
    mSpeed = std::clamp(speed, MinSpeed, MaxSpeed);
}

double ResamplingSpeedChanger::Speed() const
{
    return mSpeed;
}

void ResamplingSpeedChanger::Process(const float* const* input, size_t frames, Channels& output)
{
    assert(output.size() == mResamplers.size());
    if (frames == 0 || output.size() != mResamplers.size()) {
        return;
    }

    const double factor = 1.0 / mSpeed;
    const size_t capacity = static_cast<size_t>(std::ceil(frames * factor)) + 16;
    const size_t start = output.front().size();

    //! NOTE The channels are given the same input and factor, so they give the same number of frames
    size_t produced = capacity;
    for (size_t channel = 0; channel < mResamplers.size(); ++channel) {
        std::vector<float>& out = output[channel];
        out.resize(start + capacity);

        size_t consumed = 0;
        size_t written = 0;
        while (consumed < frames && written < capacity) {
            const auto [used, made] = mResamplers[channel]->Process(factor, input[channel] + consumed, frames - consumed, false,
                                                                    out.data() + start + written, capacity - written);
            consumed += used;
            written += made;
            if (used == 0 && made == 0) {
                break;
            }
        }
        produced = std::min(produced, written);
    }

    for (std::vector<float>& out : output) {
        out.resize(start + produced);
    }
    // A frame it gives is `speed` frames further into what it took, at the speed it has then
    mNumInputFramesHeld = std::max(0.0, mNumInputFramesHeld + static_cast<double>(frames) - produced * mSpeed);
}

size_t ResamplingSpeedChanger::OutputLatencyFrames(double speed) const
{
    // Found by measuring where a click comes out. It matters to the frame: as much of what this gives first is thrown
    // away as its priming frames, and what the engine gave comes after.
    return speed < 1.0 ? 3 : 2;
}

size_t ResamplingSpeedChanger::NumFramesHeld() const
{
    // Its resamplers take a few hundred frames ahead of what they give, how many depending on the speeds they had.
    // These come out at the speed it has then, whichever it had as it took them: hence counted as they were taken.
    return static_cast<size_t>(std::llround(mNumInputFramesHeld / mSpeed)) + OutputLatencyFrames(mSpeed);
}

size_t ResamplingSpeedChanger::MaxPossibleLatency() const
{
    return OutputLatencyFrames(MinSpeed);
}

size_t ResamplingSpeedChanger::MaxInputFramesWithoutOutput() const
{
    // It gives a frame out for every `speed` that it takes in. Twice that, to be sure
    return static_cast<size_t>(std::ceil(2 * MaxSpeed));
}

void ResamplingSpeedChanger::Reset()
{
    // Its resamplers can't be made to forget: what they hold comes out first, and counts as priming frames
}
