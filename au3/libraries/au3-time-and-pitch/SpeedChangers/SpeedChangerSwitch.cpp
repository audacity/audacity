/*
 * Audacity: A Digital Audio Editor
 */
#include "SpeedChangerSwitch.h"

#include <algorithm>
#include <cassert>
#include <cmath>
#include <numbers>
#include <utility>

namespace {
/**
 * @return how much of what is faded in there is in the frame at `index` of a crossfade of `numFrames`
 */
float CrossfadeWeight(size_t index, size_t numFrames)
{
    const double progress = (static_cast<double>(index) + 0.5) / static_cast<double>(numFrames);
    return static_cast<float>(0.5 - 0.5 * std::cos(std::numbers::pi * progress));
}

void MoveTail(ISpeedChanger::Channels& from, size_t tailStart, ISpeedChanger::Channels& to)
{
    for (size_t i = 0; i < from.size(); ++i) {
        to[i].insert(to[i].end(), from[i].begin() + tailStart, from[i].end());
        from[i].resize(tailStart);
    }
}
}

SpeedChangerSwitch::SpeedChangerSwitch(SpeedChangerFactory speedChangerFactory, double crossfadeSeconds)
    : mSpeedChangerFactory(std::move(speedChangerFactory)), mCrossfadeSeconds(crossfadeSeconds)
{
}

void SpeedChangerSwitch::SetPreservePitch(bool preserve)
{
    mPreservePitch.store(preserve, std::memory_order_relaxed);
}

void SpeedChangerSwitch::Prepare(double sampleRate, size_t numChannels)
{
    Release();

    mPassthroughSpeedChanger = mSpeedChangerFactory(SpeedChangerType::Passthrough, sampleRate, numChannels);
    mResamplingSpeedChanger = mSpeedChangerFactory(SpeedChangerType::Resampling, sampleRate, numChannels);
    mTimeStretchingSpeedChanger = mSpeedChangerFactory(SpeedChangerType::TimeStretching, sampleRate, numChannels);

    mCrossfadeSize = static_cast<size_t>(std::llround(std::max(0.0, mCrossfadeSeconds) * sampleRate));
    for (Lane* lane : { &mCurrent, &mNext }) {
        lane->pendingOutput.assign(numChannels, {});
        for (std::vector<float>& channel : lane->pendingOutput) {
            // More than a speed changer gives while another gives nothing
            channel.reserve(2 * static_cast<size_t>(sampleRate));
        }
    }
}

void SpeedChangerSwitch::Release()
{
    Reset();
    mPassthroughSpeedChanger.reset();
    mResamplingSpeedChanger.reset();
    mTimeStretchingSpeedChanger.reset();
    mCurrent.pendingOutput = {};
    mNext.pendingOutput = {};
    mCrossfadeSize = 0;
}

void SpeedChangerSwitch::SetSpeed(double speed)
{
    mSpeed = speed;
}

double SpeedChangerSwitch::Speed() const
{
    return mSpeed;
}

void SpeedChangerSwitch::Process(const float* const* input, size_t frames, Channels& output)
{
    assert(mPassthroughSpeedChanger && mResamplingSpeedChanger && mTimeStretchingSpeedChanger);

    mWasOnceNotPassthrough |= mSpeed != 1.0;
    ISpeedChanger& wanted = WantedSpeedChanger();
    if (!mCurrent.speedChanger) {
        Start(mCurrent, wanted);
    } else if (!mNext.speedChanger && &wanted != mCurrent.speedChanger) {
        Start(mNext, wanted);
    } else if (&wanted == mCurrent.speedChanger || &wanted == mNext.speedChanger) {
        wanted.SetSpeed(mSpeed);
    }

    const size_t numFramesBefore = output.front().size();
    Feed(mCurrent, input, frames, output);
    if (!mNext.speedChanger) {
        return;
    }

    const size_t numFramesDiscarded = Feed(mNext, input, frames, mNext.pendingOutput);
    // Leave the old changer's output alone until the new one has something to fade in.
    if (mNext.numPrimingFramesToDiscard == 0) {
        const size_t crossfadeStart = std::min(output.front().size(), numFramesBefore + numFramesDiscarded);
        MoveTail(output, crossfadeStart, mCurrent.pendingOutput);
        Crossfade(output);
    }
}

size_t SpeedChangerSwitch::OutputLatencyFrames(double) const
{
    return 0;
}

size_t SpeedChangerSwitch::NumFramesHeld() const
{
    if (!mCurrent.speedChanger) {
        return 0;
    }
    size_t numFramesHeld = mCurrent.speedChanger->NumFramesHeld();
    if (mNext.speedChanger) {
        numFramesHeld += mCurrent.pendingOutput.front().size();
    } else {
        numFramesHeld -= std::min(numFramesHeld, mCurrent.numPrimingFramesToDiscard);
    }
    return static_cast<size_t>(std::llround(numFramesHeld * mCurrent.speedChanger->Speed() / mSpeed));
}

size_t SpeedChangerSwitch::MaxPossibleLatency() const
{
    assert(mResamplingSpeedChanger && mTimeStretchingSpeedChanger);
    return std::max(mResamplingSpeedChanger->MaxPossibleLatency(), mTimeStretchingSpeedChanger->MaxPossibleLatency());
}

void SpeedChangerSwitch::Reset()
{
    mCurrent.Clear();
    mNext.Clear();
    mNumFramesCrossfaded = 0;
}

void SpeedChangerSwitch::Lane::Clear()
{
    speedChanger = nullptr;
    numPrimingFramesToDiscard = 0;
    for (std::vector<float>& channel : pendingOutput) {
        channel.clear();
    }
}

ISpeedChanger& SpeedChangerSwitch::WantedSpeedChanger() const
{
    // Once in a non-passthrough mode, there's no way back to passthrough for the lifetime of the switch.
    // This is to avoid the level dip caused by phase cancellation when crossfading the output of two out-of-sync stretchers.
    if (mSpeed == 1.0 && !mWasOnceNotPassthrough) {
        return *mPassthroughSpeedChanger;
    }
    return mPreservePitch.load(std::memory_order_relaxed) ? *mTimeStretchingSpeedChanger : *mResamplingSpeedChanger;
}

void SpeedChangerSwitch::Start(Lane& lane, ISpeedChanger& speedChanger)
{
    speedChanger.Reset();
    if (&speedChanger != mPassthroughSpeedChanger.get()) {
        speedChanger.SetSpeed(mSpeed);
    }
    lane.speedChanger = &speedChanger;
    lane.numPrimingFramesToDiscard = speedChanger.NumFramesHeld();
}

/**
 * @return how many priming frames were discarded
 */
size_t SpeedChangerSwitch::Feed(Lane& lane, const float* const* input, size_t frames, Channels& output)
{
    const size_t numFramesBefore = output.front().size();
    lane.speedChanger->Process(input, frames, output);
    assert(output.front().size() >= numFramesBefore);
    const size_t numToDiscard = std::min(output.front().size() - numFramesBefore, lane.numPrimingFramesToDiscard);
    for (std::vector<float>& channel : output) {
        const auto begin = channel.begin() + numFramesBefore;
        channel.erase(begin, begin + numToDiscard);
    }
    lane.numPrimingFramesToDiscard -= numToDiscard;
    return numToDiscard;
}

void SpeedChangerSwitch::Crossfade(Channels& output)
{
    const size_t numToCrossfade = std::min({ mCurrent.pendingOutput.front().size(), mNext.pendingOutput.front().size(),
                                             mCrossfadeSize - mNumFramesCrossfaded });
    for (size_t i = 0; i < output.size(); ++i) {
        std::vector<float>& toFadeOut = mCurrent.pendingOutput[i];
        std::vector<float>& toFadeIn = mNext.pendingOutput[i];
        for (size_t j = 0; j < numToCrossfade; ++j) {
            const float weight = CrossfadeWeight(mNumFramesCrossfaded + j, mCrossfadeSize);
            output[i].push_back(toFadeOut[j] * (1.f - weight) + toFadeIn[j] * weight);
        }
        toFadeOut.erase(toFadeOut.begin(), toFadeOut.begin() + numToCrossfade);
        toFadeIn.erase(toFadeIn.begin(), toFadeIn.begin() + numToCrossfade);
    }
    mNumFramesCrossfaded += numToCrossfade;
    if (mNumFramesCrossfaded < mCrossfadeSize || mNext.pendingOutput.front().empty()) {
        return;
    }

    // Crossfade finished: consume the last pending frames.
    for (size_t i = 0; i < output.size(); ++i) {
        output[i].insert(output[i].end(), mNext.pendingOutput[i].begin(), mNext.pendingOutput[i].end());
        mNext.pendingOutput[i].clear();
    }
    std::swap(mCurrent, mNext);
    mNext.Clear();
    mNumFramesCrossfaded = 0;
}
