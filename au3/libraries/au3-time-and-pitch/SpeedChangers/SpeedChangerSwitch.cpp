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
//! How much a speed changer that takes over is given before anything of what it gives is kept: about the window of a
//! time stretcher, which fades in over that much
constexpr double warmUpSeconds = 0.1;

/**
 * @return how much of what is faded in there is in the frame at `index` of a crossfade of `numFrames`
 */
float CrossfadeWeight(size_t index, size_t numFrames)
{
    const double progress = (static_cast<double>(index) + 0.5) / static_cast<double>(numFrames);
    return static_cast<float>(0.5 - 0.5 * std::cos(std::numbers::pi * progress));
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

    mNumWarmUpFrames = static_cast<size_t>(std::llround(warmUpSeconds * sampleRate));
    mMaxNumCrossfadeFrames = static_cast<size_t>(std::llround(std::max(0.0, mCrossfadeSeconds) * sampleRate));
    mNextOutput.assign(numChannels, {});
    mOutputToFadeOut.assign(numChannels, {});
    for (Channels* channels : { &mNextOutput, &mOutputToFadeOut }) {
        for (std::vector<float>& channel : *channels) {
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
    mNextOutput = {};
    mOutputToFadeOut = {};
    mNumWarmUpFrames = 0;
    mMaxNumCrossfadeFrames = 0;
}

void SpeedChangerSwitch::SetSpeed(double speed)
{
    mSpeed = speed;
}

double SpeedChangerSwitch::Speed() const
{
    return mSpeed;
}

/**
 * Where another speed changer is wanted, it is given what this takes alongside the one that gives, and takes over
 * once it gives something, with a crossfade: nothing more is asked of it, or of whoever feeds this, than when it goes
 * on.
 *
 * What it gives first is not what the other would have given next: it is as much later or earlier as the two are
 * late by. Where it takes over, that much is heard twice, or not at all.
 */
void SpeedChangerSwitch::Process(const float* const* input, size_t frames, Channels& output)
{
    assert(mPassthroughSpeedChanger && mResamplingSpeedChanger && mTimeStretchingSpeedChanger);

    mSpeedWasAnother |= mSpeed != 1.0;
    ISpeedChanger& wanted = WantedSpeedChanger();
    if (!mSpeedChanger) {
        mSpeedChanger = &wanted;
        Start(wanted);
    } else if (&wanted == mSpeedChanger) {
        if (mNextSpeedChanger && mNumFramesCrossfaded == 0) {
            // It didn't take over yet, and won't. Where they crossfade already, it does, and the other after it.
            mNextSpeedChanger = nullptr;
            mNumFramesToDiscard = 0;
        }
        mSpeedChanger->SetSpeed(mSpeed);
    } else if (mNextSpeedChanger) {
        if (&wanted != mNextSpeedChanger && mNumFramesCrossfaded == 0) {
            mNextSpeedChanger = &wanted;
            Start(wanted);
            mNumFramesToDiscard += static_cast<size_t>(std::llround(mNumWarmUpFrames / mSpeed));
        }
        if (&wanted == mNextSpeedChanger) {
            mNextSpeedChanger->SetSpeed(mSpeed);
        }
    } else if (mNumFramesToDiscard == 0) {
        // One that only just started goes on until it gave something
        mNextSpeedChanger = &wanted;
        Start(wanted);
        mNumFramesToDiscard += static_cast<size_t>(std::llround(mNumWarmUpFrames / mSpeed));
    }

    const size_t numFramesBefore = output.front().size();
    mSpeedChanger->Process(input, frames, output);
    if (!mNextSpeedChanger) {
        Discard(output, numFramesBefore);
        return;
    }

    const size_t numNextFramesBefore = mNextOutput.front().size();
    mNextSpeedChanger->Process(input, frames, mNextOutput);
    const size_t numFramesDiscarded = Discard(mNextOutput, numNextFramesBefore);
    if (mNumFramesToDiscard == 0) {
        // What the one gave while the other still warmed up doesn't fade out: two that give what they take as they
        // take it are then given as one
        const size_t numFramesGiven = output.front().size() - numFramesBefore;
        Crossfade(output, numFramesBefore + std::min(numFramesDiscarded, numFramesGiven));
    }
}

size_t SpeedChangerSwitch::OutputLatencyFrames(double) const
{
    return 0;
}

size_t SpeedChangerSwitch::NumFramesHeld() const
{
    if (!mSpeedChanger) {
        return 0;
    }
    size_t numFramesHeld = mSpeedChanger->NumFramesHeld();
    if (mNextSpeedChanger) {
        numFramesHeld += mOutputToFadeOut.front().size();
    } else {
        numFramesHeld -= std::min(numFramesHeld, mNumFramesToDiscard);
    }
    return static_cast<size_t>(std::llround(numFramesHeld * mSpeedChanger->Speed() / mSpeed));
}

size_t SpeedChangerSwitch::MaxPossibleLatency() const
{
    assert(mResamplingSpeedChanger && mTimeStretchingSpeedChanger);
    return std::max(mResamplingSpeedChanger->MaxPossibleLatency(), mTimeStretchingSpeedChanger->MaxPossibleLatency());
}

size_t SpeedChangerSwitch::MaxInputFramesWithoutOutput() const
{
    assert(mPassthroughSpeedChanger && mResamplingSpeedChanger && mTimeStretchingSpeedChanger);
    const auto most = [](const ISpeedChanger& speedChanger, double speed) {
        // Its priming frames, counted in frames that it takes: what it is late by, or what it still holds if more
        const double numPrimingFrames = std::max(speedChanger.OutputLatencyFrames(speed) * speed,
                                                 speedChanger.NumFramesHeld() * speedChanger.Speed());
        return static_cast<size_t>(std::ceil(numPrimingFrames)) + speedChanger.MaxInputFramesWithoutOutput();
    };
    if (!mSpeedChanger) {
        return most(WantedSpeedChanger(), mSpeed);
    }
    // Where they crossfade, there is something to give once both gave something
    return most(*mSpeedChanger, mSpeedChanger->Speed())
           + (mNextSpeedChanger ? mNextSpeedChanger->MaxInputFramesWithoutOutput() : 0);
}

void SpeedChangerSwitch::Reset()
{
    mSpeedChanger = nullptr;
    mNextSpeedChanger = nullptr;
    mNumFramesToDiscard = 0;
    mNumFramesCrossfaded = 0;
    for (Channels* channels : { &mNextOutput, &mOutputToFadeOut }) {
        for (std::vector<float>& channel : *channels) {
            channel.clear();
        }
    }
}

/**
 * @brief At speed 1 it passes through, but only until the speed was another: back at speed 1, the speed changer it has
 * then goes on, at speed 1. Going back to passing through would be one more handover to hear, each time the speed
 * goes by 1, and once more for each stream that starts at speed 1.
 */
ISpeedChanger& SpeedChangerSwitch::WantedSpeedChanger() const
{
    if (mSpeed == 1.0 && !mSpeedWasAnother) {
        return *mPassthroughSpeedChanger;
    }
    return mPreservePitch.load(std::memory_order_relaxed) ? *mTimeStretchingSpeedChanger : *mResamplingSpeedChanger;
}

/**
 * @brief Has a speed changer start anew, at the speed that was set. Of what it gives, its priming frames are to be
 * thrown away.
 */
void SpeedChangerSwitch::Start(ISpeedChanger& speedChanger)
{
    speedChanger.Reset();
    if (&speedChanger != mPassthroughSpeedChanger.get()) {
        speedChanger.SetSpeed(mSpeed);
    }
    mNumFramesToDiscard = speedChanger.NumFramesHeld();
}

/**
 * @brief What the speed changer that is to take over gave first fades in over what the other gave since `output` had
 * `numFramesBefore`, as far as both gave something. Once that is done, it has taken over: it gives the rest of what
 * it gave, and the other nothing more.
 */
void SpeedChangerSwitch::Crossfade(Channels& output, size_t numFramesBefore)
{
    const size_t numFramesGiven = output.front().size() - numFramesBefore;
    const size_t numToCrossfade = std::min({ mOutputToFadeOut.front().size() + numFramesGiven, mNextOutput.front().size(),
                                             mMaxNumCrossfadeFrames - mNumFramesCrossfaded });
    for (size_t i = 0; i < output.size(); ++i) {
        std::vector<float>& channel = output[i];
        std::vector<float>& toFadeOut = mOutputToFadeOut[i];
        std::vector<float>& toFadeIn = mNextOutput[i];
        toFadeOut.insert(toFadeOut.end(), channel.begin() + numFramesBefore, channel.end());
        channel.resize(numFramesBefore + numToCrossfade);
        for (size_t j = 0; j < numToCrossfade; ++j) {
            const float weight = CrossfadeWeight(mNumFramesCrossfaded + j, mMaxNumCrossfadeFrames);
            channel[numFramesBefore + j] = toFadeOut[j] * (1.f - weight) + toFadeIn[j] * weight;
        }
        toFadeOut.erase(toFadeOut.begin(), toFadeOut.begin() + numToCrossfade);
        toFadeIn.erase(toFadeIn.begin(), toFadeIn.begin() + numToCrossfade);
    }
    mNumFramesCrossfaded += numToCrossfade;
    if (mNumFramesCrossfaded < mMaxNumCrossfadeFrames || mNextOutput.front().empty()) {
        return;
    }

    for (size_t i = 0; i < output.size(); ++i) {
        output[i].insert(output[i].end(), mNextOutput[i].begin(), mNextOutput[i].end());
        mNextOutput[i].clear();
        mOutputToFadeOut[i].clear();
    }
    mSpeedChanger = mNextSpeedChanger;
    mNextSpeedChanger = nullptr;
    mNumFramesCrossfaded = 0;
}

/**
 * @brief Throws away what is to be of what was given since `output` had `numFramesBefore`.
 * @return how many frames that was
 */
size_t SpeedChangerSwitch::Discard(Channels& output, size_t numFramesBefore)
{
    const size_t numToDiscard = std::min(output.front().size() - numFramesBefore, mNumFramesToDiscard);
    for (std::vector<float>& channel : output) {
        const auto begin = channel.begin() + numFramesBefore;
        channel.erase(begin, begin + numToDiscard);
    }
    mNumFramesToDiscard -= numToDiscard;
    return numToDiscard;
}
