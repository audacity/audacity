/*
 * Audacity: A Digital Audio Editor
 */
#include "VarispeedDevice.h"

#include <algorithm>
#include <cassert>
#include <cmath>
#include <utility>

namespace {
constexpr size_t minBlockSize = 64;

constexpr double ClampedSpeed(double speed)
{
    if (!(speed > 0.0)) {
        return 1.0;
    }
    return std::clamp(speed, 0.01, VarispeedDevice::MaxSpeed);
}
}

VarispeedDevice::VarispeedDevice(std::shared_ptr<ISpeedChanger> speedChanger)
    : mSpeedChanger(std::move(speedChanger))
{
}

void VarispeedDevice::SetSpeed(double speed)
{
    mSpeed.store(ClampedSpeed(speed), std::memory_order_relaxed);
}

double VarispeedDevice::Speed() const
{
    return mSpeed.load(std::memory_order_relaxed);
}

double VarispeedDevice::ClockRatio() const
{
    return mClockRatio.load(std::memory_order_relaxed);
}

void VarispeedDevice::Prepare(double sampleRate, size_t numChannels)
{
    Release();

    if (numChannels == 0) {
        return;
    }
    mNumChannels = numChannels;
    mEngineOutput.assign(VarispeedDevice::MaxEngineBlockSize * numChannels, 0.f);
    const size_t generousCallbackSize = static_cast<size_t>(sampleRate);
    // Where the speed changes, a speed changer may give at once all that it is late by
    const size_t queueCapacity = mSpeedChanger.MaxPossibleLatency() + generousCallbackSize;
    mQueue.clear();
    mQueue.reserve(queueCapacity * numChannels);
    mSpeedChanger.Prepare(numChannels, VarispeedDevice::MaxEngineBlockSize, queueCapacity);
}

int VarispeedDevice::Process(const void* input, float* output, unsigned long numFrames, EngineCallback engine,
                             void* context)
{
    if (mNumChannels == 0 || input) {
        // Nothing plays, or the device also records. Recording at another speed isn't supported yet: the engine
        // would not be called as the device calls, and what the device recorded would have nowhere to go.
        return engine(context, input, output, numFrames);
    }
    assert(output);

    const double speed = Speed();
    mClockRatio.store(speed, std::memory_order_relaxed);

    const bool engineHadFinished = EngineHasFinished();

    FromEngineThroughSpeedChanger(numFrames, speed, engine, context);
    const size_t numConsumed = FromQueueToDeviceOutput(numFrames, output);
    // A speed changer that gave less than it said it would
    std::fill_n(output + numConsumed * mNumChannels, (numFrames - numConsumed) * mNumChannels, 0.f);

    if (!EngineHasFinished()) {
        return 0;
    }
    // For the engine to be heard to its end
    if (engineHadFinished) {
        mNumTailFrames -= static_cast<long long>(numFrames);
    } else {
        mNumTailFrames = static_cast<long long>(mSpeedChanger.NumFramesHeld() + NumQueuedFrames());
    }
    return mNumTailFrames > 0 ? 0 : mEngineResult;
}

double VarispeedDevice::NumEngineFramesHeld() const
{
    return mNumChannels == 0 ? 0.0 : mNumEngineFramesQueued + NumEngineFramesHeldBySpeedChanger();
}

void VarispeedDevice::Release()
{
    mEngineResult = 0;
    mNumTailFrames = 0;
    mNumChannels = 0;
    mEngineOutput = {};
    mQueue = {};
    mNumEngineFramesQueued = 0.0;
    mSpeedChanger.Release();
    mClockRatio.store(1.0, std::memory_order_relaxed);
}

size_t VarispeedDevice::NumQueuedFrames() const
{
    return mNumChannels == 0 ? 0 : mQueue.size() / mNumChannels;
}

double VarispeedDevice::NumEngineFramesHeldBySpeedChanger() const
{
    return static_cast<double>(mSpeedChanger.NumFramesHeld()) * mSpeedChanger.Speed();
}

/**
 * @brief Has the speed changer give until `numFrames` are queued. The speed only changes with what the engine gives
 * next: what is queued already plays first.
 */
void VarispeedDevice::FromEngineThroughSpeedChanger(size_t numFrames, double speed, const EngineCallback& engine, void* context)
{
    size_t numFramesWithoutOutput = 0;
    while (NumQueuedFrames() < numFrames) {
        const double numEngineFramesHeldBefore = NumEngineFramesHeldBySpeedChanger();
        mSpeedChanger.SetSpeed(speed);
        const size_t maxNumFramesWithoutOutput = mSpeedChanger.MaxInputFramesWithoutOutput();
        if (numFramesWithoutOutput > maxNumFramesWithoutOutput) {
            // A speed changer that gives less than it said it would
            return;
        }

        // No more of the engine than that takes, but not too little either if the speed changer gives in bursts: it
        // would have to be asked many times. One that gives as it takes is asked for just that.
        const auto numFramesNeeded = static_cast<size_t>(std::ceil((numFrames - NumQueuedFrames()) * speed));
        const size_t numToPull = std::clamp(numFramesNeeded, std::min(minBlockSize, maxNumFramesWithoutOutput),
                                            VarispeedDevice::MaxEngineBlockSize);
        PullFromEngine(numToPull, engine, context);

        const size_t numQueuedBefore = NumQueuedFrames();
        mSpeedChanger.Process(mEngineOutput.data(), numToPull, mQueue);
        // What it gave is of what it held and took, less what it still holds
        mNumEngineFramesQueued = std::max(0.0, mNumEngineFramesQueued + numEngineFramesHeldBefore + numToPull
                                          - NumEngineFramesHeldBySpeedChanger());
        numFramesWithoutOutput = NumQueuedFrames() > numQueuedBefore ? 0 : numFramesWithoutOutput + numToPull;
    }
}

/**
 * @brief Takes up to `numFrames` from the front of the queue, to `output`.
 * @return how many were taken
 */
size_t VarispeedDevice::FromQueueToDeviceOutput(size_t numFrames, float* output)
{
    const size_t numQueued = NumQueuedFrames();
    numFrames = std::min(numFrames, numQueued);
    const auto begin = mQueue.begin();
    const auto end = begin + numFrames * mNumChannels;
    // The engine clamped already, but time stretching may overshoot
    std::transform(begin, end, output, [](float sample) { return std::clamp(sample, -1.f, 1.f); });
    mQueue.erase(begin, end);
    if (numQueued > 0) {
        mNumEngineFramesQueued *= static_cast<double>(numQueued - numFrames) / static_cast<double>(numQueued);
    }
    return numFrames;
}

/**
 * @brief Pulls into mEngineOutput. Once it finished, the engine isn't called again, and gives silence.
 */
void VarispeedDevice::PullFromEngine(size_t numFrames, const EngineCallback& engine, void* context)
{
    if (EngineHasFinished()) {
        std::fill_n(mEngineOutput.data(), numFrames * mNumChannels, 0.f);
        return;
    }
    mEngineResult = engine(context, nullptr, mEngineOutput.data(), static_cast<unsigned long>(numFrames));
}

bool VarispeedDevice::EngineHasFinished() const { return mEngineResult != 0; }
