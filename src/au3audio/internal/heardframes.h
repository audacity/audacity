/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <chrono>
#include <optional>

#include "audio/iaudioengine.h"

#include "au3-utility/LockFreeQueue.h"

namespace au::au3audio {
/**
 * @brief What a device let hear of the engine, callback after callback, for the playback position to follow.
 *
 * The engine tells what it gave, but a device that changes the speed keeps some of it for later, and how much depends
 * on the speed. What was heard is what the engine gave less what the device holds.
 */
class HeardFrames final
{
public:
    /**
     * @brief As a stream opens: forgets the stream before.
     */
    void reset(double sampleRate);

    /**
     * @brief After a callback of the device, on its thread.
     * @param numFramesFromEngine how many the engine gave during the callback
     * @param numEngineFramesHeld how many of all that it gave the device still holds
     * @param numDeviceFrames how many the device got, which is how long the callback lasts
     * @param whenTheyStartPlaying when the first of them is heard
     */
    void report(double numFramesFromEngine, double numEngineFramesHeld, unsigned long numDeviceFrames,
                std::chrono::steady_clock::time_point whenTheyStartPlaying);

    /**
     * @brief On another thread: the next of what was reported, if anything. The frames of the engine that were heard
     * with a callback, when, and for how long.
     */
    std::optional<au::audio::AudioCallbackInfo> next();

private:
    double m_sampleRate = 0.0;
    double m_numFramesFromEngine = 0.0;
    long long m_numFramesReported = 0;
    LockFreeQueue<au::audio::AudioCallbackInfo> m_infos { 512 };
};
}
