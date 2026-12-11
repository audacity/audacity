/*
 * Audacity: A Digital Audio Editor
 */
#include "heardframes.h"

#include <cmath>

using namespace au::au3audio;

void HeardFrames::reset(double sampleRate)
{
    m_sampleRate = sampleRate;
    m_numFramesFromEngine = 0.0;
    m_numFramesReported = 0;
    m_infos.Clear();
}

void HeardFrames::report(double numFramesFromEngine, double numEngineFramesHeld, unsigned long numDeviceFrames,
                         std::chrono::steady_clock::time_point whenTheyStartPlaying)
{
    m_numFramesFromEngine += numFramesFromEngine;
    const auto numFramesHeard = static_cast<long long>(m_numFramesFromEngine - numEngineFramesHeld);
    // What was heard can't be unheard, even if the device says it holds more than it did
    if (numFramesHeard <= m_numFramesReported || m_sampleRate <= 0.0) {
        return;
    }
    // As long as the callback of the device lasts, however many frames of the engine that is
    const std::chrono::nanoseconds duration { std::llround(numDeviceFrames * 1e9 / m_sampleRate) };
    if (m_infos.Put({ whenTheyStartPlaying, static_cast<int>(numFramesHeard - m_numFramesReported), duration })) {
        m_numFramesReported = numFramesHeard;
    }
}

std::optional<au::audio::AudioCallbackInfo> HeardFrames::next()
{
    au::audio::AudioCallbackInfo info;
    return m_infos.Get(info) ? std::make_optional(info) : std::nullopt;
}
