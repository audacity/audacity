/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "audio/iaudiometer.h"

#include "au3-utility/LockFreeQueue.h"

#include <atomic>
#include <optional>

namespace au::audio {
//! Takes a stream's samples on the audio thread, and gives their levels to one meter on the main thread
class AudioMeterFeed final : public IAudioMeterSource
{
public:
    struct InterleavedSampleData
    {
        const float* const buffer;
        const size_t frames;
        const size_t nChannels;
        const TimePoint dacTime;
    };

    //! Main thread
    void setMeter(IAudioMeterPtr meter);
    void start(double sampleRate);
    void stop();

    //! Audio thread
    //! @param trackId nullopt means master track
    void push(audioch_t channel, const InterleavedSampleData& sampleData, const std::optional<IAudioMeter::TrackId>& trackId);

    bool pop(IAudioMeter::Level& level) override;

private:
    IAudioMeterPtr m_meter;
    std::optional<double> m_sampleRate;
    std::atomic<bool> m_running { false };
    bool m_warningIssued = false;
    LockFreeQueue<IAudioMeter::Level> m_queue { 1024 };
};
}
