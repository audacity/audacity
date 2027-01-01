/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "audio/audiotypes.h"

#include "framework/global/async/channel.h"

#include <chrono>
#include <memory>
#include <optional>

namespace au::audio {
using TimePoint = std::chrono::steady_clock::time_point;

class IAudioMeterSource;

class IAudioMeter
{
public:
    static std::unique_ptr<IAudioMeter> create();

    struct TrackId {
        TrackId() = default;
        explicit TrackId(int64_t v)
            : value(v) {}
        int64_t value = -1;
        bool operator<(const TrackId& other) const { return value < other.value; }
    };

    static constexpr int64_t MainMeterTrackId = -2;

    struct Level
    {
        TrackId trackId;
        audioch_t channel = 0;
        float peak = 0.f;
        float rms = 0.f;
        size_t frames = 0;
        TimePoint dacTime;
    };

    using OptionalTimePoint = std::optional<TimePoint>;

    virtual ~IAudioMeter() = default;
    //! Until stop(), the meter pulls its levels from `source`
    virtual void start(double sampleRate, IAudioMeterSource& source) = 0;
    virtual void stop() = 0;
    virtual muse::async::Channel<audio::audioch_t,
                                 audio::MeterSignal> dataChanged(const std::optional<TrackId>& trackId = std::nullopt) = 0;
};

using IAudioMeterPtr = std::shared_ptr<IAudioMeter>;

class IAudioMeterSource
{
public:
    virtual ~IAudioMeterSource() = default;
    //! Main thread
    virtual bool pop(IAudioMeter::Level& level) = 0;
};
}
