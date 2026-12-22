/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <cstdint>

namespace au::audio {
struct ProjectPeriod {
    int64_t sample = 0;
    int64_t length = 0;
    bool endsPlayback = false;

    bool operator==(const ProjectPeriod&) const = default;
};

struct DevicePeriod {
    int64_t sample = 0;
    int64_t length = -1; // -1 -> till the next break or the end.
};

class IPlaybackMapper
{
public:
    virtual ~IPlaybackMapper() = default;

    //! Any thread, lock-free; a reader may retry while the engine thread publishes. Returned length <= input length.
    virtual ProjectPeriod deviceToProjectPeriod(DevicePeriod) const = 0;

    //! Changes with every change of the mapping, so that what was read ahead can be dropped
    virtual uint64_t version() const = 0;

    //! Call first, before the engine starts a stream: restarts the device clock at 0. Then apply the pending seek, if any, for where the stream starts
    virtual void setSampleRate(double rate) = 0;

    //! Engine thread
    virtual void advanceDeviceClock(int64_t samples) = 0;

    //! Engine thread: whether a seek was requested that applyPendingSeek() has not applied yet
    virtual bool hasPendingSeek() const = 0;

    //! Engine thread, once what was read ahead was dropped: the current device sample now plays the last requested seek time
    virtual void applyPendingSeek() = 0;
};
}
