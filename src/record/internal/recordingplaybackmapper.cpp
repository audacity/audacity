/*
* Audacity: A Digital Audio Editor
*/
#include "recordingplaybackmapper.h"

#include <algorithm>
#include <cmath>
#include <limits>

using namespace au::record;
using namespace au::audio;

RecordingPlaybackMapper::RecordingPlaybackMapper(double startTime)
    : m_startTime{startTime}
{
}

ProjectPeriod RecordingPlaybackMapper::deviceToProjectPeriod(DevicePeriod period) const
{
    const auto sample = m_startSample + period.sample;
    // Recording may start before 0
    const auto remaining = sample < 0 ? std::numeric_limits<int64_t>::max() : std::numeric_limits<int64_t>::max() - sample;
    return { sample, period.length < 0 ? remaining : std::min(period.length, remaining), false };
}

uint64_t RecordingPlaybackMapper::version() const
{
    return 0;
}

void RecordingPlaybackMapper::setSampleRate(double rate)
{
    m_startSample = std::llround(m_startTime * rate);
}

void RecordingPlaybackMapper::advanceDeviceClock(int64_t)
{
}

bool RecordingPlaybackMapper::hasPendingSeek() const
{
    return false;
}

void RecordingPlaybackMapper::applyPendingSeek()
{
}
