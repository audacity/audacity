/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "audio/iplaybackmapper.h"

namespace au::record {
//! Plays the other tracks from where recording starts, lead-in included, without end
class RecordingPlaybackMapper final : public audio::IPlaybackMapper
{
public:
    explicit RecordingPlaybackMapper(double startTime);

private:
    audio::ProjectPeriod deviceToProjectPeriod(audio::DevicePeriod period) const override;
    uint64_t version() const override;
    void setSampleRate(double rate) override;
    void advanceDeviceClock(int64_t samples) override;
    bool hasPendingSeek() const override;
    void applyPendingSeek() override;

    const double m_startTime;
    int64_t m_startSample = 0;
};
}
