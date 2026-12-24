/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "au3-audio-io/PlaybackSchedule.h"

#include "audio/iplaybackmapper.h"

namespace au::au3audio {
//! The PlaybackPolicy used by Audacity for most playback.
class DefaultPlaybackPolicy final : public PlaybackPolicy, public NonInterferingBase
{
public:
    explicit DefaultPlaybackPolicy(std::shared_ptr<audio::IPlaybackMapper> mapper);
    ~DefaultPlaybackPolicy() override = default;

    void Initialize(PlaybackSchedule& schedule, double rate) override;

    BufferTimes SuggestedBufferTimes(PlaybackSchedule& schedule) override;

    bool Done(PlaybackSchedule& schedule, unsigned long) override;
    bool HasPendingSeek(PlaybackSchedule& schedule) override;

    void Flush(PlaybackSchedule& schedule) override;
    Repositioned ApplyPendingSeek(PlaybackSchedule& schedule) override;

    PlaybackSlice GetPlaybackSlice(
        PlaybackSchedule& schedule, size_t available) override;

    std::pair<double, double>
    AdvancedTrackTime(PlaybackSchedule& schedule, double trackTime, size_t nSamples) override;

    bool RepositionPlayback(
        PlaybackSchedule& schedule, const Mixers& playbackMixers, size_t frames, size_t available) override;

    Repositioned Reposition(PlaybackSchedule& schedule) override;

private:
    void Restart();
    double ToSeconds(int64_t frames) const;

    const std::shared_ptr<audio::IPlaybackMapper> mMapper;

    // Audio callback thread
    int64_t mConsumed{ 0 };

    // Producer thread, or any thread while it is suspended
    int64_t mProduced{ 0 };
    audio::ProjectPeriod mNext;
    uint64_t mVersion{ 0 };
    //! Where the mixers read next, and where they were told to stop
    int64_t mMixerPosition{ 0 };
    int64_t mMixerEnd{ 0 };
    int64_t mSlicePosition{ 0 };
    int64_t mSliceLength{ 0 };
    int64_t mSliceAdvanced{ 0 };
};
}
