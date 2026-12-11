/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "au3-audio-io/PlaybackSchedule.h"

namespace au::au3audio {
//! The PlaybackPolicy used by Audacity for most playback.
/*! It subscribes to messages from ViewInfo and PlayRegion for loop bounds
 adjustment.  Therefore it is not a low-level class that can be defined with
 the playback engine.
 */
class DefaultPlaybackPolicy final : public PlaybackPolicy, public NonInterferingBase
{
public:
    DefaultPlaybackPolicy(AudacityProject& project, double playableEndTime, double loopEndTime, std::optional<double> pStartTime,
                          bool loopEnabled);
    ~DefaultPlaybackPolicy() override = default;

    void Initialize(PlaybackSchedule& schedule, double rate) override;

    BufferTimes SuggestedBufferTimes(PlaybackSchedule& schedule) override;

    bool Done(PlaybackSchedule& schedule, unsigned long) override;

    double OffsetSequenceTime(PlaybackSchedule& schedule, double offset) override;

    PlaybackSlice GetPlaybackSlice(
        PlaybackSchedule& schedule, size_t available) override;

    std::pair<double, double>
    AdvancedTrackTime(PlaybackSchedule& schedule, double trackTime, size_t nSamples) override;

    bool RepositionPlayback(
        PlaybackSchedule& schedule, const Mixers& playbackMixers, size_t frames, size_t available) override;

    bool Looping(const PlaybackSchedule&) const override;

private:
    bool RevertToOldDefault(const PlaybackSchedule& schedule) const;
    void WriteMessage();

    AudacityProject& mProject;

    // The main thread writes changes in response to user events, and
    // the audio thread later reads, and changes the playback.
    struct SlotData {
        double mT0;
        double mT1;
        bool mLoopEnabled;
    };
    MessageBuffer<SlotData> mMessageChannel;

    Observer::Subscription mRegionSubscription;

    //! Where non-looped play ends: the last clip end, or a loop region end past it
    const double mPlayableEndTime;
    double mLoopEndTime;
    std::optional<double> mpStartTime;
    size_t mRemaining{ 0 };
    bool mLoopEnabled{ true };
};
}
