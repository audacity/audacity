/*
* Audacity: A Digital Audio Editor
*/
#include "defaultplaybackpolicy.h"

#include <cmath>

namespace au::au3audio {
DefaultPlaybackPolicy::DefaultPlaybackPolicy(std::shared_ptr<audio::IPlaybackMapper> mapper)
    : mMapper{std::move(mapper)}
{}

void DefaultPlaybackPolicy::Initialize(
    PlaybackSchedule& schedule, double rate)
{
    PlaybackPolicy::Initialize(schedule, rate);
    mMapper->setSampleRate(rate);
    if (mMapper->hasPendingSeek()) {
        mMapper->applyPendingSeek();
    }
    mConsumed = 0;
    mProduced = 0;
    Restart();
}

PlaybackPolicy::BufferTimes
DefaultPlaybackPolicy::SuggestedBufferTimes(PlaybackSchedule&)
{
    // Shorter times than in the default policy so that responses to changes of
    // loop region don't lag too much
    using namespace std::chrono;
    return { 0.05s, 0.05s, 0.25s };
}

bool DefaultPlaybackPolicy::Done(
    PlaybackSchedule& schedule, unsigned long outputFrames)
{
    mConsumed += outputFrames;
    mMapper->advanceDeviceClock(outputFrames);
    const auto period = mMapper->deviceToProjectPeriod({ mConsumed });
    // Also wait for the playhead to show the end: the time queue moves it a grain at a time, so the silence padded
    // after the end must be heard first
    return period.length == 0 && std::llround(schedule.GetSequenceTime() * mRate) >= period.sample;
}

bool DefaultPlaybackPolicy::HasPendingSeek(PlaybackSchedule&)
{
    return mMapper->hasPendingSeek();
}

void DefaultPlaybackPolicy::Flush(PlaybackSchedule&)
{
    mProduced = mConsumed;
}

PlaybackPolicy::Repositioned DefaultPlaybackPolicy::ApplyPendingSeek(PlaybackSchedule& schedule)
{
    mMapper->applyPendingSeek();
    return Reposition(schedule);
}

PlaybackPolicy::Repositioned DefaultPlaybackPolicy::Reposition(PlaybackSchedule& schedule)
{
    Restart();
    const auto time = ToSeconds(mNext.sample);
    schedule.SetSequenceTime(time);
    return { time, ToSeconds(mMixerEnd) };
}

PlaybackSlice
DefaultPlaybackPolicy::GetPlaybackSlice(
    PlaybackSchedule&, size_t available)
{
    if (mNext.length == 0) {
        // Silence past the end, for the time queue to record the end time, and for effects with latency to give
        // what they hold back
        mSliceLength = 0;
        return { available, available, 0 };
    }
    mSlicePosition = mNext.sample;
    mSliceLength = std::min<int64_t>(mNext.length, available);
    mSliceAdvanced = 0;
    const auto frames = static_cast<size_t>(mSliceLength);
    return { available, frames, frames };
}

std::pair<double, double> DefaultPlaybackPolicy::AdvancedTrackTime(
    PlaybackSchedule&, double, size_t nSamples)
{
    mSliceAdvanced += nSamples;
    const double time = ToSeconds(mSlicePosition + mSliceAdvanced);
    return { time, time };
}

bool DefaultPlaybackPolicy::RepositionPlayback(
    PlaybackSchedule&, const Mixers& playbackMixers,
    size_t frames, size_t)
{
    // This executes in the SequenceBufferExchange thread
    mProduced += frames;
    mMixerPosition += mSliceLength;

    const auto version = mMapper->version();
    mNext = mMapper->deviceToProjectPeriod({ mProduced });
    if (mNext.length == 0) {
        mVersion = version;
        return true;
    }

    const auto end = mNext.sample + mNext.length;
    if (mNext.sample != mMixerPosition || (version != mVersion && end != mMixerEnd)) {
        for (auto& pMixer : playbackMixers) {
            pMixer->SetTimes(ToSeconds(mNext.sample), ToSeconds(end), true);
        }
        mMixerPosition = mNext.sample;
        mMixerEnd = end;
    }
    mVersion = version;
    return false;
}

void DefaultPlaybackPolicy::Restart()
{
    mVersion = mMapper->version();
    mNext = mMapper->deviceToProjectPeriod({ mProduced });
    mMixerPosition = mNext.sample;
    mMixerEnd = mNext.sample + mNext.length;
    mSliceLength = 0;
}

double DefaultPlaybackPolicy::ToSeconds(int64_t frames) const
{
    return frames / mRate;
}
}
