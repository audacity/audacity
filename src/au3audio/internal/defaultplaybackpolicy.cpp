/*
* Audacity: A Digital Audio Editor
*/
#include "defaultplaybackpolicy.h"

#include "framework/global/log.h"

#include "au3-math/SampleCount.h"
#include "au3-time-frequency-selection/ViewInfo.h"

namespace au::au3audio {
DefaultPlaybackPolicy::DefaultPlaybackPolicy(AudacityProject& project,
                                             double playableEndTime, double loopEndTime,
                                             bool loopEnabled)
    : mProject{project}
    , mPlayableEndTime{playableEndTime}
    , mLoopEndTime{loopEndTime}
    , mLoopEnabled{loopEnabled}
{}

void DefaultPlaybackPolicy::Initialize(
    PlaybackSchedule& schedule, double rate)
{
    PlaybackPolicy::Initialize(schedule, rate);
    // The stream's own range is playable: a played selection may reach past the last clip
    mPlayableEndTime = std::max(mPlayableEndTime, schedule.mT1);
    // mMessageChannel.Initialize()
    mMessageChannel.Write({ schedule.mT0, mLoopEndTime, mLoopEnabled });

    auto callback = [this](auto&){ WriteMessage(); };
    mRegionSubscription = ViewInfo::Get(mProject).playRegion.Subscribe(callback);
}

PlaybackPolicy::BufferTimes
DefaultPlaybackPolicy::SuggestedBufferTimes(PlaybackSchedule&)
{
    // Shorter times than in the default policy so that responses to changes of
    // loop region don't lag too much
    using namespace std::chrono;
    return { 0.05s, 0.05s, 0.25s };
}

bool DefaultPlaybackPolicy::RevertToOldDefault(const PlaybackSchedule& schedule) const
{
    return !mLoopEnabled
           ||// Even if loop is enabled, ignore it if right of looping region
           schedule.mTimeQueue.GetLastTime() > mLoopEndTime;
}

bool DefaultPlaybackPolicy::Done(
    PlaybackSchedule& schedule, unsigned long outputFrames)
{
    UNUSED(outputFrames);
    if (RevertToOldDefault(schedule)) {
        auto diff = schedule.GetSequenceTime() - schedule.mT1;
        if (schedule.ReversedTime()) {
            diff *= -1;
        }
        return sampleCount(floor(diff * mRate + 0.5)) >= 0;
    }
    return false;
}

double DefaultPlaybackPolicy::OffsetSequenceTime(
    PlaybackSchedule& schedule, double offset)
{
    double time = schedule.GetSequenceTime() + offset;

    // The end of the play range the stream was started on (a loop region or a played
    // selection; RepositionPlayback tracks its changes). A collapsed play region has none
    const double rangeEnd = mLoopEndTime;
    const bool hasRange = rangeEnd > schedule.mT0;

    if (time > schedule.mT1) {
        // Leaving the play range forwards: run on to the playable end. The producer thread is
        // paused, and CallbackDoSeek reads mT1 for the mixer bounds after this
        schedule.mT1 = std::max(schedule.mT0, mPlayableEndTime);
        schedule.mWarpedLength = schedule.RealDuration(schedule.mT1);
    } else if (hasRange && time <= rangeEnd && schedule.mT1 > rangeEnd) {
        // Back into the play range from past it: its end bounds playback again
        schedule.mT1 = rangeEnd;
        schedule.mWarpedLength = schedule.RealDuration(schedule.mT1);
    }

    // No lower bound: a seek before the loop region runs into it, like a stream started there
    time = std::min(time, schedule.mT1);

    schedule.RealTimeInit(time);
    return time;
}

PlaybackSlice
DefaultPlaybackPolicy::GetPlaybackSlice(
    PlaybackSchedule& schedule, size_t available)
{
    // How many samples to produce for each channel.
    const auto realTimeRemaining = std::max(0.0, schedule.RealTimeRemaining());
    mRemaining = realTimeRemaining * mRate;

    auto frames = available;
    auto toProduce = frames;
    double deltat = frames / mRate;

    if (deltat > realTimeRemaining) {
        toProduce = frames = mRemaining;

        double extra = 0;
        if (RevertToOldDefault(schedule)) {
            // Produce some extra silence so that the time queue consumer can
            // satisfy its end condition
            const double extraRealTime = (TimeQueueGrainSize + 1) / mRate;
            extra = std::min(extraRealTime, deltat - realTimeRemaining);
            frames = (realTimeRemaining + extra) * mRate;
        }
        schedule.RealTimeAdvance(realTimeRemaining + extra);
    } else {
        schedule.RealTimeAdvance(deltat);
    }

    // Don't fall into an infinite loop, if loop-playing a selection
    // that is so short, it has no samples: detect that case
    if (frames == 0) {
        bool progress = (schedule.mWarpedTime != 0.0);
        if (!progress) {
            // Cause FillPlayBuffers to make progress, filling all available with 0
            frames = available, toProduce = 0;
        }
    }
    return { available, frames, toProduce };
}

std::pair<double, double> DefaultPlaybackPolicy::AdvancedTrackTime(
    PlaybackSchedule& schedule, double trackTime, size_t nSamples)
{
    bool revert = RevertToOldDefault(schedule);
    if (revert) {
        return PlaybackPolicy::AdvancedTrackTime(schedule, trackTime, nSamples);
    }

    mRemaining -= std::min(mRemaining, nSamples);
    if (mRemaining == 0 && !revert) {
        // Wrap to start
        return { schedule.mT1, schedule.mT0 };
    }

    // Defense against cases that might cause loops not to terminate
    if (fabs(schedule.mT0 - schedule.mT1) < 1e-9) {
        return { schedule.mT0, schedule.mT0 };
    }

    auto realDuration = nSamples / mRate;
    if (schedule.ReversedTime()) {
        realDuration *= -1.0;
    }

    if (schedule.mEnvelope) {
        trackTime
            =schedule.SolveWarpedLength(trackTime, realDuration);
    } else {
        trackTime += realDuration;
    }

    return { trackTime, trackTime };
}

bool DefaultPlaybackPolicy::RepositionPlayback(
    PlaybackSchedule& schedule, const Mixers& playbackMixers,
    size_t frames, size_t available)
{
    // This executes in the SequenceBufferExchange thread
    auto data = mMessageChannel.Read();

    bool empty = (data.mT0 >= data.mT1);
    bool kicked = false;

    // Amount in seconds by which right boundary can be moved left of the play
    // head, yet loop play in progress will still capture the head
    constexpr auto allowance = 0.5;

    // Looping may become enabled if the main thread said so, but require too
    // that the loop region is non-empty and the playhead is not far to its
    // right
    bool loopWasEnabled = !RevertToOldDefault(schedule);
    // The allowance only keeps a loop end dragged left of a looping playhead looping; a
    // playhead that was started or seeked past the loop end stays past it
    const double captureEnd = data.mT1 + (loopWasEnabled ? allowance : 0.0);
    mLoopEnabled = data.mLoopEnabled && !empty
                   && schedule.mTimeQueue.GetLastTime() <= captureEnd;

    // Four cases:  looping transitions off, or transitions on, or stays on,
    // or stays off.

    // If looping transitions on, or remains on and the region changed,
    // adjust the schedule...
    auto mine = std::tie(schedule.mT0, mLoopEndTime);
    auto theirs = std::tie(data.mT0, data.mT1);
    if ((loopWasEnabled != mLoopEnabled) || (mLoopEnabled && mine != theirs)) {
        kicked = true;
        if (!empty) {
            mine = theirs;
            schedule.mT1 = data.mT1;
        }
        if (!mLoopEnabled) {
            // Continue play to the playable end
            schedule.mT1 = std::max(schedule.mT0, mPlayableEndTime);
        }
        schedule.mWarpedLength = schedule.RealDuration(schedule.mT1);

        auto newTime = schedule.mTimeQueue.GetLastTime();
#if 0
        // This would make play jump forward or backward into the adjusted
        // looping region if not already in it
        newTime = std::clamp(newTime, schedule.mT0, schedule.mT1);
#endif

        if (newTime >= schedule.mT1 && mLoopEnabled) {
            newTime = schedule.mT0;
        }

        // So that the playhead will redraw in the right place:
        schedule.mTimeQueue.SetLastTime(newTime);

        schedule.RealTimeInit(newTime);
        const auto realTimeRemaining = std::max(0.0, schedule.RealTimeRemaining());
        mRemaining = realTimeRemaining * mRate;
    } else {
        // ... else the region did not change, or looping is now off, in
        // which case we have nothing special to do
        if (RevertToOldDefault(schedule)) {
            return PlaybackPolicy::RepositionPlayback(schedule, playbackMixers,
                                                      frames, available);
        }
    }

    // msmeyer: If playing looped, check if we are at the end of the buffer
    // and if yes, restart from the beginning.
    if (mRemaining <= 0) {
        // Looping jumps left
        for (auto& pMixer : playbackMixers) {
            pMixer->SetTimes(schedule.mT0, schedule.mT1, true);
        }
        schedule.RealTimeRestart();
        // The time queue restarts too: after a seek onto the loop end nothing was produced to
        // wrap it, and the producer would stamp the next slices from the loop end on
        schedule.mTimeQueue.SetLastTime(schedule.mT0);
    } else if (kicked) {
        // Play bounds need redefinition
        const auto time = schedule.mTimeQueue.GetLastTime();
        for (auto& pMixer : playbackMixers) {
            // So that the mixer will fetch the next samples from the right place:
            pMixer->SetTimes(time, schedule.mT1);
            pMixer->Reposition(time, true);
        }
    }
    return false;
}

bool DefaultPlaybackPolicy::Looping(const PlaybackSchedule&) const
{
    return mLoopEnabled;
}

void DefaultPlaybackPolicy::WriteMessage()
{
    const auto& region = ViewInfo::Get(mProject).playRegion;
    mMessageChannel.Write({ region.GetStart(), region.GetEnd(), region.Active() });
}
}
