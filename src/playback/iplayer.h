#pragma once

#include <memory>
#include <optional>

#include "framework/global/types/ret.h"
#include "framework/global/types/retval.h"
#include "framework/global/async/channel.h"
#include "framework/global/async/notification.h"

#include "playbacktypes.h"

class TrackList;
namespace au::playback {
class IPlayer
{
public:
    virtual ~IPlayer() = default;

    virtual bool isBusy() const = 0;

    //! Plays from `startTime`, or from the playback position, to the playable end, or loops the loop region.
    virtual void play(std::optional<muse::secs_t> startTime = std::nullopt) = 0;
    //! Plays `selection` from `startTime`, or from its start. It wins over the loop region, unless playback is seeked past its end.
    virtual void playSelection(const PlaybackRegion& selection, std::optional<muse::secs_t> startTime = std::nullopt) = 0;
    //! Moves the bounds of the selection being played, or drops it: only for a playback started with playSelection.
    virtual void setPlayedSelection(const std::optional<PlaybackRegion>& selection) = 0;
    virtual void seek(const muse::secs_t newPosition, bool applyIfPlaying = false) = 0;
    virtual void rewind() = 0;
    virtual void stop() = 0;
    virtual void pause() = 0;
    virtual void resume() = 0;

    virtual bool isRunning() const = 0;
    virtual PlaybackStatus playbackStatus() const = 0;
    virtual muse::async::Channel<PlaybackStatus> playbackStatusChanged() const = 0;
    //! The playback ran to its end and stopped on its own
    virtual muse::async::Channel<PlaybackEnd> playbackEnded() const = 0;

    //! The end of the last clip, or the end of the loop region (active or not) when it lies past it
    virtual muse::secs_t playableEndTime() const = 0;

    virtual muse::async::Notification loopRegionChanged() const = 0;
    virtual PlaybackRegion loopRegion() const = 0;
    virtual void loopEditingBegin() = 0;
    virtual void loopEditingEnd() = 0;
    virtual void setLoopRegion(const PlaybackRegion& region) = 0;
    virtual void setLoopRegionStart(const muse::secs_t time) = 0;
    virtual void setLoopRegionEnd(const muse::secs_t time) = 0;

    virtual void clearLoopRegion() = 0;
    virtual bool isLoopRegionClear() const = 0;

    virtual void setLoopRegionActive(const bool active) = 0;
    virtual bool isLoopRegionActive() const = 0;

    /*!
     * \brief Consumer side of a single-producer/single-consumer lock-free queue.
     * In other words, implementation assumes a single caller to this method on a single thread, whatever thread this might be.
     * Beside consuming from a lock-free queue, the implementation also ensures that it does not involve locks elsewhere, making
     * it suitable for time-critical contexts.
     */
    virtual void updatePlaybackPosition() = 0;

    virtual muse::secs_t playbackPosition() const = 0;
    virtual muse::async::Channel<muse::secs_t> playbackPositionChanged() const = 0;

    // tracks
    virtual muse::Ret playTracks(TrackList& trackList, double startTime, double endTime, const PlayTracksOptions& options) = 0;
};

using IPlayerPtr = std::shared_ptr<IPlayer>;
}
