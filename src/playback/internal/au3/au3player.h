/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "../../iplayer.h"

#include "framework/global/async/asyncable.h"
#include "framework/global/types/retval.h"
#include "framework/global/modularity/ioc.h"

#include "trackedit/iselectioncontroller.h"
#include "context/iglobalcontext.h"
#include "audio/iaudioengine.h"
#include "audio/iaudiometers.h"

#include "au3wrap/au3types.h"
#include "au3-utility/Observer.h"

#include <QTimer>

#include <chrono>
#include <memory>
#include <optional>

struct TransportSequences;
class PlayRegion;

namespace au::playback {
class PlaybackMapper;

class Au3Player : public IPlayer, public muse::async::Asyncable, public muse::Contextable
{
    muse::GlobalInject<au::audio::IAudioEngine> audioEngine;

    muse::ContextInject<context::IGlobalContext> globalContext{ this };
    muse::ContextInject<au::trackedit::ISelectionController> selectionController{ this };
    muse::ContextInject<audio::IAudioMeters> meters{ this };

public:

    Au3Player(const muse::modularity::ContextPtr& ctx);

    bool isBusy() const override;

    void play(std::optional<muse::secs_t> startTime = std::nullopt) override;
    void playSelection(const PlaybackRegion& selection, std::optional<muse::secs_t> startTime = std::nullopt) override;
    void setPlayedSelection(const PlaybackRegion& selection) override;
    void seek(const muse::secs_t newPosition, bool applyIfPlaying = false) override;
    void rewind() override;
    void stop() override;
    void pause() override;
    void resume() override;

    bool isRunning() const override;
    PlaybackStatus playbackStatus() const override;
    muse::async::Channel<PlaybackStatus> playbackStatusChanged() const override;
    muse::ValNt<bool> reachedEnd() const override;

    PlaybackRegion playbackRegion() const override;
    void setPlaybackRegion(const PlaybackRegion& region) override;
    muse::secs_t playableEndTime() const override;

    PlaybackRegion loopRegion() const override;
    void loopEditingBegin() override;
    void loopEditingEnd() override;
    void setLoopRegion(const PlaybackRegion& region) override;
    void setLoopRegionStart(const muse::secs_t time) override;
    void setLoopRegionEnd(const muse::secs_t time) override;
    void clearLoopRegion() override;
    bool isLoopRegionClear() const override;
    muse::async::Notification loopRegionChanged() const override;

    bool isLoopRegionActive() const override;
    void setLoopRegionActive(const bool active) override;

    muse::secs_t playbackPosition() const override;
    void updatePlaybackPosition() override;
    muse::async::Channel<muse::secs_t> playbackPositionChanged() const override;

    muse::Ret playTracks(TrackList& trackList, double startTime, double endTime, const PlayTracksOptions& options = {}) override;

private:
    au3::Au3Project& projectRef() const;

    bool canStopTransport() const;

    TransportSequences makeTransportTracks(au3::Au3TrackList& trackList, bool selectedOnly);

    void doPlay(std::optional<muse::secs_t> startTime, const std::optional<PlaybackRegion>& selection);
    muse::Ret doPlayTracks(TrackList& trackList, double startTime, double endTime, const PlayTracksOptions& options = {});

    void updateStreamState();
    void updatePlaybackState();

    muse::async::Notification m_loopRegionChanged;

    muse::ValCh<PlaybackStatus> m_playbackStatus;
    muse::ValNt<bool> m_reachedEnd;

    muse::ValCh<muse::secs_t> m_playbackPosition;

    struct TargetPoint {
        TargetPoint(const std::chrono::steady_clock::time_point time, const unsigned long long consumedSamples)
            : time{time}, consumedSamples{consumedSamples} {}
        const std::chrono::steady_clock::time_point time;
        const unsigned long long consumedSamples;
    };

    std::weak_ptr<PlaybackMapper> m_playbackMapper;
    Observer::Subscription m_playRegionSubscription;

    std::optional<TargetPoint> m_currentTarget;
    unsigned long long m_consumedSamplesSoFar = 0;
    QTimer m_timer;
};
}
