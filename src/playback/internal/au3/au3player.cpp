/*
* Audacity: A Digital Audio Editor
*/
#include "au3player.h"

#include "framework/global/types/number.h"
#include "framework/global/defer.h"
#include "framework/global/log.h"

#include "au3-time-frequency-selection/SelectedRegion.h"
#include "au3-track/Track.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-clip-processing/PlayableSequenceFactory.h"
#include "au3-audio-devices/AudioIOBase.h"
#include "au3-audio-io/ProjectAudioIO.h"
#include "au3-time-frequency-selection/ViewInfo.h"
#include "au3-project-rate/ProjectRate.h"

#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/internal/wxtypes_convert.h"
#include "au3wrap/au3types.h"

#include "playback/internal/playbackmapper.h"

#include <algorithm>
#include <cassert>
#include <cmath>

using namespace au::playback;
using namespace au::au3;

Au3Player::Au3Player(const muse::modularity::ContextPtr& ctx)
    : muse::Contextable(ctx)
{
    m_playbackStatus.ch.onReceive(this, [this](PlaybackStatus st) {
        if (st == PlaybackStatus::Running) {
            m_currentTarget.reset();
            m_consumedSamplesSoFar = 0;
            m_reachedEnd.val = false;
        }

        if (st != PlaybackStatus::Stopped) {
            m_timer.start();
        } else {
            if (!audioEngine()->isStreamActive(projectRef())) {
                m_timer.stop();
            }
        }
    });

    // Start position tracking timer when recording begins (the timer normally
    // starts on PlaybackStatus change, but recording doesn't change that status).
    globalContext()->isRecordingChanged().onNotify(this, [this]() {
        if (globalContext()->isRecording() && !m_timer.isActive()) {
            m_currentTarget.reset();
            m_consumedSamplesSoFar = 0;
            m_timer.start();
        }
    });

    globalContext()->currentProjectChanged().onNotify(this, [this]() {
        auto project = globalContext()->currentTrackeditProject();
        if (!project) {
            return;
        }

        static double oldTempo = project->timeSignature().tempo;
        project->timeSignatureChanged().onReceive(this, [this](trackedit::TimeSignature ts){
            auto tempoChange = oldTempo / ts.tempo;

            Au3Project& project = projectRef();
            auto& playRegion = ViewInfo::Get(project).playRegion;

            playRegion.SetAllTimes(playRegion.GetStart() * tempoChange, playRegion.GetEnd() * tempoChange);

            oldTempo = ts.tempo;
            m_loopRegionChanged.notify();
        });
    });

    m_timer.setInterval(16);
    m_timer.setTimerType(Qt::PreciseTimer);
    m_timer.callOnTimeout([this]() { updatePlaybackPosition(); });
}

bool Au3Player::isBusy() const
{
    return audioEngine()->isBusy();
}

namespace {
void updatePlaybackMapper(PlaybackMapper& mapper, const PlayRegion& playRegion, double playableEndTime)
{
    mapper.setPlayableEnd(playableEndTime);
    mapper.setLoop(playRegion.Active() ? std::optional { Loop { playRegion.GetStart(), playRegion.GetEnd() } } : std::nullopt);
}

std::optional<Selection> toSelection(const std::optional<PlaybackRegion>& region)
{
    return region ? std::optional { Selection { region->start, region->end } } : std::nullopt;
}
}

void Au3Player::play(std::optional<muse::secs_t> startTime)
{
    if (m_playbackStatus.val == PlaybackStatus::Paused) {
        assert(!startTime.has_value() && "Start time not taken into account when resuming playback");
        audioEngine()->pauseTransport(false);
        m_playbackStatus.set(PlaybackStatus::Running);
        return;
    }

    doPlay(startTime, std::nullopt);
}

void Au3Player::doPlay(std::optional<muse::secs_t> startTime, const std::optional<PlaybackRegion>& selection)
{
    //! NOTE: copied from ProjectAudioManager::PlayPlayRegion

    Au3Project& project = projectRef();

    const auto& tracks = Au3TrackList::Get(project);
    if (tracks.Any<const PlayableTrack>().empty()) {
        return;
    }

    const auto& playRegion = ViewInfo::Get(project).playRegion;

    if (!canStopTransport()) {
        if (audioEngine()->isCapturing()) {
            LOGW() << "Cannot start playback: another project is recording";
            return;
        }
        audioEngine()->stopTransport();
    }

    if (audioEngine()->isBusy()) {
        LOGW() << "Audio engine still busy after stopping other stream";
        return;
    }

    double t0 = playRegion.GetStart();
    double t1 = playRegion.GetEnd();
    double latestEnd = DomAccessor::playableEndTime(projectRef());
    if (selection) {
        latestEnd = std::max(latestEnd, selection->end.to_double());
    }

    if (t1 == t0) {
        // move t0 to valid range
        t0 = std::clamp(t0, tracks.GetStartTime(), latestEnd);
        t1 = latestEnd;
    } else {
        // A play region reaching past the playable end (a played selection) is played to its end
        latestEnd = std::max(latestEnd, t1);
        t0 = std::max(0.0, std::min(t0, latestEnd));
        t1 = std::max(0.0, std::min(t1, latestEnd));
    }

    if (muse::is_equal(t1, t0)) {
        return;
    }

    // Starting at/past the region end extends to the project end.
    const double streamStartTime = startTime.value_or(t0);
    if (streamStartTime >= t1) {
        t1 = latestEnd;
    }

    const auto mapper = std::make_shared<PlaybackMapper>();
    updatePlaybackMapper(*mapper, playRegion, playableEndTime());
    mapper->setSelection(toSelection(selection));
    mapper->seek(streamStartTime);

    PlayTracksOptions opts;
    opts.playbackMapper = mapper;
    opts.streamStartTime = streamStartTime;
    opts.mixerEndTime = latestEnd;

    const muse::Ret ret = doPlayTracks(TrackList::Get(project), t0, t1, std::move(opts));
    if (ret) {
        m_playbackMapper = mapper;
        m_playRegionSubscription = ViewInfo::Get(project).playRegion.Subscribe([this](auto&) {
            if (const auto playbackMapper = m_playbackMapper.lock()) {
                updatePlaybackMapper(*playbackMapper, ViewInfo::Get(projectRef()).playRegion, playableEndTime());
            }
        });
        m_playbackStatus.set(PlaybackStatus::Running);
    } else {
        m_playRegionSubscription.Reset();
    }
}

void Au3Player::playSelection(const PlaybackRegion& selection, std::optional<muse::secs_t> startTime)
{
    IF_ASSERT_FAILED(selection.isValid()) {
        return;
    }

    doPlay(startTime.value_or(selection.start), selection);
}

void Au3Player::setPlayedSelection(const PlaybackRegion& selection)
{
    if (!selection.isValid()) {
        return;
    }

    if (const auto playbackMapper = m_playbackMapper.lock()) {
        playbackMapper->setSelection(toSelection(selection));
    }
}

//! Plays the tracks from `startTime` to `endTime`, regardless of the loop region
muse::Ret Au3Player::playTracks(TrackList& trackList, double startTime, double endTime, const PlayTracksOptions& options)
{
    m_playRegionSubscription.Reset();
    const auto mapper = std::make_shared<PlaybackMapper>();
    mapper->setPlayableEnd(endTime);
    mapper->setSelection(Selection { startTime, endTime });
    mapper->seek(startTime);

    PlayTracksOptions opts = options;
    opts.streamStartTime = startTime;
    opts.playbackMapper = mapper;

    const muse::Ret ret = doPlayTracks(trackList, startTime, endTime, opts);
    if (ret) {
        m_playbackMapper = mapper;
        m_playbackStatus.set(PlaybackStatus::Running);
    }
    return ret;
}

muse::Ret Au3Player::doPlayTracks(TrackList& trackList, double startTime, double endTime, const PlayTracksOptions& options)
{
    TransportSequences seqs = makeTransportTracks(trackList, options.selectedOnly);

    double mixerEndTime = options.mixerEndTime;
    if (mixerEndTime < 0.0) {
        mixerEndTime = endTime;
    }

    AudacityProject& project = projectRef();

    au::audio::IAudioEngine::StartTransportOptions engineOptions;
    engineOptions.sampleRate = ProjectRate::Get(project).GetRate();
    engineOptions.streamStartTime = options.streamStartTime;
    engineOptions.playbackMapper = options.playbackMapper;

    int token = audioEngine()->startTransport(seqs, startTime, endTime, mixerEndTime, project, engineOptions);
    bool success = token > 0;

    return success ? muse::make_ok() : muse::make_ret(muse::Ret::Code::InternalError);
}

void Au3Player::seek(const muse::secs_t newPosition, bool applyIfPlaying)
{
    LOGD() << "newPosition: " << newPosition;
    auto pos = std::max(0.0, newPosition.raw());

    Au3Project& project = projectRef();

    const bool inStream = applyIfPlaying && m_playbackStatus.val == PlaybackStatus::Running;

    auto& playRegion = ViewInfo::Get(project).playRegion;
    if (!playRegion.Active() && !inStream) {
        playRegion.SetStart(pos);
        playRegion.SetEnd(pos);
    }

    if (inStream) {
        if (const auto playbackMapper = m_playbackMapper.lock()) {
            playbackMapper->seek(pos);
        }
    }

    m_playbackPosition.set(pos);

    // Start position tracking if this project's audio stream is active during recording
    // (e.g., lead-in recording). The timer reads GetStreamTime() and
    // updatePlaybackState() will stop it when the stream ends.
    bool isStreamActive = audioEngine()->isStreamActive(projectRef());
    if (isStreamActive && m_playbackStatus.val == PlaybackStatus::Stopped
        && !m_timer.isActive()) {
        m_currentTarget.reset();
        m_consumedSamplesSoFar = 0;
        m_timer.start();
    }
}

void Au3Player::rewind()
{
    seek(0.0);
}

void Au3Player::stop()
{
    if (m_playbackStatus.val == PlaybackStatus::Stopped) {
        return;
    }

    m_playbackStatus.set(PlaybackStatus::Stopped);
    m_playRegionSubscription.Reset();
    m_playbackMapper.reset();

    //! NOTE: copied from ProjectAudioManager::Stop
    if (!canStopTransport()) {
        return;
    }

    audioEngine()->stopTransport();
    //Make sure to unpause
    audioEngine()->pauseTransport(false);

    // Stop the timer once the stream is down; otherwise it ticks past project
    // close, causing a use-after-free in updatePlaybackPosition().
    m_timer.stop();

    // So that we continue monitoring after playing or recording.
    // also clean the MeterQueues
    Au3Project& project = projectRef();
    auto& projectAudioIO = ProjectAudioIO::Get(project);
    auto playbackMeter = projectAudioIO.GetPlaybackMeter();
    if (playbackMeter) {
        playbackMeter->stop();
    }

    auto captureMeter= projectAudioIO.GetCaptureMeter();
    if (captureMeter) {
        captureMeter->stop();
    }
}

void Au3Player::pause()
{
    if (!canStopTransport()) {
        return;
    }
    audioEngine()->pauseTransport(true);

    m_playbackStatus.set(PlaybackStatus::Paused);
}

void Au3Player::resume()
{
    if (!canStopTransport()) {
        return;
    }
    audioEngine()->pauseTransport(false);

    m_playbackStatus.set(PlaybackStatus::Running);
}

bool Au3Player::isRunning() const
{
    return playbackStatus() == PlaybackStatus::Running;
}

PlaybackStatus Au3Player::playbackStatus() const
{
    return m_playbackStatus.val;
}

muse::async::Channel<PlaybackStatus> Au3Player::playbackStatusChanged() const
{
    return m_playbackStatus.ch;
}

muse::ValNt<bool> Au3Player::reachedEnd() const
{
    return m_reachedEnd;
}

PlaybackRegion Au3Player::playbackRegion() const
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    double start = playRegion.GetStart();
    double end = playRegion.GetEnd();

    return { std::isinf(start) ? 0 : start, std::isinf(end) ? 0 : end };
}

void Au3Player::setPlaybackRegion(const PlaybackRegion& region)
{
    Au3Project& project = projectRef();

    auto& playRegion = ViewInfo::Get(project).playRegion;

    if (playRegion.Active()) {
        return;
    }

    double end = region.end;
    if (region.start == region.end) {
        end = playableEndTime();
    }
    playRegion.SetStart(region.start);
    playRegion.SetEnd(end);
}

muse::secs_t Au3Player::playableEndTime() const
{
    return DomAccessor::playableEndTime(projectRef());
}

PlaybackRegion Au3Player::loopRegion() const
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    double start = playRegion.GetLastActiveStart();
    double end = playRegion.GetLastActiveEnd();

    return { std::isinf(start) ? 0 : start, std::isinf(end) ? 0 : end };
}

void Au3Player::loopEditingBegin()
{
}

void Au3Player::loopEditingEnd()
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;
    playRegion.Order();
}

void Au3Player::setLoopRegion(const PlaybackRegion& region)
{
    if (!region.isValid()) {
        return;
    }

    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    playRegion.SetAllTimes(region.start, region.end);
    playRegion.SetActive(true);

    m_loopRegionChanged.notify();
}

void Au3Player::setLoopRegionStart(const muse::secs_t time)
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    playRegion.SetStart(time);

    m_loopRegionChanged.notify();
}

void Au3Player::setLoopRegionEnd(const muse::secs_t time)
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    playRegion.SetEnd(time);

    m_loopRegionChanged.notify();
}

void Au3Player::clearLoopRegion()
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;
    playRegion.SetActive(false);
    playRegion.Clear();

    m_loopRegionChanged.notify();
}

bool Au3Player::isLoopRegionClear() const
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    return playRegion.IsLastActiveRegionClear();
}

bool Au3Player::isLoopRegionActive() const
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    return playRegion.Active();
}

void Au3Player::setLoopRegionActive(const bool active)
{
    Au3Project& project = projectRef();
    auto& playRegion = ViewInfo::Get(project).playRegion;

    if (active && playRegion.IsLastActiveRegionClear()) {
        double start = 0;
        double end = 0;

        if (!selectionController()->timeSelectionIsEmpty()) {
            start = selectionController()->dataSelectedStartTime();
            end = selectionController()->dataSelectedEndTime();
        } else if (selectionController()->leftMostSelectedItemStartTime().has_value()) {
            start = selectionController()->leftMostSelectedItemStartTime().value();
            end = selectionController()->rightMostSelectedItemEndTime().value_or(0.0);
        } else {
            // Default length is 4 bars
            au::trackedit::TimeSignature ts = globalContext()->currentTrackeditProject()->timeSignature();
            end = 4 * ts.upper * (4.0 / ts.lower) * (60.0 / ts.tempo);
        }

        playRegion.SetAllTimes(start, end);
    }

    playRegion.SetActive(active);

    m_loopRegionChanged.notify();
}

muse::async::Notification Au3Player::loopRegionChanged() const
{
    return m_loopRegionChanged;
}

void Au3Player::updateStreamState()
{
    bool isActive = audioEngine()->isStreamActive(projectRef());

    if (!isActive) {
        if (playbackStatus() == PlaybackStatus::Running) {
            //! NOTE: the stream ended on its own (e.g. an explicit range played to its
            //! end) — do a full stop so the audio engine releases the stream token;
            //! otherwise isBusy() stays true and no new playback can ever start
            stop();
        } else if (playbackStatus() == PlaybackStatus::Paused) {
            //! NOTE: e.g. a device change tore the stream down while paused; the
            //! stream lifecycle is handled by that flow — only update the status
            m_playbackStatus.set(PlaybackStatus::Stopped);
        } else if (m_timer.isActive()) {
            // Stream ended (playback or recording finished)
            m_timer.stop();
        }
    }
}

void Au3Player::updatePlaybackState()
{
    // Until the engine applies a seek in its audio callback, its transport time still runs on
    // from before the seek: keep reporting the seek target (set by seek()) meanwhile
    const auto playbackMapper = m_playbackMapper.lock();
    if (!playbackMapper || !playbackMapper->isSeekPending()) {
        const double time = std::max(0.0, audioEngine()->transportTime());

        if (!muse::is_equal(time, m_playbackPosition.val.raw())) {
            m_playbackPosition.set(time);
        }
    }

    updateStreamState();
}

muse::secs_t Au3Player::playbackPosition() const
{
    return m_playbackPosition.val;
}

void Au3Player::updatePlaybackPosition()
{
    using namespace std::chrono;

    if (!globalContext()->currentProject()) {
        // Project closed but timer still firing; projectRef() would deref null.
        m_timer.stop();
        return;
    }

    const double sampleRate = audioEngine()->getPlaybackSampleRate();

    while (const auto callbackInfo = audioEngine()->consumeNextCallbackInfo()) {
        const auto targetConsumedSamples = static_cast<unsigned long long>(callbackInfo->numSamples)
                                           + (m_currentTarget ? m_currentTarget->consumedSamples : 0);
        const nanoseconds payloadDuration = callbackInfo->duration;

        auto dacTime = callbackInfo->dacTime;
        if (m_currentTarget && m_currentTarget->time > callbackInfo->dacTime) {
            // Jitter was observed in the hardware-thread callbacks on a macbook device: 4096 samples at 44.1kHz is 93ms, yet it
            // was called 10 times with 85ms intervals, then one time with 170ms, over and over again.
            dacTime = m_currentTarget->time;
        }

        const auto targetTime = dacTime + payloadDuration;
        m_currentTarget.emplace(targetTime, targetConsumedSamples);
    }

    if (!audioEngine()->isStreamActive(projectRef())) {
        updateStreamState();
        return;
    }

    if (!m_currentTarget.has_value()) {
        updatePlaybackState();
        return;
    }

    const auto timeDiff = duration_cast<milliseconds>(steady_clock::now() - m_currentTarget->time).count() / 1000.0;
    const auto extrapolation = static_cast<long long>(m_currentTarget->consumedSamples + timeDiff * sampleRate);
    // Never progress by more samples than really have been output.
    const auto expectedConsumedNow = std::min(static_cast<long long>(m_currentTarget->consumedSamples), extrapolation);

    if (static_cast<long long>(m_consumedSamplesSoFar) >= expectedConsumedNow) {
        // User isn't hearing audio yet - wait some more. (`expectedConsumedNow` can be negative.)
        return;
    }

    audioEngine()->updateTimePosition(expectedConsumedNow - m_consumedSamplesSoFar);
    m_consumedSamplesSoFar = expectedConsumedNow;
    updatePlaybackState();
}

muse::async::Channel<muse::secs_t> Au3Player::playbackPositionChanged() const
{
    return m_playbackPosition.ch;
}

Au3Project& Au3Player::projectRef() const
{
    const auto project = reinterpret_cast<Au3Project*>(globalContext()->currentProject()->au3ProjectPtr());
    return *project;
}

bool Au3Player::canStopTransport() const
{
    return audioEngine()->canStopTransport(projectRef());
}

TransportSequences Au3Player::makeTransportTracks(Au3TrackList& trackList, bool selectedOnly)
{
    TransportSequences result;
    {
        const auto range = trackList.Any<Au3WaveTrack>()
                           + (selectedOnly ? &Au3Track::IsSelected : &Au3Track::Any);
        for (auto pTrack : range) {
            result.playbackSequences.push_back(
                PlayableSequenceFactory::Create(*pTrack, pTrack->GetClipInterfaces()));
        }
    }
    return result;
}
