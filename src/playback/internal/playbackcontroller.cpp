/*
* Audacity: A Digital Audio Editor
*/
#include "playbackcontroller.h"

#include <algorithm>
#include <iterator>
#include <optional>

#include "framework/global/realfn.h"

#include "record/recordcommands.h"

#include "../playbackcommands.h"
#include "../playbacktypes.h"

using namespace muse;
using namespace au::audio;
using namespace au::playback;
using namespace muse::async;
using namespace muse::rcommand;

static const secs_t TIME_EPS = secs_t(1 / 1000.0);

namespace {
QString audioConfigurationFailureMessage(ApplyStatus status)
{
    switch (status) {
    case ApplyStatus::Busy:
        return muse::qtrc("playback", "Audio settings are already being changed.");
    case ApplyStatus::InvalidConfiguration:
        return muse::qtrc("playback", "The selected audio settings are invalid.");
    case ApplyStatus::InvalidRouting:
        return muse::qtrc("playback", "The selected audio routing is invalid.");
    case ApplyStatus::NoUsableAudioApi:
        return muse::qtrc("playback", "No usable audio API is available.");
    case ApplyStatus::NoAsioDevice:
        return muse::qtrc("playback", "No ASIO device is available.");
    case ApplyStatus::OwnerUnavailable:
        return muse::qtrc("playback", "The active audio stream could not be stopped.");
    case ApplyStatus::InternalError:
        return muse::qtrc("playback", "An internal error occurred while changing the audio settings.");
    case ApplyStatus::Applied:
    case ApplyStatus::NoChange:
        return {};
    }
    return {};
}

QString audioConfigurationMessage(const ApplyResult& result,
                                  QString message,
                                  const QString& restorationFailure)
{
    if (result.streamRestorationFailed) {
        if (!message.isEmpty()) {
            message += " ";
        }
        message += restorationFailure;
    }
    return message;
}
}

void PlaybackController::init()
{
    auto cd = commandDispatcher();
    cd->onRequest(this, PLAYBACK_TOGGLE_PLAY_PAUSE_COMMAND, [this]() { return togglePlayPauseAction(); });
    cd->onRequest(this, PLAYBACK_TOGGLE_PLAY_STOP_COMMAND, [this]() { return togglePlayStopAction(); });
    cd->onRequest(this, PLAYBACK_TOGGLE_PLAY_STOP_AND_SET_CURSOR_COMMAND, [this]() { return togglePlayStopAndSetCursorAction(); });
    cd->onRequest(this, PLAYBACK_PLAY_SELECTION_COMMAND, [this]() { return playSelectionAction(); });
    cd->onRequest<PlayFromStartCommand>(this, [this]() { return playFromStartAction(); });
    cd->onRequest(this, PLAYBACK_PLAY_TRACKS_COMMAND, [this](const Params& params) { return playTracksAction(params); });
    cd->onRequest(this, PLAYBACK_PAUSE_COMMAND, [this]() { return pauseAction(); });
    cd->onRequest(this, PLAYBACK_STOP_COMMAND, [this]() { return stopAction(); });
    cd->onRequest(this, PLAYBACK_REWIND_START_COMMAND, [this]() { return rewindToStartAction(); });
    cd->onRequest(this, PLAYBACK_REWIND_END_COMMAND, [this]() { return rewindToEndAction(); });
    cd->onRequest(this, PLAYBACK_SEEK_COMMAND, [this](const Params& params) { return onSeekAction(params); });
    cd->onRequest(this, PLAYBACK_CHANGE_PLAY_REGION_COMMAND, [this](const Params& params) { return onChangePlaybackRegionAction(params); });
    cd->onRequest(this, PLAYBACK_CHANGE_AUDIO_API_COMMAND, [this](const Params& params) { return setAudioApi(params); });
    cd->onRequest(this, PLAYBACK_CHANGE_PLAYBACK_DEVICE_COMMAND, [this](const Params& params) { return setAudioOutputDevice(params); });
    cd->onRequest(this, PLAYBACK_CHANGE_RECORDING_DEVICE_COMMAND, [this](const Params& params) { return setAudioInputDevice(params); });
    cd->onRequest(this, PLAYBACK_CHANGE_INPUT_CHANNELS_COMMAND, [this](const Params& params) { return setInputChannels(params); });
    cd->onRequest(this, PLAYBACK_RESCAN_DEVICES_COMMAND, [this]() { return rescanAudioDevices(); });

    cd->onRequest(this, PLAYBACK_TOGGLE_PLAY_REPEATS_COMMAND, [this]() { return togglePlayRepeats(); });
    cd->onRequest(this, PLAYBACK_TOGGLE_AUTOMATIC_PAN_COMMAND, [this]() { return toggleAutomaticallyPan(); });

    cd->onRequest(this, PLAYBACK_TOGGLE_LOOP_REGION_COMMAND, [this]() {
        toggleLoopPlayback();
        return make_ok();
    });
    cd->onRequest(this, PLAYBACK_CLEAR_LOOP_REGION_COMMAND, [this]() {
        clearLoopRegion();
        return make_ok();
    });
    cd->onRequest(this, PLAYBACK_SET_LOOP_REGION_TO_SELECTION_COMMAND, [this]() { return setLoopRegionToSelection(); });
    cd->onRequest(this, PLAYBACK_SET_SELECTION_TO_LOOP_COMMAND, [this]() { return setSelectionToLoop(); });
    cd->onRequest(this, PLAYBACK_SET_LOOP_REGION_IN_OUT_COMMAND, [this]() { return setLoopRegionInOut(); });
    cd->onRequest(this, PLAYBACK_TOGGLE_SELECTION_FOLLOWS_LOOP_REGION_COMMAND, [this]() { return setSelectionFollowsLoopRegion(); });
    cd->onRequest(this, PLAYBACK_TOGGLE_SELECTION_PLAYHEAD_LOCK_COMMAND, [this]() { return toggleSelectionPlayheadLock(); });

    cd->onRequest(this, PLAYBACK_INCREASE_SPEED_COMMAND, [this]() { return stepPlaybackSpeed(true); });
    cd->onRequest(this, PLAYBACK_DECREASE_SPEED_COMMAND, [this]() { return stepPlaybackSpeed(false); });
    cd->onRequest(this, PLAYBACK_TOGGLE_NORMAL_SPEED_COMMAND, [this]() { return toggleNormalPlaybackSpeed(); });

    cd->onRequest(this, PLAYBACK_TOGGLE_MUTE_FOCUSED_TRACK_COMMAND, [this]() { return toggleMuteFocusedTrack(); });
    cd->onRequest(this, PLAYBACK_TOGGLE_SOLO_FOCUSED_TRACK_COMMAND, [this]() { return toggleSoloFocusedTrack(); });
    cd->onRequest(this, PLAYBACK_MUTE_ALL_TRACKS_COMMAND, [this]() { return muteAllTracks(); });
    cd->onRequest(this, PLAYBACK_UNMUTE_ALL_TRACKS_COMMAND, [this]() { return unmuteAllTracks(); });
    cd->onRequest(this, PLAYBACK_MUTE_SELECTED_TRACKS_COMMAND, [this]() { return muteSelectedTracks(); });
    cd->onRequest(this, PLAYBACK_UNMUTE_SELECTED_TRACKS_COMMAND, [this]() { return unmuteSelectedTracks(); });
    cd->onRequest(this, PLAYBACK_SOLO_SELECTED_TRACKS_COMMAND, [this]() { return soloSelectedTracks(); });
    cd->onRequest(this, PLAYBACK_UNSOLO_SELECTED_TRACKS_COMMAND, [this]() { return unsoloSelectedTracks(); });
    cd->onRequest<SetSelectedTracksVolumeCommand>(this, [this](const SetSelectedTracksVolumeCommand& command) {
        return setSelectedTracksVolume(command);
    });
    cd->onRequest<SetSelectedTracksPanCommand>(this, [this](const SetSelectedTracksPanCommand& command) {
        return setSelectedTracksPan(command);
    });

    globalContext()->currentProjectChanged().onNotify(this, [this]() {
        onProjectChanged();
    });

    m_player = playback()->player();
    globalContext()->setPlayer(player());

    player()->playbackStatusChanged().onReceive(this, [this](PlaybackStatus) {
        m_isPlayingChanged.notify();
    });

    // No need to assert that we're on the main thread here: this is the init method of a controller...
    player()->playbackPositionChanged().onReceive(this, [this](const muse::secs_t&) {
        onPlaybackPositionChanged();
    });

    player()->loopRegionChanged().onNotify(this, [this](){
        m_loopRegionChanged.notify();
        if (playbackConfiguration()->selectionFollowsLoopRegion()) {
            setSelectionToLoop();
        }
    });

    selectionController()->dataSelectedStartTimeChanged().onReceive(this, [this](trackedit::secs_t) {
        onSelectionChanged();
    });

    selectionController()->dataSelectedEndTimeChanged().onReceive(this, [this](trackedit::secs_t) {
        onSelectionChanged();
    });

    audioEngine()->setPlaybackSpeed(playbackConfiguration()->playbackSpeed());
    playbackConfiguration()->playbackSpeedChanged().onNotify(this, [this]() {
        audioEngine()->setPlaybackSpeed(playbackConfiguration()->playbackSpeed());
    });

    audioEngine()->setPlaybackPreservePitch(playbackConfiguration()->preservePitchAtSpeed());
    playbackConfiguration()->preservePitchAtSpeedChanged().onNotify(this, [this]() {
        audioEngine()->setPlaybackPreservePitch(playbackConfiguration()->preservePitchAtSpeed());
    });

    recordController()->isRecordingChanged().onNotify(this, [this]() {
        m_isPlayAllowedChanged.notify();
    });

    audioDriverController()->usedOutputDeviceChanged().onReceive(this, [this](const std::string& device) {
        const std::string message = device.empty()
                                    ? muse::trc("playback", "No playback device is available.")
                                    : muse::qtrc("playback", "“%1” is now used for playback.")
                                    .arg(QString::fromStdString(device)).toStdString();
        toastService()->showInfo(muse::trc("playback", "Playback device changed"), message);
    });

    audioDriverController()->usedInputDeviceChanged().onReceive(this, [this](const std::string& device) {
        const std::string message = device.empty()
                                    ? muse::trc("playback", "No recording device is available.")
                                    : muse::qtrc("playback", "“%1” is now used for recording.")
                                    .arg(QString::fromStdString(device)).toStdString();
        toastService()->showInfo(muse::trc("playback", "Recording device changed"), message);
    });
}

void PlaybackController::deinit()
{
}

IPlayerPtr PlaybackController::player() const
{
    return m_player;
}

bool PlaybackController::isPlayAllowed() const
{
    return !recordController()->isRecording();
}

Notification PlaybackController::isPlayAllowedChanged() const
{
    return m_isPlayAllowedChanged;
}

bool PlaybackController::isPlaying() const
{
    //! NOTE: while recording (including the lead-in pre-roll) the audio is driven by the
    //! record stream, not the player. Report not-playing so every caller sees the same
    //! state as on the normal record path, where the player stays stopped throughout.
    //! Otherwise pausing/resuming the lead-in leaves the player "running" and, e.g., the
    //! record button gets disabled mid-recording.
    if (recordController()->isRecording()) {
        return false;
    }

    return player()->playbackStatus() == PlaybackStatus::Running;
}

bool PlaybackController::isPaused() const
{
    return player()->playbackStatus() == PlaybackStatus::Paused;
}

bool PlaybackController::isStopped() const
{
    return player()->playbackStatus() == PlaybackStatus::Stopped;
}

bool PlaybackController::isLoopRegionActive() const
{
    au::project::IAudacityProjectPtr prj = globalContext()->currentProject();

    return prj ? player()->isLoopRegionActive() : false;
}

PlaybackRegion PlaybackController::selectionPlaybackRegion() const
{
    if (!selectionController()->timeSelectionIsEmpty()) {
        return { selectionController()->dataSelectedStartTime(),
                 selectionController()->dataSelectedEndTime() };
    }

    return PlaybackRegion();
}

Notification PlaybackController::isPlayingChanged() const
{
    return m_isPlayingChanged;
}

muse::secs_t PlaybackController::lastPlaybackSeekTime() const
{
    return m_lastPlaybackSeekTime;
}

muse::async::Notification PlaybackController::lastPlaybackSeekTimeChanged() const
{
    return m_lastPlaybackSeekTimeChanged;
}

PlaybackStatus PlaybackController::playbackStatus() const
{
    return player()->playbackStatus();
}

void PlaybackController::stopAndSeekToLastSeekTime()
{
    if (isSeekLineLockedToPlayhead()) {
        //! NOTE: the seek line follows the playhead, so leave it where playback stops; take
        //! the exact position rather than the last position update, which may lag behind it
        stopAndSeekToPlaybackPosition();
        //! NOTE: move the selection anchor too, so that a Shift+click extends the selection
        //! from where playback stopped, not from the click before playback
        selectionController()->setSelectionStartTime(lastPlaybackSeekTime());
        return;
    }

    stop();

    doSeek(lastPlaybackSeekTime(), false);
}

void PlaybackController::stopAndSeekToPlaybackPosition()
{
    const muse::secs_t stopPosition = playbackPosition();

    stop();

    doSeek(stopPosition, false);
}

Channel<uint32_t> PlaybackController::midiTickPlayed() const
{
    return m_tickPlayed;
}

muse::async::Channel<au::playback::TrackId> PlaybackController::trackAdded() const
{
    return m_trackAdded;
}

muse::async::Channel<au::playback::TrackId> PlaybackController::trackRemoved() const
{
    return m_trackRemoved;
}

// ISoloMuteState::SoloMuteState PlaybackController::trackSoloMuteState(const TrackId& trackId) const
// {
// }

// void PlaybackController::setTrackSoloMuteState(const TrackId& trackId,
//                                                const ISoloMuteState::SoloMuteState& state) const
// {
// }

void PlaybackController::onProjectChanged()
{
    au::project::IAudacityProjectPtr prj = globalContext()->currentProject();
    if (prj) {
        prj->aboutCloseBegin().onNotify(this, [this]() {
            stopAndSeekToLastSeekTime();
        });

        doSeek(0.0, false); // TODO: get the previous position from the project data
    }
}

void PlaybackController::onSelectionChanged()
{
    if (isStopped() || !m_playedSelection) {
        return;
    }

    const PlaybackRegion selection = selectionPlaybackRegion();
    if (selection.isValid()) {
        doChangePlaybackRegion(selection);
        m_playedSelection->region = selection;
        if (!isPlaybackPositionAfter(selection.end)) {
            m_playedSelection->seekedPastTheEnd = false;
        }
    }
}

void PlaybackController::onPlaybackPositionChanged()
{
    if (!isPlaying()) {
        //! NOTE: seek() also reports positions while stopped or recording
        return;
    }

    //! NOTE: before the end check below, which stops the player: the seek line must reach
    //! the position where playback ends
    moveSeekLineToPlayhead();

    if (!hasReachedPlaybackEnd()) {
        return;
    }

    if (m_playedSelection && !m_playedSelection->seekedPastTheEnd) {
        stop();
    } else if (isPlaybackPositionAtOrAfter(playableEndTime())) {
        stopAndSeekToLastSeekTime();
    } else {
        stop();
    }
}

muse::Ret PlaybackController::togglePlayPauseAction()
{
    //! NOTE: while recording, the play/pause button pauses the recorder so it stays a
    //! single action.
    if (!recordController()->isRecording()) {
        return togglePlay(TogglePlayMode::PlayPause);
    }

    if (recordController()->isLeadInRecording()) {
        //! NOTE: during the lead-in pre-roll the audio is driven by the record stream, not by
        //! the player, so its status is not Running and togglePlay() can't see it as playing.
        //! Toggle the shared stream directly: pause it, or resume it if already paused.
        isPaused() ? doResume() : doPause();
    } else {
        commandDispatcher()->dispatch(record::RECORD_PAUSE_COMMAND);
    }

    return make_ok();
}

muse::Ret PlaybackController::togglePlayStopAction()
{
    if (recordController()->isRecording()) {
        commandDispatcher()->dispatch(record::RECORD_STOP_COMMAND);
        return make_ok();
    }

    return togglePlay(TogglePlayMode::PlayStop);
}

muse::Ret PlaybackController::togglePlayStopAndSetCursorAction()
{
    return togglePlay(TogglePlayMode::PlayStopAndSetCursor);
}

muse::Ret PlaybackController::togglePlay(TogglePlayMode mode)
{
    if (!isPlayAllowed()) {
        LOGW() << "playback not allowed";
        return make_ret(Ret::Code::Busy);
    }

    if (isPlaying()) {
        switch (mode) {
        case TogglePlayMode::PlayStopAndSetCursor:
            stopAndSeekToPlaybackPosition();
            break;
        case TogglePlayMode::PlayStop:
            stopAndSeekToLastSeekTime();
            break;
        case TogglePlayMode::PlayPause:
            doPause();
            break;
        }

        return make_ok();
    }

    if (isPaused()) {
        doResume();
        return make_ok();
    }

    if (isStopped()) {
        if (isPlaybackPositionAtOrAfter(playableEndTime())) {
            //! NOTE: on the playable end: restart from the cursor, or from the project start
            //! when the cursor is on the end too
            doSeek(isPlaybackStartPositionValid() ? lastPlaybackSeekTime() : secs_t(0.0), false);
        } else if (hasReachedPlaybackEnd()) {
            //! NOTE: reached the end of a played selection/region — continue from the
            //! playhead rather than the region start, so the next play resumes where it
            //! left off instead of jumping back
            doSeek(playbackPosition(), false);
        }

        doPlay();
    }

    return make_ok();
}

void PlaybackController::doPlay()
{
    IF_ASSERT_FAILED(player()) {
        return;
    }

    if (m_pausedResumePos) {
        // Resuming a stream that a device change tore down while paused: start
        // at the pause position, leaving the play region and the seek anchor
        // untouched. Any explicit reposition since the teardown (seek, region
        // change, stop, play-selection) has already cleared the pending
        // position; a project that shrank below it makes it unplayable.
        const muse::secs_t position = *m_pausedResumePos;
        m_pausedResumePos.reset();
        if (position < playableEndTime()) {
            player()->play(position);
            return;
        }
    }

    m_playedSelection.reset();

    //! NOTE: play from the cursor to the playable end
    const muse::secs_t end = playableEndTime();
    const muse::secs_t start = lastPlaybackSeekTime();
    if (end > start) {
        doChangePlaybackRegion({ start, end });
    } else {
        LOGW() << "playback region is not valid";
    }

    if (!isPlaybackStartPositionValid()) {
        return;
    }

    if (isStopped()) {
        //! NOTE: pass the start explicitly: when a loop region is active the play region
        //! cannot be updated, and playback must still start from the playhead, not from
        //! the loop region start
        player()->play(lastPlaybackSeekTime());
    } else {
        player()->play();
    }
}

muse::Ret PlaybackController::playSelectionAction()
{
    if (!isPlayAllowed()) {
        LOGW() << "playback not allowed";
        return make_ret(Ret::Code::Busy);
    }

    if (!isStopped()) {
        //! NOTE: just stop, without seek
        stop();
    }

    m_playedSelection.reset();

    const PlaybackRegion selection = selectionPlaybackRegion();
    if (!selection.isValid()) {
        return make_ret(Ret::Code::NotSupported);
    }

    doChangePlaybackRegion(selection);

    //! NOTE: before the start check: the selection is playable to its end, even past the last clip
    m_playedSelection = PlayedSelection { selection };

    if (!isPlaybackStartPositionValid()) {
        m_playedSelection.reset();
        return make_ret(Ret::Code::NotSupported);
    }

    if (isLoopRegionActive()) {
        //! NOTE: the play region cannot be updated while a loop region is active —
        //! play the selected range directly so the selection is played, not the loop region
        player()->playRange(selection);
    } else {
        player()->play();
    }

    return make_ok();
}

muse::Ret PlaybackController::playFromStartAction()
{
    if (!isPlayAllowed()) {
        LOGW() << "playback not allowed";
        return make_ret(Ret::Code::Busy);
    }

    if (!isStopped()) {
        stop();
    }

    doSeek(0.0, false);
    doPlay();
    return make_ok();
}

muse::Ret PlaybackController::playTracksAction(const Params&)
{
    // this is not implemented yet
    /*
    IF_ASSERT_FAILED(q.contains("trackList")) {
        return;
    }
    IF_ASSERT_FAILED(q.contains("startTime")) {
        return;
    }
    IF_ASSERT_FAILED(q.contains("endTime")) {
        return;
    }
    IF_ASSERT_FAILED(q.contains("options")) {
        return;
    }

    const std::shared_ptr<TrackList> trackList = q.param("trackList").toObject<TrackList>();
    const double startTime = q.param("startTime").toDouble();
    const double endTime = q.param("endTime").toDouble();
    const PlayTracksOptions options = q.param("options").toObject<PlayTracksOptions>();
    muse::Ret ret = player()->playTracks(*trackList, startTime, endTime, options);
    if (!ret.success()) {
        LOGE() << "playTracks failed: " << ret.toString();
    }
    */
    return make_ret(Ret::Code::NotImplemented);
}

muse::Ret PlaybackController::rewindToStartAction()
{
    //! NOTE: In Audacity 3 we can't rewind while playing
    stopAndSeekToLastSeekTime();

    doSeek(0.0, false);

    selectionController()->resetTimeSelection();
    return make_ok();
}

muse::Ret PlaybackController::rewindToEndAction()
{
    //! NOTE: In Audacity 3 we can't rewind while playing
    setLastPlaybackSeekTime(totalPlayTime());
    stopAndSeekToLastSeekTime();

    selectionController()->resetTimeSelection();
    return make_ok();
}

muse::Ret PlaybackController::onSeekAction(const Params& params)
{
    IF_ASSERT_FAILED(params.contains(PLAYBACK_SEEK_TIME_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }
    IF_ASSERT_FAILED(params.contains(PLAYBACK_SEEK_TRIGGER_PLAY_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    if (recordController()->isRecording()) {
        return make_ret(Ret::Code::Busy);
    }

    const muse::secs_t secs = params.at(PLAYBACK_SEEK_TIME_PARAM).toDouble();
    const bool triggerPlay = params.at(PLAYBACK_SEEK_TRIGGER_PLAY_PARAM).toBool();

    const bool isSeekStartPositionValid = isSeekPositionValid(secs);

    if (m_playedSelection && !isStopped() && triggerPlay && isSeekStartPositionValid) {
        seekWhilePlayingSelection(secs);
        return make_ok();
    }

    //! NOTE: any other seek ends the selection playback
    m_playedSelection.reset();

    if (isPaused() || (!isSeekStartPositionValid)) {
        player()->stop();
    }

    doSeek(secs, triggerPlay);

    if (triggerPlay && !isPlaying() && isSeekStartPositionValid) {
        //! NOTE: with an active loop region play() would start at the loop start
        player()->play(secs);
    }

    return make_ok();
}

//! A seek within the playable range while a selection is being played: the selection keeps
//! bounding the playback, like a loop region keeps looping, except past its end, from where
//! playback runs on to the playable end
void PlaybackController::seekWhilePlayingSelection(const muse::secs_t secs)
{
    const PlaybackRegion selection = m_playedSelection->region;
    const bool pastTheEnd = secs > selection.end;

    //! NOTE: before the seek, as the player reports the new position re-entrantly
    m_playedSelection->seekedPastTheEnd = pastTheEnd;

    // Check if we can seek on the fly or if we must stop before. If we started the play-selection
    // command with looping ON, the old (non-default) playback policy was chosen. If the loop was
    // turned off since and we're still with the non-default, a stop is needed first.
    // TODO: This is a mess and the fundaments will have to be reworked.
    if (isPlaying() && !isLoopRegionActive() && player()->isPlayingWithDefaultPolicy()) {
        doSeek(secs, true);
    } else {
        //! NOTE: a seek tears a paused stream down, and the others cannot be repositioned within
        //! the selection by the engine: restart from the seek time
        player()->stop();
        doSeek(secs, false);
        if (isLoopRegionActive()) {
            if (pastTheEnd) {
                player()->play(secs);
            } else {
                player()->playRange({ secs, selection.end });
            }
        } else {
            //! NOTE: the seek collapsed the play region onto the cursor
            player()->setPlaybackRegion(selection);
            player()->play(secs);
        }
    }
}

void PlaybackController::doSeek(const muse::secs_t secs, bool applyIfPlaying)
{
    IF_ASSERT_FAILED(player()) {
        return;
    }

    m_pausedResumePos.reset();
    player()->seek(secs, applyIfPlaying);
    setLastPlaybackSeekTime(secs);
    m_pauseShouldStopPlayback = false;
}

muse::Ret PlaybackController::onChangePlaybackRegionAction(const Params& params)
{
    IF_ASSERT_FAILED(params.contains(PLAYBACK_CHANGE_PLAY_REGION_START_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }
    IF_ASSERT_FAILED(params.contains(PLAYBACK_CHANGE_PLAY_REGION_END_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    const muse::secs_t start = params.at(PLAYBACK_CHANGE_PLAY_REGION_START_PARAM).toDouble();
    const muse::secs_t end = params.at(PLAYBACK_CHANGE_PLAY_REGION_END_PARAM).toDouble();

    doChangePlaybackRegion({ start, end });
    return make_ok();
}

void PlaybackController::doChangePlaybackRegion(const PlaybackRegion& region)
{
    m_pausedResumePos.reset();

    if (isStopped() || m_playedSelection) {
        player()->setPlaybackRegion(region);
    }

    if (region.isValid()) {
        setLastPlaybackSeekTime(region.start);
    }
}

muse::Ret PlaybackController::pauseAction()
{
    doPause();
    return make_ok();
}

void PlaybackController::doPause()
{
    IF_ASSERT_FAILED(player()) {
        return;
    }

    if (m_pauseShouldStopPlayback && isPlaying()) {
        m_pauseShouldStopPlayback = false;
        stopAndSeekToLastSeekTime();
        return;
    }

    player()->pause();
}

muse::Ret PlaybackController::stopAction()
{
    //! NOTE: the stop button is a single action; the controller decides whether it
    //! stops the recorder or the player.
    if (recordController()->isRecording()) {
        commandDispatcher()->dispatch(record::RECORD_STOP_COMMAND);
        return make_ok();
    }

    stopAndSeekToLastSeekTime();
    return make_ok();
}

void PlaybackController::stop()
{
    IF_ASSERT_FAILED(player()) {
        return;
    }
    m_pauseShouldStopPlayback = false;
    m_pausedResumePos.reset();
    m_playedSelection.reset();
    player()->stop();
}

AudioStreamRestorer PlaybackController::suspendForAudioConfiguration(AudioStreamKind streamKind)
{
    const auto suspendRecording = [this]() -> AudioStreamRestorer {
        // Recording is intentionally not resumed after reconfiguration.
        if (!record()->stop() || !ensurePhysicalStreamStopped()) {
            return {};
        }
        return [] { return true; };
    };

    if (recordController()->isRecording()) {
        return suspendRecording();
    }

    const bool wasPlaying = isPlaying();
    const bool wasPaused = isPaused();
    if (wasPlaying || wasPaused) {
        const muse::secs_t position = player()->playbackPosition();
        stop();
        if (!ensurePhysicalStreamStopped()) {
            return {};
        }
        if (wasPaused) {
            m_pausedResumePos = position;
        }
        return [this, wasPlaying, position]() {
            if (!wasPlaying) {
                return true;
            }
            player()->play(position);
            return isPlaying();
        };
    }

    switch (streamKind) {
    case AudioStreamKind::Recording:
        return suspendRecording();

    case AudioStreamKind::Monitoring: {
        const auto project = globalContext()->currentProject();
        if (!project) {
            return {};
        }
        auto au3Project = reinterpret_cast<AudacityProject*>(project->au3ProjectPtr());
        audioEngine()->stopMonitoring();
        if (!ensurePhysicalStreamStopped()) {
            return {};
        }
        return [this, au3Project]() {
                if (audioDriverController()->inputDevices().empty() || audioDriverController()->inputChannelsAvailable() <= 0) {
                    return true;
                }

                audioEngine()->startMonitoring(*au3Project);
                return audioEngine()->isMonitoring();
            };
    }

    case AudioStreamKind::Playback:
        if (!ensurePhysicalStreamStopped()) {
            return {};
        }
        return [] { return true; };
    }
    return {};
}

bool PlaybackController::ensurePhysicalStreamStopped()
{
    if (!audioEngine()) {
        return false;
    }
    if (audioEngine()->currentStream()) {
        audioEngine()->stopTransport();
    }
    return !audioEngine()->currentStream();
}

void PlaybackController::doResume()
{
    IF_ASSERT_FAILED(player()) {
        return;
    }

    player()->resume();
}

muse::Ret PlaybackController::togglePlayRepeats()
{
    NOT_IMPLEMENTED;

    // configuration()->setIsPlayRepeatsEnabled(!playRepeatsEnabled);

    return make_ret(Ret::Code::NotImplemented);
}

muse::Ret PlaybackController::toggleAutomaticallyPan()
{
    NOT_IMPLEMENTED;

    // configuration()->setIsAutomaticallyPanEnabled(!panEnabled);

    return make_ret(Ret::Code::NotImplemented);
}

muse::Ret PlaybackController::toggleMuteFocusedTrack()
{
    const trackedit::TrackId trackId = trackNavigationController()->focusedTrack();
    trackPlaybackControl()->setMuted(trackId, !trackPlaybackControl()->muted(trackId));
    return make_ok();
}

muse::Ret PlaybackController::toggleSoloFocusedTrack()
{
    const trackedit::TrackId trackId = trackNavigationController()->focusedTrack();
    trackPlaybackControl()->setSolo(trackId, !trackPlaybackControl()->solo(trackId));
    return make_ok();
}

muse::Ret PlaybackController::muteAllTracks()
{
    trackedit::ITrackeditProjectPtr project = globalContext()->currentTrackeditProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackPlaybackControl()->setMuted(project->trackIdList(), true);
    return make_ok();
}

muse::Ret PlaybackController::unmuteAllTracks()
{
    trackedit::ITrackeditProjectPtr project = globalContext()->currentTrackeditProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackPlaybackControl()->setMuted(project->trackIdList(), false);
    return make_ok();
}

muse::Ret PlaybackController::muteSelectedTracks()
{
    const trackedit::TrackIdList tracks = tracksForInteraction();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackPlaybackControl()->setMuted(tracks, true);
    return make_ok();
}

muse::Ret PlaybackController::unmuteSelectedTracks()
{
    const trackedit::TrackIdList tracks = tracksForInteraction();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackPlaybackControl()->setMuted(tracks, false);
    return make_ok();
}

muse::Ret PlaybackController::soloSelectedTracks()
{
    const trackedit::TrackIdList tracks = tracksForInteraction();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackPlaybackControl()->setSolo(tracks, true);
    return make_ok();
}

muse::Ret PlaybackController::unsoloSelectedTracks()
{
    const trackedit::TrackIdList tracks = tracksForInteraction();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    trackPlaybackControl()->setSolo(tracks, false);
    return make_ok();
}

muse::Ret PlaybackController::setSelectedTracksVolume(const SetSelectedTracksVolumeCommand& command)
{
    const trackedit::TrackIdList tracks = audioTracksForInteraction();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    for (const trackedit::TrackId trackId : tracks) {
        trackPlaybackControl()->setVolume(trackId, static_cast<volume_dbfs_t>(command.volume), true);
    }
    return make_ok();
}

muse::Ret PlaybackController::setSelectedTracksPan(const SetSelectedTracksPanCommand& command)
{
    const trackedit::TrackIdList tracks = audioTracksForInteraction();
    if (tracks.empty()) {
        return make_ret(Ret::Code::NotSupported);
    }

    for (const trackedit::TrackId trackId : tracks) {
        trackPlaybackControl()->setPan(trackId, static_cast<pan_t>(command.pan / 100.0), true);
    }
    return make_ok();
}

au::trackedit::TrackIdList PlaybackController::tracksForInteraction() const
{
    const trackedit::TrackIdList selected = selectionController()->selectedTracks();
    if (!selected.empty()) {
        return selected;
    }

    const trackedit::TrackId focused = trackNavigationController()->focusedTrack();
    if (focused == trackedit::INVALID_TRACK) {
        return {};
    }

    return { focused };
}

au::trackedit::TrackIdList PlaybackController::audioTracksForInteraction() const
{
    const trackedit::ITrackeditProjectPtr project = globalContext()->currentTrackeditProject();
    if (!project) {
        return {};
    }

    trackedit::TrackIdList result;
    std::ranges::copy_if(tracksForInteraction(), std::back_inserter(result), [&project](const trackedit::TrackId trackId) {
        const std::optional<trackedit::Track> track = project->track(trackId);
        return track && track->type != trackedit::TrackType::Label;
    });
    return result;
}

void PlaybackController::toggleLoopPlayback()
{
    setLoopRegionActive(!isLoopRegionActive());
}

PlaybackRegion PlaybackController::loopRegion() const
{
    return player()->loopRegion();
}

void PlaybackController::setLoopRegion(const PlaybackRegion& region)
{
    player()->setLoopRegion(region);
}

void PlaybackController::setLoopRegionStart(const muse::secs_t time)
{
    player()->setLoopRegionStart(time);
}

void PlaybackController::setLoopRegionEnd(const muse::secs_t time)
{
    player()->setLoopRegionEnd(time);
}

void PlaybackController::setLoopRegionActive(const bool active)
{
    player()->setLoopRegionActive(active);

    if (!active && !isStopped()) {
        //! NOTE: the play region keeps the loop bounds: give the running playback its range back
        player()->setPlaybackRegion(m_playedSelection ? m_playedSelection->region
                                    : PlaybackRegion { lastPlaybackSeekTime(), playableEndTime() });
    }
}

void PlaybackController::clearLoopRegion()
{
    player()->clearLoopRegion();
}

void PlaybackController::setLastPlaybackSeekTime(muse::secs_t secs)
{
    if (muse::RealIsEqual(lastPlaybackSeekTime(), secs)) {
        return;
    }

    m_lastPlaybackSeekTime = secs;
    m_pauseShouldStopPlayback = isPlaying();
    m_lastPlaybackSeekTimeChanged.notify();
}

void PlaybackController::loopEditingBegin()
{
    player()->loopEditingBegin();
}

void PlaybackController::loopEditingEnd()
{
    player()->loopEditingEnd();
}

bool PlaybackController::isLoopRegionClear() const
{
    return player()->isLoopRegionClear();
}

muse::async::Notification PlaybackController::loopRegionChanged() const
{
    return m_loopRegionChanged;
}

muse::Ret PlaybackController::setLoopRegionToSelection()
{
    double start = 0;
    double end = 0;

    if (!selectionController()->timeSelectionIsEmpty()) {
        start = selectionController()->dataSelectedStartTime();
        end = selectionController()->dataSelectedEndTime();
    } else {
        auto itemStart = selectionController()->leftMostSelectedItemStartTime();
        auto itemEnd = selectionController()->rightMostSelectedItemEndTime();
        if (itemStart.has_value() && itemEnd.has_value()) {
            start = itemStart.value();
            end = itemEnd.value();
        } else {
            player()->clearLoopRegion();
            return make_ok();
        }
    }

    player()->setLoopRegion({ start, end });
    return make_ok();
}

muse::Ret PlaybackController::setSelectionToLoop()
{
    PlaybackRegion loopRegion = player()->loopRegion();

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    trackedit::TrackIdList tracks = prj->trackIdList();

    selectionController()->setSelectedTracks(tracks, false);
    selectionController()->setDataSelectedStartTime(loopRegion.start, false);
    selectionController()->setDataSelectedEndTime(loopRegion.end, true);
    return make_ok();
}

muse::Ret PlaybackController::setLoopRegionInOut()
{
    PlaybackRegion region = player()->loopRegion();

    muse::UriQuery loopRegionInOutUri("audacity://playback/loop_region_in_out");
    loopRegionInOutUri.addParam("title", muse::Val(muse::trc("trackedit", "Set looping region in/out")));
    loopRegionInOutUri.addParam("start", muse::Val(static_cast<double>(region.start)));
    loopRegionInOutUri.addParam("end", muse::Val(static_cast<double>(region.end)));

    RetVal<Val> rv = interactive()->openSync(loopRegionInOutUri);
    if (!rv.ret.success()) {
        return make_ret(Ret::Code::Cancel);
    }

    QVariantMap vals = rv.val.toQVariant().toMap();

    player()->setLoopRegion({ vals["start"].toDouble(), vals["end"].toDouble() });
    return make_ok();
}

muse::Ret PlaybackController::setSelectionFollowsLoopRegion()
{
    playbackConfiguration()->setSelectionFollowsLoopRegion(!playbackConfiguration()->selectionFollowsLoopRegion());
    return make_ok();
}

muse::Ret PlaybackController::toggleSelectionPlayheadLock()
{
    playbackConfiguration()->setSelectionPlayheadLock(!playbackConfiguration()->selectionPlayheadLock());
    return make_ok();
}

bool PlaybackController::isSeekLineLockedToPlayhead() const
{
    if (!playbackConfiguration()->selectionPlayheadLock()) {
        return false;
    }

    if (!isPlaying() && !isPaused()) {
        return false;
    }

    if (recordController()->isRecording()) {
        return false;
    }

    //! NOTE: a time selection, or playing it, keeps the seek line at the selection
    if (m_playedSelection || !selectionController()->timeSelectionIsEmpty()) {
        return false;
    }

    //! NOTE: the user placed the seek line while playing; leave it there
    if (m_pauseShouldStopPlayback) {
        return false;
    }

    return true;
}

void PlaybackController::moveSeekLineToPlayhead()
{
    if (!isSeekLineLockedToPlayhead()) {
        return;
    }

    const muse::secs_t position = playbackPosition();
    if (muse::RealIsEqual(m_lastPlaybackSeekTime, position)) {
        return;
    }

    //! NOTE: not setLastPlaybackSeekTime(): that marks a seek made by the user while
    //! playing, which turns the next pause into a stop
    m_lastPlaybackSeekTime = position;
    m_lastPlaybackSeekTimeChanged.notify();
}

muse::Ret PlaybackController::stepPlaybackSpeed(const bool faster)
{
    constexpr double tolerance = 0.001;
    const double speed = playbackConfiguration()->playbackSpeed();
    const std::vector<double>& presets = PLAYBACK_SPEED_PRESETS;

    if (faster) {
        const auto it = std::find_if(presets.begin(), presets.end(), [&](const double preset) {
            return preset > speed + tolerance;
        });
        if (it != presets.end()) {
            playbackConfiguration()->setPlaybackSpeed(*it);
        }
    } else {
        const auto it = std::find_if(presets.rbegin(), presets.rend(), [&](const double preset) {
            return preset < speed - tolerance;
        });
        if (it != presets.rend()) {
            playbackConfiguration()->setPlaybackSpeed(*it);
        }
    }

    return make_ok();
}

muse::Ret PlaybackController::toggleNormalPlaybackSpeed()
{
    const bool isNormal = muse::is_equal(playbackConfiguration()->playbackSpeed(), NORMAL_PLAYBACK_SPEED);
    playbackConfiguration()->setPlaybackSpeed(isNormal ? playbackConfiguration()->lastAlteredPlaybackSpeed() : NORMAL_PLAYBACK_SPEED);

    return make_ok();
}

muse::Ret PlaybackController::setAudioApi(const Params& params)
{
    IF_ASSERT_FAILED(params.contains(PLAYBACK_CHANGE_AUDIO_API_INDEX_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    const int index = params.at(PLAYBACK_CHANGE_AUDIO_API_INDEX_PARAM).toInt();
    const auto values = audioDriverController()->apis();
    if (index < 0 || static_cast<size_t>(index) >= values.size()) {
        return make_ret(Ret::Code::BadArgs);
    }
    AudioConfigurationChange change;
    change.api = values[index];
    return handleAudioConfigurationResult(audioDriverController()->apply(iocContext(), change));
}

muse::Ret PlaybackController::setAudioOutputDevice(const Params& params)
{
    AudioConfigurationChange change;
    if (params.at(PLAYBACK_CHANGE_PLAYBACK_DEVICE_IS_DEFAULT_PARAM, muse::Val(false)).toBool()) {
        change.outputDevice = AudioDeviceSelection {};
    } else {
        IF_ASSERT_FAILED(params.contains(PLAYBACK_CHANGE_PLAYBACK_DEVICE_INDEX_PARAM)) {
            return make_ret(Ret::Code::BadArgs);
        }

        const int index = params.at(PLAYBACK_CHANGE_PLAYBACK_DEVICE_INDEX_PARAM).toInt();
        const auto values = audioDriverController()->outputDevices();
        if (index < 0 || static_cast<size_t>(index) >= values.size()) {
            return make_ret(Ret::Code::BadArgs);
        }
        change.outputDevice = values[index];
    }
    return handleAudioConfigurationResult(audioDriverController()->apply(iocContext(), change));
}

muse::Ret PlaybackController::setAudioInputDevice(const Params& params)
{
    AudioConfigurationChange change;
    if (params.at(PLAYBACK_CHANGE_RECORDING_DEVICE_IS_DEFAULT_PARAM, muse::Val(false)).toBool()) {
        change.inputDevice = AudioDeviceSelection {};
    } else {
        IF_ASSERT_FAILED(params.contains(PLAYBACK_CHANGE_RECORDING_DEVICE_INDEX_PARAM)) {
            return make_ret(Ret::Code::BadArgs);
        }

        const int index = params.at(PLAYBACK_CHANGE_RECORDING_DEVICE_INDEX_PARAM).toInt();
        const auto values = audioDriverController()->inputDevices();
        if (index < 0 || static_cast<size_t>(index) >= values.size()) {
            return make_ret(Ret::Code::BadArgs);
        }
        change.inputDevice = values[index];
    }
    return handleAudioConfigurationResult(audioDriverController()->apply(iocContext(), change));
}

muse::Ret PlaybackController::setInputChannels(const Params& params)
{
    IF_ASSERT_FAILED(params.contains(PLAYBACK_CHANGE_INPUT_CHANNELS_INDEX_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    const int channels = params.at(PLAYBACK_CHANGE_INPUT_CHANNELS_INDEX_PARAM).toInt();
    AudioConfigurationChange change;
    change.inputChannels = channels;
    return handleAudioConfigurationResult(audioDriverController()->apply(iocContext(), change));
}

muse::Ret PlaybackController::rescanAudioDevices()
{
    const auto result = audioDriverController()->rescan();
    if (!result.succeeded()) {
        if (interactive()) {
            const auto message = audioConfigurationMessage(
                result,
                audioConfigurationFailureMessage(result.status),
                muse::qtrc("playback", "The previous audio state could not be restored."));
            interactive()->error(muse::qtrc("playback", "Unable to rescan audio devices").toStdString(),
                                 message.toStdString());
        }
        return make_ret(Ret::Code::UnknownError);
    }

    const auto notice = audioConfigurationMessage(
        result,
        {},
        muse::qtrc("playback", "The audio stream could not be restored after rescanning audio devices."));
    if (!notice.isEmpty() && interactive()) {
        interactive()->warning(muse::qtrc("playback", "Audio devices").toStdString(),
                               notice.toStdString());
    }
    return make_ok();
}

muse::Ret PlaybackController::handleAudioConfigurationResult(const ApplyResult& result)
{
    if (!result.succeeded()) {
        if (interactive()) {
            const auto message = audioConfigurationMessage(
                result,
                audioConfigurationFailureMessage(result.status),
                muse::qtrc("playback", "The previous audio state could not be restored."));
            interactive()->error(muse::qtrc("playback", "Unable to change audio settings").toStdString(),
                                 message.toStdString());
        }
        return make_ret(Ret::Code::UnknownError);
    }

    const auto notice = audioConfigurationMessage(
        result,
        {},
        muse::qtrc("playback", "The audio stream could not be restored after changing the audio settings."));
    if (!notice.isEmpty() && interactive()) {
        interactive()->warning(muse::qtrc("playback", "Audio settings").toStdString(),
                               notice.toStdString());
    }
    return make_ok();
}

void PlaybackController::subscribeOnAudioParamsChanges()
{
    NOT_IMPLEMENTED;
}

void PlaybackController::initMuteStates()
{
    NOT_IMPLEMENTED;
}

void PlaybackController::updateSoloMuteStates()
{
    NOT_IMPLEMENTED;
}

bool PlaybackController::isPlaybackPositionAtOrAfter(const secs_t time) const
{
    return playbackPosition() >= time - TIME_EPS;
}

bool PlaybackController::isPlaybackPositionAfter(const secs_t time) const
{
    return playbackPosition() > time + TIME_EPS;
}

//! The end of the current play range, bounded by the playable end
muse::secs_t PlaybackController::playbackEndTime() const
{
    const secs_t playableEnd = playableEndTime();
    if (isLoopRegionActive()) {
        //! NOTE: the loop region end is the engine's business: it wraps there, or runs on past it
        return playableEnd;
    }

    if (m_playedSelection && m_playedSelection->seekedPastTheEnd) {
        return playableEnd;
    }

    const PlaybackRegion playbackRegion = player()->playbackRegion();
    return playbackRegion.isValid() ? std::min(playbackRegion.end, playableEnd) : playableEnd;
}

//! The player's playable end, or the end of the played selection when it reaches past it
muse::secs_t PlaybackController::playableEndTime() const
{
    const secs_t playableEnd = player()->playableEndTime();
    if (m_playedSelection) {
        return std::max(playableEnd, m_playedSelection->region.end);
    }
    return playableEnd;
}

//! Non-looped playback has run to the end of its range. While looping the engine wraps by
//! itself; past the loop region it runs on to the playable end, which ends like any run
bool PlaybackController::hasReachedPlaybackEnd() const
{
    if (isLoopRegionActive() && !isPlaybackPositionAfter(loopRegion().end)) {
        return false;
    }

    return isPlaybackPositionAtOrAfter(playbackEndTime());
}

bool PlaybackController::isPlaybackStartPositionValid() const
{
    return lastPlaybackSeekTime() < playableEndTime();
}

//! Within the playable range the engine seeks anywhere, in or out of the current play range
bool PlaybackController::isSeekPositionValid(const muse::secs_t& seekTime) const
{
    return seekTime < playableEndTime();
}

muse::secs_t PlaybackController::playbackPosition() const
{
    return player()->playbackPosition();
}

muse::secs_t PlaybackController::totalPlayTime() const
{
    project::IAudacityProjectPtr project = globalContext()->currentProject();
    if (!project) {
        return 0;
    }

    return project->trackeditProject()->totalTime();
}

Notification PlaybackController::totalPlayTimeChanged() const
{
    return m_totalPlayTimeChanged;
}
