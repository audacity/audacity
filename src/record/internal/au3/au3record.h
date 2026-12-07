/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include <memory>
#include <optional>
#include <vector>

#include "framework/global/async/asyncable.h"
#include "framework/global/modularity/ioc.h"
#include "framework/global/types/retval.h"
#include "framework/interactive/iinteractive.h"
#include "framework/rcommand/icommanddispatcher.h"

#include "context/iglobalcontext.h"
#include "context/iplaybackstate.h"
#include "trackedit/iprojecthistory.h"
#include "trackedit/itrackeditinteraction.h"
#include "trackedit/iselectioncontroller.h"
#include "trackedit/internal/itracknavigationcontroller.h"
#include "audio/iaudioengine.h"
#include "audio/driver/iaudiodrivercontroller.h"
#include "au3wrap/au3types.h"
#include "playback/iplaybackconfiguration.h"

#include "../../irecord.h"
#include "../../irecordconfiguration.h"
#include "au3recordingtracks.h"

struct TransportSequences;
struct AudioIOStartTransportOptions;

namespace au::record {
class Au3Record : public IRecord, public muse::async::Asyncable, public muse::Contextable
{
    muse::GlobalInject<au::audio::IAudioEngine> audioEngine;
    muse::GlobalInject<record::IRecordConfiguration> recordConfiguration;
    muse::GlobalInject<audio::IAudioDriverController> audioDriverController;
    muse::GlobalInject<playback::IPlaybackConfiguration> playbackConfiguration;

    muse::ContextInject<au::context::IGlobalContext> globalContext{ this };
    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher{ this };
    muse::ContextInject<muse::IInteractive> interactive{ this };
    muse::ContextInject<au::trackedit::IProjectHistory> projectHistory{ this };
    muse::ContextInject<trackedit::ITrackeditInteraction> trackeditInteraction{ this };
    muse::ContextInject<au::trackedit::ISelectionController> selectionController{ this };
    muse::ContextInject<trackedit::ITrackNavigationController> trackNavigationController{ this };

    friend class Au3RecordTests;

public:
    Au3Record(const muse::modularity::ContextPtr& ctx)
        : muse::Contextable(ctx) {}

    void init();

    muse::Ret start() override;
    muse::Ret pause() override;
    muse::Ret resume() override;
    muse::Ret stop() override;
    muse::Ret leadInRecording() override;

    IAudioInputPtr audioInput() const override;

    muse::async::Channel<muse::secs_t> recordPositionChanged() const override;

    const std::vector<trackedit::ClipKey>& recordingClipKeys() const override;
    std::vector<trackedit::TrackId> recordingTrackIds() const override;

    muse::async::Notification recordingFinished() const override;

private:
    struct RecordData {
        trackedit::ClipKey clipKey;          // clip on original track (for commit). In deferred mode, set when recording starts.
        au3::Au3ClipId pendingClipId;        // clip ID on pending track (for callback lookup)
        bool linkedToPendingClip;
        bool deferredClipCreation = false;   // true for lead-in-recording: clip on pending only, not on original yet
    };

    au3::Au3Project& projectRef() const;

    bool canStopTransport() const;

    muse::Ret doRecord(au3::Au3Project& project, const TransportSequences& sequences, double t0, double t1, bool altAppearance,
                       const double audioStreamSampleRate, double leadInTime = 0.0,
                       std::vector<std::vector<float> >* crossfadeData = nullptr);
    //! The tracks to record into, or an error when the selected tracks don't share a rate
    muse::RetVal<WritableSampleTrackArray> chooseRecordingTracks(au3::Au3Project& project) const;
    muse::Ret stopTransportAndMonitoring();
    void cancelRecording();
    void commitRecording();
    bool labelDropouts();
    void showDropoutsWarning();

    void notifyAboutRecordClipsChanged();

    void rebuildRecordingClipKeys();

    //! What splitting a clip at the recording start changed, to undo it if the recording doesn't start
    struct RecordingStartSplit {
        au3::Au3WaveTrack* track = nullptr;
        //! The clip that was split
        std::shared_ptr<au3::Au3WaveClip> left;
        std::shared_ptr<au3::Au3WaveClip> right;
        double leftTrimRight = 0.0;
        double leftFadeOut = 0.0;
    };

    std::optional<RecordingStartSplit> splitClipAtRecordingStart(au3::Au3WaveTrack& track, double recordingStart);
    void undoSplitAtRecordingStart(const RecordingStartSplit& split);

    //! What a history state keeps of a track that is recorded to and was there before: the track as it is, but for
    //! what the recording did to it
    std::shared_ptr<au3::Au3Track> trackWithoutRecording(const au3::Au3Track& track) const;

    mutable muse::async::Channel<float> m_playbackVolumeChanged;

    IAudioInputPtr m_audioInput;
    std::vector<RecordData> m_recordData;
    std::vector<RecordingStartSplit> m_recordingStartSplits;
    std::vector<trackedit::ClipKey> m_recordingClipKeys;
    std::vector<trackedit::TrackId> m_recordingTrackIds;

    muse::ValCh<muse::secs_t> m_recordPosition;
    muse::async::Notification m_recordingFinished;

    context::IPlaybackStatePtr playbackState() const;
};
}
