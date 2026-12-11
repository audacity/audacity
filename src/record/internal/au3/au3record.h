/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include <memory>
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
        //! The clip recorded into, in the pending copy of an existing track, or in a new track
        trackedit::ClipKey clipKey;
        //! With a lead-in time, the clip is shown and the track split only once capture starts
        bool deferredClipCreation = false;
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
    au3::Au3WaveTrack* recordedTrack(const RecordData& recordEntry) const;
    void updateRecordingClips();

    mutable muse::async::Channel<float> m_playbackVolumeChanged;

    IAudioInputPtr m_audioInput;
    std::vector<RecordData> m_recordData;
    std::vector<trackedit::ClipKey> m_recordingClipKeys;
    std::vector<trackedit::TrackId> m_recordingTrackIds;

    muse::ValCh<muse::secs_t> m_recordPosition;
    muse::async::Notification m_recordingFinished;

    context::IPlaybackStatePtr playbackState() const;
};
}
