/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include <vector>

#include <QMetaObject>

#include "framework/global/async/asyncable.h"
#include "framework/global/iapplication.h"
#include "framework/global/modularity/ioc.h"
#include "framework/ui/imainwindow.h"

#include "au3wrap/au3types.h"
#include "audio/iaudiometers.h"
#include "audio/iaudioconfiguration.h"
#include "audio/driver/iaudiodrivercontroller.h"
#include "audio/iaudioengine.h"
#include "context/iglobalcontext.h"
#include "playback/iplaybackcontroller.h"
#include "record/iaudioinput.h"
#include "record/irecordconfiguration.h"
#include "record/irecordcontroller.h"
#include "record/irecordmetercontroller.h"
#include "trackedit/iselectioncontroller.h"
#include "trackedit/internal/itracknavigationcontroller.h"

namespace au::record {
class Au3AudioInput : public IAudioInput, public muse::async::Asyncable, public muse::Contextable
{
    friend class Au3AudioInputTests;

    muse::GlobalInject<record::IRecordConfiguration> configuration;
    muse::GlobalInject<au::audio::IAudioEngine> audioEngine;
    muse::GlobalInject<record::IRecordMeterController> meterController;
    muse::GlobalInject<audio::IAudioConfiguration> audioConfiguration;
    muse::GlobalInject<audio::IAudioDriverController> audioDriverController;
    muse::GlobalInject<muse::IApplication> application;

    muse::ContextInject<au::context::IGlobalContext> globalContext{ this };
    muse::ContextInject<au::audio::IAudioMeters> meters{ this };
    muse::ContextInject<playback::IPlaybackController> playbackController{ this };
    muse::ContextInject<record::IRecordController> controller{ this };
    muse::ContextInject<trackedit::ISelectionController> selectionController{ this };
    muse::ContextInject<trackedit::ITrackNavigationController> trackNavigationController{ this };
    muse::ContextInject<muse::ui::IMainWindow> mainWindow{ this };

public:
    Au3AudioInput(const muse::modularity::ContextPtr& ctx);
    ~Au3AudioInput() override;

    float recordVolume() const override;
    void setRecordVolume(float volume) override;
    muse::async::Channel<float> recordVolumeChanged() const override;

    muse::async::Channel<audio::audioch_t, audio::MeterSignal> recordSignalChanges() const override;
    muse::async::Channel<audio::audioch_t, au::audio::MeterSignal> recordTrackSignalChanges(int64_t key) const override;

private:
    au3::Au3Project* projectRef() const;

    void onFocusWindowChanged(const QWindow* window);
    bool isProjectWindow(const QWindow* window) const;

    bool isTrackMeterMonitoring() const;
    void subscribeToTrackChanges();
    void onRecordingTracksChanged();
    bool updateMonitoredTracks();

    void updateAudioEngineMonitoring() const;
    void startAudioEngineMonitoring() const;
    void stopAudioEngineMonitoring() const;
    bool isTransportActive() const;
    bool canStartAudioEngineMonitoring() const;
    bool audioEngineShouldBeMonitoring() const;

    mutable muse::async::Channel<float> m_recordVolumeChanged;
    int m_inputChannelsCount{};
    std::vector<audio::MonitoredTrack> m_monitoredTracks;
    //! The monitoring is that of the project whose window was focused last
    bool m_isActiveProject = false;
    QMetaObject::Connection m_focusWindowChangedConnection;
};
}
