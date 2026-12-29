/*
 * Audacity: A Digital Audio Editor
 */
#include "audioengineswitcher.h"

#include <algorithm>
#include <cstdlib>

#include "framework/global/log.h"
#include "framework/global/settings.h"

#include "audio/driver/au3audiodrivercontroller.h"

#include "audioconfiguration.h"

using namespace au::audio;

namespace {
const muse::Settings::Key BACKEND_KEY("audio", "audio/backend");

//! Every field: what a change of backend changes
AudioConfigurationDelta wholeConfiguration()
{
    return { ~fieldMask(AudioConfigurationField::None) };
}
}

AudioEngineSwitcher::AudioEngineSwitcher(std::shared_ptr<AudioConfiguration> configuration)
    : m_configuration{std::move(configuration)}
{
}

void AudioEngineSwitcher::onAllInited()
{
    IF_ASSERT_FAILED(!m_backends.empty()) {
        LOGE() << "No audio engine registered";
        return;
    }

    // The environment variable is for testing: it doesn't change the choice
    const char* const overridden = std::getenv("AU_AUDIO_BACKEND");
    const auto chosen = overridden ? std::string { overridden } : muse::settings()->value(BACKEND_KEY).toString();
    const auto backend = findBackend(chosen);
    if (activate(backend != m_backends.end() ? *backend : m_backends.back())) {
        LOGI() << "audio backend: " << m_activeId;
        return;
    }
    for (const auto& other : m_backends) {
        if (activate(other)) {
            LOGW() << "audio backend: " << m_activeId << ", the chosen one failing";
            return;
        }
    }
    LOGE() << "No audio backend could be created";
}

void AudioEngineSwitcher::registerBackend(const AudioBackend& backend)
{
    IF_ASSERT_FAILED(backend.create) {
        return;
    }

    m_backends.push_back(backend);
}

std::vector<AudioBackend>::const_iterator AudioEngineSwitcher::findBackend(const std::string& id) const
{
    return std::find_if(m_backends.begin(), m_backends.end(), [&id](const auto& backend) { return backend.id == id; });
}

std::vector<std::string> AudioEngineSwitcher::backends() const
{
    std::vector<std::string> ids;
    for (const auto& backend : m_backends) {
        ids.push_back(backend.id);
    }
    return ids;
}

std::string AudioEngineSwitcher::backendTitle(const std::string& id) const
{
    const auto it = findBackend(id);
    if (it == m_backends.end() || it->title.empty()) {
        return id;
    }
    return it->title;
}

std::string AudioEngineSwitcher::activeBackend() const
{
    return m_activeId;
}

ApplyResult AudioEngineSwitcher::setActiveBackend(const std::string& id)
{
    const auto next = findBackend(id);
    if (next == m_backends.end()) {
        return { ApplyStatus::InvalidConfiguration };
    }
    if (id == m_activeId) {
        muse::settings()->setSharedValue(BACKEND_KEY, muse::Val(id));
        return { ApplyStatus::NoChange };
    }

    // Give up the devices, as a change of audio configuration does
    AudioStreamRestorer restoreStream = [] { return true; };
    if (engine().currentStream()) {
        restoreStream = m_driver->suspendStream();
        if (!restoreStream) {
            return { ApplyStatus::OwnerUnavailable };
        }
    }

    const auto playbackVolume = engine().getPlaybackVolume();
    const auto inputVolume = engine().getInputVolume();
    const auto previous = findBackend(m_activeId);
    tearDown();
    const bool created = activate(*next);
    if (created) {
        LOGI() << "audio backend: " << id;
        muse::settings()->setSharedValue(BACKEND_KEY, muse::Val(id));
    } else {
        LOGE() << "audio backend " << id << " could not be created";
        const bool recreated = previous != m_backends.end() && activate(*previous);
        IF_ASSERT_FAILED(recreated) {
            return { ApplyStatus::InternalError, true };
        }
    }
    engine().setPlaybackVolume(playbackVolume);
    engine().setInputVolume(inputVolume);
    engine().setMonitoredTrack(m_monitoredTrack);

    // Each backend has its devices and configuration
    m_configuration->notifyChanged(wholeConfiguration());
    m_audioDeviceListChanged.notify();
    m_activeBackendChanged.notify();

    const bool restored = restoreStream();
    return { created ? ApplyStatus::Applied : ApplyStatus::InternalError, !restored };
}

muse::async::Notification AudioEngineSwitcher::activeBackendChanged() const
{
    return m_activeBackendChanged;
}

void AudioEngineSwitcher::tearDown()
{
    // Unsubscribes from the backend's notifications, before the backend goes
    m_backendSubscriptions.reset();
    m_engine.reset();
    m_driver.reset();
    m_activeId.clear();
}

bool AudioEngineSwitcher::activate(const AudioBackend& backend)
{
    auto instance = backend.create();
    if (!instance.engine || !instance.devices) {
        return false;
    }
    m_activeId = backend.id;
    m_engine = std::move(instance.engine);
    m_configuration->setSettingsGroup(instance.devices->settingsGroup());
    m_driver = std::make_shared<Au3AudioDriverController>(std::move(instance.devices), m_configuration);
    m_driver->init();
    m_engine->setMonitoredTracks(m_monitoredTracks);
    m_engine->setPlaybackSpeed(m_playbackSpeed);
    m_engine->setPlaybackPreservePitch(m_playbackPreservePitch);

    m_backendSubscriptions = std::make_unique<muse::async::Asyncable>();
    auto* const subscriptions = m_backendSubscriptions.get();

    m_engine->recordingUpdateRequested().onNotify(subscriptions, [this] { m_recordingUpdateRequested.notify(); });
    m_engine->recordingNewBlocks().onNotify(subscriptions, [this] { m_recordingNewBlocks.notify(); });
    m_engine->recordingCommitRequested().onNotify(subscriptions, [this] { m_recordingCommitRequested.notify(); });
    m_engine->recordingFinished().onNotify(subscriptions, [this] { m_recordingFinished.notify(); });
    m_engine->streamStopped().onNotify(subscriptions, [this] { m_streamStopped.notify(); });
    m_engine->deviceLatencyChanged().onNotify(subscriptions, [this] { m_deviceLatencyChanged.notify(); });
    // Its engine's device, if it opened one
    m_deviceLatencyChanged.notify();

    m_driver->audioDeviceListChanged().onNotify(subscriptions, [this] { m_audioDeviceListChanged.notify(); });
    m_driver->usedOutputDeviceChanged().onReceive(subscriptions, [this](const std::string& device) {
        m_usedOutputDeviceChanged.send(device);
    });
    m_driver->usedInputDeviceChanged().onReceive(subscriptions, [this](const std::string& device) {
        m_usedInputDeviceChanged.send(device);
    });
    return true;
}

IAudioEngine& AudioEngineSwitcher::engine() const
{
    assert(m_engine && "no audio backend registered");
    return *m_engine;
}

IAudioDriverController& AudioEngineSwitcher::driver() const
{
    assert(m_driver && "no audio backend registered");
    return *m_driver;
}

// IAudioEngine

bool AudioEngineSwitcher::isBusy() const
{
    return engine().isBusy();
}

bool AudioEngineSwitcher::isCapturing() const
{
    return engine().isCapturing();
}

bool AudioEngineSwitcher::isMonitoring() const
{
    return engine().isMonitoring();
}

std::optional<AudioStreamDescriptor> AudioEngineSwitcher::currentStream() const
{
    return engine().currentStream();
}

bool AudioEngineSwitcher::isStreamActive(AudacityProject& project) const
{
    return engine().isStreamActive(project);
}

double AudioEngineSwitcher::transportTime() const
{
    return engine().transportTime();
}

int AudioEngineSwitcher::startTransport(const TransportSequences& sequences, double startTime, double endTime, double mixerEndTime,
                                        AudacityProject& project, const StartTransportOptions& options)
{
    return engine().startTransport(sequences, startTime, endTime, mixerEndTime, project, options);
}

void AudioEngineSwitcher::stopTransport()
{
    engine().stopTransport();
}

void AudioEngineSwitcher::pauseTransport(bool pause)
{
    engine().pauseTransport(pause);
}

std::shared_ptr<RealtimeEffectState> AudioEngineSwitcher::addRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                                                 const std::string& effectId)
{
    return engine().addRealtimeEffectState(project, group, effectId);
}

void AudioEngineSwitcher::removeRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                    const std::shared_ptr<RealtimeEffectState>& state)
{
    engine().removeRealtimeEffectState(project, group, state);
}

std::shared_ptr<RealtimeEffectState> AudioEngineSwitcher::replaceRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                                                     size_t effectListIndex,
                                                                                     const std::string& newEffectId)
{
    return engine().replaceRealtimeEffectState(project, group, effectListIndex, newEffectId);
}

void AudioEngineSwitcher::startMonitoring(AudacityProject& project, const IAudioMeterPtr& captureMeter)
{
    engine().startMonitoring(project, captureMeter);
}

void AudioEngineSwitcher::stopMonitoring()
{
    engine().stopMonitoring();
}

void AudioEngineSwitcher::setMonitoredTrack(std::optional<int64_t> track)
{
    m_monitoredTrack = track;
    engine().setMonitoredTrack(track);
}

void AudioEngineSwitcher::setMonitoredTracks(const std::vector<MonitoredTrack>& tracks)
{
    m_monitoredTracks = tracks;
    engine().setMonitoredTracks(tracks);
}

void AudioEngineSwitcher::setInputVolume(float newInputVolume)
{
    engine().setInputVolume(newInputVolume);
}

float AudioEngineSwitcher::getInputVolume() const
{
    return engine().getInputVolume();
}

void AudioEngineSwitcher::setPlaybackVolume(float newPlaybackVolume)
{
    engine().setPlaybackVolume(newPlaybackVolume);
}

float AudioEngineSwitcher::getPlaybackVolume() const
{
    return engine().getPlaybackVolume();
}

void AudioEngineSwitcher::setPlaybackSpeed(double speed)
{
    m_playbackSpeed = speed;
    engine().setPlaybackSpeed(speed);
}

void AudioEngineSwitcher::setPlaybackPreservePitch(bool preserve)
{
    m_playbackPreservePitch = preserve;
    engine().setPlaybackPreservePitch(preserve);
}

bool AudioEngineSwitcher::canStopTransport(AudacityProject& project) const
{
    return engine().canStopTransport(project);
}

void AudioEngineSwitcher::handleDeviceChange()
{
    engine().handleDeviceChange();
}

muse::String AudioEngineSwitcher::lastErrorString() const
{
    return engine().lastErrorString();
}

std::vector<std::pair<double, double> > AudioEngineSwitcher::lostCaptureIntervals() const
{
    return engine().lostCaptureIntervals();
}

double AudioEngineSwitcher::getPlaybackSampleRate() const
{
    return engine().getPlaybackSampleRate();
}

void AudioEngineSwitcher::updateTimePosition(unsigned long newlyConsumedSamples)
{
    engine().updateTimePosition(newlyConsumedSamples);
}

std::optional<AudioCallbackInfo> AudioEngineSwitcher::consumeNextCallbackInfo()
{
    return engine().consumeNextCallbackInfo();
}

muse::async::Notification AudioEngineSwitcher::recordingUpdateRequested() const
{
    return m_recordingUpdateRequested;
}

muse::async::Notification AudioEngineSwitcher::recordingNewBlocks() const
{
    return m_recordingNewBlocks;
}

muse::async::Notification AudioEngineSwitcher::recordingCommitRequested() const
{
    return m_recordingCommitRequested;
}

muse::async::Notification AudioEngineSwitcher::recordingFinished() const
{
    return m_recordingFinished;
}

muse::async::Notification AudioEngineSwitcher::streamStopped() const
{
    return m_streamStopped;
}

std::optional<DeviceLatency> AudioEngineSwitcher::deviceLatency() const
{
    return engine().deviceLatency();
}

muse::async::Notification AudioEngineSwitcher::deviceLatencyChanged() const
{
    return m_deviceLatencyChanged;
}

// IAudioDriverController

std::vector<std::string> AudioEngineSwitcher::apis() const
{
    return driver().apis();
}

std::vector<std::string> AudioEngineSwitcher::outputDevices() const
{
    return driver().outputDevices();
}

std::vector<std::string> AudioEngineSwitcher::outputDevices(const std::string& api) const
{
    return driver().outputDevices(api);
}

std::string AudioEngineSwitcher::systemDefaultOutputDevice(const std::string& api) const
{
    return driver().systemDefaultOutputDevice(api);
}

std::vector<std::string> AudioEngineSwitcher::inputDevices() const
{
    return driver().inputDevices();
}

std::vector<std::string> AudioEngineSwitcher::inputDevices(const std::string& api) const
{
    return driver().inputDevices(api);
}

std::string AudioEngineSwitcher::systemDefaultInputDevice(const std::string& api) const
{
    return driver().systemDefaultInputDevice(api);
}

int AudioEngineSwitcher::inputChannelsAvailable() const
{
    return driver().inputChannelsAvailable();
}

int AudioEngineSwitcher::inputChannelsAvailable(const std::string& api, const AudioDeviceSelection& inputDevice) const
{
    return driver().inputChannelsAvailable(api, inputDevice);
}

std::vector<uint64_t> AudioEngineSwitcher::sampleRates() const
{
    return driver().sampleRates();
}

std::vector<std::string> AudioEngineSwitcher::sampleFormats() const
{
    return driver().sampleFormats();
}

ApplyResult AudioEngineSwitcher::apply(const muse::modularity::ContextPtr& requester, const AudioConfigurationChange& change)
{
    return driver().apply(requester, change);
}

ApplyResult AudioEngineSwitcher::rescan()
{
    return driver().rescan();
}

ApplyResult AudioEngineSwitcher::reload(const muse::modularity::ContextPtr& requester)
{
    return driver().reload(requester);
}

ApplyResult AudioEngineSwitcher::openAsioDriverSettings(const AudioRoutingChange& routing)
{
    return driver().openAsioDriverSettings(routing);
}

muse::async::Notification AudioEngineSwitcher::audioDeviceListChanged() const
{
    return m_audioDeviceListChanged;
}

muse::async::Channel<std::string> AudioEngineSwitcher::usedOutputDeviceChanged() const
{
    return m_usedOutputDeviceChanged;
}

muse::async::Channel<std::string> AudioEngineSwitcher::usedInputDeviceChanged() const
{
    return m_usedInputDeviceChanged;
}
