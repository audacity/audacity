/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <memory>
#include <optional>

#include "framework/global/async/asyncable.h"
#include "framework/global/iapplication.h"
#include "framework/global/modularity/ioc.h"

#include "audio/driver/iaudiodrivercontroller.h"
#include "audio/iaudioengine.h"
#include "audio/iaudiostreamsuspender.h"
#include "audio/internal/audioconfiguration.h"
#include "audio/isystemaudiodeviceslistener.h"

#include "iaudiodevices.h"

namespace au::audio {
class Au3AudioDriverController final : public IAudioDriverController, public muse::async::Asyncable
{
    muse::GlobalInject<IAudioEngine> audioEngine;
    muse::GlobalInject<muse::IApplication> application;
    muse::GlobalInject<ISystemAudioDevicesListener> systemAudioDevicesListener;

public:
    Au3AudioDriverController(std::unique_ptr<IAudioDevices> devices, std::shared_ptr<AudioConfiguration> configuration);

    AudioStreamRestorer suspendStream() const;

    void init();

    std::vector<std::string> apis() const override;
    std::vector<std::string> outputDevices() const override;
    std::vector<std::string> outputDevices(const std::string& api) const override;
    std::string systemDefaultOutputDevice(const std::string& api) const override;
    std::vector<std::string> inputDevices() const override;
    std::vector<std::string> inputDevices(const std::string& api) const override;
    std::string systemDefaultInputDevice(const std::string& api) const override;
    int inputChannelsAvailable() const override;
    int inputChannelsAvailable(const std::string& api, const AudioDeviceSelection& inputDevice) const override;
    std::vector<uint64_t> sampleRates() const override;
    std::vector<std::string> sampleFormats() const override;

    ApplyResult apply(const muse::modularity::ContextPtr& requester, const AudioConfigurationChange& change) override;
    ApplyResult rescan() override;
    ApplyResult reload(const muse::modularity::ContextPtr& requester) override;
    ApplyResult openAsioDriverSettings(const AudioRoutingChange& routing) override;

    muse::async::Notification audioDeviceListChanged() const override;
    muse::async::Channel<std::string> usedOutputDeviceChanged() const override;
    muse::async::Channel<std::string> usedInputDeviceChanged() const override;

private:
    friend class Au3AudioDriverControllerTests;

    std::string effectiveOutputDevice(const std::string& api, const AudioDeviceSelection& selection) const;
    std::string effectiveInputDevice(const std::string& api, const AudioDeviceSelection& selection) const;

    void onSystemDevicesChanged();
    void refreshInputDeviceSettings(const std::string& api, const AudioDeviceSelection& inputDevice);

    std::optional<AudioConfigurationSnapshot> normalizedConfiguration(
        const AudioConfigurationSnapshot& current, const AudioConfigurationChange& change) const;
    AudioConfigurationDelta makeDelta(const AudioConfigurationSnapshot& before, const AudioConfigurationSnapshot& after) const;
    bool streamNeedsSuspension(const AudioConfigurationDelta& delta, uint64_t defaultSampleRate,
                               const muse::modularity::ContextPtr& requester, const std::optional<AudioStreamDescriptor>& stream) const;
    AudacityProject* projectForContext(const muse::modularity::ContextPtr& context) const;
    muse::modularity::ContextPtr contextForProject(const AudacityProject* project) const;
    AudioStreamRestorer suspend(const AudioStreamDescriptor& stream) const;
    AudioStreamRestorer suspendOrForceStop(const AudioStreamDescriptor& stream) const;
    void writeConfiguration(const AudioConfigurationSnapshot& value, const AudioConfigurationDelta& delta,
                            const muse::modularity::ContextPtr& requester);
    bool rollbackAndRestore(const AudioConfigurationSnapshot& before, const AudioConfigurationSnapshot& attempted,
                            const muse::modularity::ContextPtr& requester, std::optional<double> requesterProjectRate,
                            bool refreshDeviceState, bool writeStarted, const AudioStreamRestorer& restoreStream) noexcept;
    void publish(const AudioConfigurationDelta& delta, bool deviceListChanged = false) noexcept;
    const std::unique_ptr<IAudioDevices> m_devices;
    const std::shared_ptr<AudioConfiguration> m_configuration;

    bool m_applying = false;
    bool m_pendingSystemDevicesChange = false;

    muse::async::Notification m_audioDeviceListChanged;
    muse::async::Channel<std::string> m_usedOutputDeviceChanged;
    muse::async::Channel<std::string> m_usedInputDeviceChanged;
};
}
