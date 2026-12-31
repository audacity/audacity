/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "audio/iaudioconfiguration.h"

namespace au::audio {
class AudioConfiguration final : public IAudioConfiguration
{
public:
    void init();
    void setSettingsGroup(const std::string& group);
    void setDeviceDefaults(const std::string& api, uint64_t optimalSampleRate);

    AudioConfigurationSnapshot snapshot() const;
    AudioConfigurationSnapshot fromSettings() const;
    double defaultBufferLength() const;
    double defaultSoftwareBufferLength() const;

    void write(const AudioConfigurationSnapshot& value, const AudioConfigurationDelta& delta);
    void notifyChanged(const AudioConfigurationDelta& delta);

    std::string api() const override;
    AudioDeviceSelection outputDevice() const override;
    AudioDeviceSelection inputDevice() const override;
    int inputChannels() const override;
    double bufferLength() const override;
    double softwareBufferLength() const override;
    bool automaticLatencyCompensation() const override;
    double latencyCompensation() const override;
    uint64_t defaultSampleRate() const override;
    std::string defaultSampleFormat() const override;
    bool asioUseDeviceSampleRate() const override;

    muse::async::Channel<AudioConfigurationDelta> configurationChanged() const override;

private:
    std::string m_settingsGroup;
    AudioConfigurationSnapshot m_values;
    uint64_t m_optimalSampleRate = 0;
    muse::async::Channel<AudioConfigurationDelta> m_configurationChanged;
};
}
