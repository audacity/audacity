/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <gmock/gmock.h>

#include "audio/iaudioconfiguration.h"

namespace au::audio {
class AudioConfigurationMock : public IAudioConfiguration
{
public:
    MOCK_METHOD(std::string, api, (), (const, override));
    MOCK_METHOD(AudioDeviceSelection, outputDevice, (), (const, override));
    MOCK_METHOD(AudioDeviceSelection, inputDevice, (), (const, override));
    MOCK_METHOD(int, inputChannels, (), (const, override));
    MOCK_METHOD(double, bufferLength, (), (const, override));
    MOCK_METHOD(double, softwareBufferLength, (), (const, override));
    MOCK_METHOD(bool, automaticLatencyCompensation, (), (const, override));
    MOCK_METHOD(double, latencyCompensation, (), (const, override));
    MOCK_METHOD(uint64_t, defaultSampleRate, (), (const, override));
    MOCK_METHOD(std::string, defaultSampleFormat, (), (const, override));
    MOCK_METHOD(bool, asioUseDeviceSampleRate, (), (const, override));

    MOCK_METHOD(muse::async::Channel<AudioConfigurationDelta>, configurationChanged, (), (const, override));

    //! The getters return the fields of `values`, as they are at the time of the call
    void returnFieldsOf(const AudioConfigurationSnapshot& values)
    {
        using ::testing::Invoke;
        ON_CALL(*this, api()).WillByDefault(Invoke([&values] { return values.api; }));
        ON_CALL(*this, outputDevice()).WillByDefault(Invoke([&values] { return values.outputDevice; }));
        ON_CALL(*this, inputDevice()).WillByDefault(Invoke([&values] { return values.inputDevice; }));
        ON_CALL(*this, inputChannels()).WillByDefault(Invoke([&values] { return values.inputChannels; }));
        ON_CALL(*this, bufferLength()).WillByDefault(Invoke([&values] { return values.bufferLength; }));
        ON_CALL(*this, softwareBufferLength()).WillByDefault(Invoke([&values] { return values.softwareBufferLength; }));
        ON_CALL(*this, automaticLatencyCompensation()).WillByDefault(Invoke([&values] { return values.automaticLatencyCompensation; }));
        ON_CALL(*this, latencyCompensation()).WillByDefault(Invoke([&values] { return values.latencyCompensation; }));
        ON_CALL(*this, defaultSampleRate()).WillByDefault(Invoke([&values] { return values.defaultSampleRate; }));
        ON_CALL(*this, defaultSampleFormat()).WillByDefault(Invoke([&values] { return values.defaultSampleFormat; }));
        ON_CALL(*this, asioUseDeviceSampleRate()).WillByDefault(Invoke([&values] { return values.asioUseDeviceSampleRate; }));
    }
};
}
