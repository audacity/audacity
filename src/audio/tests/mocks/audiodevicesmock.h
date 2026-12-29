/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <gmock/gmock.h>

#include "audio/driver/iaudiodevices.h"

namespace au::audio {
class AudioDevicesMock : public IAudioDevices
{
public:
    MOCK_METHOD(std::string, settingsGroup, (), (const, override));
    MOCK_METHOD(std::vector<std::string>, apis, (), (const, override));
    MOCK_METHOD(std::string, preferredApi, (const std::vector<std::string>&), (const, override));
    MOCK_METHOD(std::vector<std::string>, outputDevices, (const std::string&), (const, override));
    MOCK_METHOD(std::vector<std::string>, inputDevices, (const std::string&), (const, override));
    MOCK_METHOD(std::string, systemDefaultOutputDevice, (const std::string&), (const, override));
    MOCK_METHOD(std::string, systemDefaultInputDevice, (const std::string&), (const, override));
    MOCK_METHOD(int, inputChannels, (const std::string&, const std::string&), (const, override));
    MOCK_METHOD(std::vector<uint64_t>, sampleRates, (), (const, override));
    MOCK_METHOD(uint64_t, optimalSampleRate, (), (const, override));
    MOCK_METHOD(void, rescan, (), (override));
    MOCK_METHOD(void, refreshInputDevice, (const std::string&, const std::string&), (override));
    MOCK_METHOD(bool, hasAsioControlPanel, (const std::string&, const std::string&, const std::string&), (const, override));
    MOCK_METHOD(void, showAsioControlPanel, (const std::string&, const std::string&, const std::string&), (override));
};
}
