/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <gmock/gmock.h>

#include "audio/iaudiobackendselector.h"

namespace au::audio {
class AudioBackendSelectorMock : public IAudioBackendSelector
{
public:
    MOCK_METHOD(std::vector<std::string>, backends, (), (const, override));
    MOCK_METHOD(std::string, activeBackend, (), (const, override));
    MOCK_METHOD(std::string, backendTitle, (const std::string&), (const, override));
    MOCK_METHOD(ApplyResult, setActiveBackend, (const std::string&), (override));
    MOCK_METHOD(muse::async::Notification, activeBackendChanged, (), (const, override));
};
}
