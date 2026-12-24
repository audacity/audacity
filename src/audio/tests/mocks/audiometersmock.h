/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <gmock/gmock.h>

#include "audio/iaudiometers.h"

namespace au::audio {
class AudioMetersMock : public IAudioMeters
{
public:
    MOCK_METHOD(IAudioMeterPtr, playbackMeter, (), (const, override));
    MOCK_METHOD(IAudioMeterPtr, captureMeter, (), (const, override));
};
}
