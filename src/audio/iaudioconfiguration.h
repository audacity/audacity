/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <cstdint>
#include <string>

#include "framework/global/async/channel.h"
#include "framework/global/modularity/imoduleinterface.h"

#include "audioconfigurationtypes.h"

namespace au::audio {
class IAudioConfiguration : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IAudioConfiguration)

public:
    virtual ~IAudioConfiguration() = default;

    virtual std::string api() const = 0;
    virtual AudioDeviceSelection outputDevice() const = 0;
    virtual AudioDeviceSelection inputDevice() const = 0;
    virtual int inputChannels() const = 0;
    virtual double bufferLength() const = 0;
    virtual double softwareBufferLength() const = 0;
    virtual bool automaticLatencyCompensation() const = 0;
    virtual double latencyCompensation() const = 0;
    virtual uint64_t defaultSampleRate() const = 0;
    virtual std::string defaultSampleFormat() const = 0;
    virtual bool asioUseDeviceSampleRate() const = 0;

    virtual muse::async::Channel<AudioConfigurationDelta> configurationChanged() const = 0;
};
}
