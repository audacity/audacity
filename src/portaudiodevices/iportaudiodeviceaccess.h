/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <memory>

#include "framework/global/modularity/imoduleinterface.h"

namespace au::audio {
class IAudioDevices;
class IDeviceOpener;
}

namespace au::portaudiodevices {
class IPortAudioDeviceAccess : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IPortAudioDeviceAccess)

public:
    virtual ~IPortAudioDeviceAccess() = default;

    virtual std::unique_ptr<audio::IAudioDevices> createDevices() const = 0;
    virtual std::shared_ptr<audio::IDeviceOpener> createDeviceOpener() const = 0;
};
}
