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

namespace au::jucedevices {
struct JuceDevices {
    std::shared_ptr<audio::IAudioDevices> devices;
    std::shared_ptr<audio::IDeviceOpener> opener;
};

class IJuceDeviceAccess : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IJuceDeviceAccess)

public:
    virtual ~IJuceDeviceAccess() = default;

    virtual JuceDevices createDevices() const = 0;
};
}
