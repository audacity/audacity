/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <functional>
#include <memory>
#include <string>

#include "framework/global/modularity/imoduleinterface.h"

#include "driver/iaudiodevices.h"
#include "iaudioengine.h"

namespace au::audio {
struct AudioBackendInstance {
    std::shared_ptr<IAudioEngine> engine;
    std::unique_ptr<IAudioDevices> devices;
};

struct AudioBackend {
    std::string id;
    std::function<AudioBackendInstance()> create;
};

class IAudioBackendRegister : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IAudioBackendRegister)

public:
    virtual ~IAudioBackendRegister() = default;

    //! Once all modules are inited, the backend the AU_AUDIO_BACKEND environment variable names is activated, or else
    //! the last registered.
    virtual void registerBackend(const AudioBackend& backend) = 0;
};
}
