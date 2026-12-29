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
    std::shared_ptr<IAudioDevices> devices;
};

struct AudioBackend {
    std::string id;
    //! What the user sees it as; the id if empty
    std::string title;
    std::function<AudioBackendInstance()> create;
};

class IAudioBackendRegister : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IAudioBackendRegister)

public:
    virtual ~IAudioBackendRegister() = default;

    //! Once all modules are inited, the backend chosen last is activated, or the one the AU_AUDIO_BACKEND environment
    //! variable names, which overrides the choice for this run; failing both, the last registered.
    virtual void registerBackend(const AudioBackend& backend) = 0;
};
}
