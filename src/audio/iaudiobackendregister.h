/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <functional>
#include <memory>
#include <string>

#include "framework/global/modularity/imoduleinterface.h"

#include "driver/iaudiodrivercontroller.h"
#include "iaudioengine.h"

namespace au::audio {
class AudioConfiguration;

struct AudioBackendInstance {
    std::shared_ptr<IAudioEngine> engine;
    std::shared_ptr<IAudioDriverController> driverController;
};

struct AudioBackend {
    std::string id;
    //! Without an engine if it fails. The driver controller is the one to change `configuration`.
    std::function<AudioBackendInstance(const std::shared_ptr<AudioConfiguration>& configuration)> create;
};

class IAudioBackendRegister : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IAudioBackendRegister)

public:
    virtual ~IAudioBackendRegister() = default;

    virtual void registerBackend(const AudioBackend& backend) = 0;
};
}
