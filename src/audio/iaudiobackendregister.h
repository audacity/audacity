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
struct AudioBackendInstance {
    std::shared_ptr<IAudioEngine> engine;
    std::shared_ptr<IAudioDriverController> driverController;
};

struct AudioBackend {
    std::string id;
    //! Without an engine if it fails
    std::function<AudioBackendInstance()> create;
};

class IAudioBackendRegister : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IAudioBackendRegister)

public:
    virtual ~IAudioBackendRegister() = default;

    virtual void registerBackend(const AudioBackend& backend) = 0;
};
}
