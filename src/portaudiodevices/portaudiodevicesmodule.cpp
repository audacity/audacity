/*
 * Audacity: A Digital Audio Editor
 */
#include "portaudiodevicesmodule.h"
#include "iportaudiodeviceaccess.h"
#include "internal/portaudiodevice.h"
#include "internal/portaudiodevices.h"
#include "framework/global/modularity/ioc.h"

namespace au::portaudiodevices {
namespace {
const std::string mname("portaudiodevices");

class PortAudioDriver final : public IPortAudioDeviceAccess
{
public:
    std::unique_ptr<au::audio::IAudioDevices> createDevices() const override
    {
        return std::make_unique<PortAudioDevices>();
    }

    std::shared_ptr<au::audio::IDeviceOpener> createDeviceOpener() const override
    {
        return std::make_shared<PortAudioDeviceOpener>();
    }
};
}

std::string PortAudioDevicesModule::moduleName() const
{
    return mname;
}

void PortAudioDevicesModule::registerExports()
{
    globalIoc()->registerExport<IPortAudioDeviceAccess>(mname, std::make_shared<PortAudioDriver>());
}
}
