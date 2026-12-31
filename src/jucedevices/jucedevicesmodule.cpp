/*
 * Audacity: A Digital Audio Editor
 */
#include "jucedevicesmodule.h"

#include "framework/global/modularity/ioc.h"

#include "ijucedeviceaccess.h"

#include "internal/juceaudiodevices.h"
#include "internal/jucedevice.h"

using namespace au::jucedevices;

namespace {
const std::string mname("jucedevices");

class JuceDriver final : public IJuceDeviceAccess
{
public:
    JuceDevices createDevices() const override
    {
        const auto devices = std::make_shared<JuceAudioDevices>();
        return { devices, std::make_shared<JuceDeviceOpener>(devices) };
    }
};
}

std::string JuceDevicesModule::moduleName() const
{
    return mname;
}

void JuceDevicesModule::registerExports()
{
    globalIoc()->registerExport<IJuceDeviceAccess>(mname, std::make_shared<JuceDriver>());
}
