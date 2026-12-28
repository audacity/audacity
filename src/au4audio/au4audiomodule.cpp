/*
 * Audacity: A Digital Audio Editor
 */
#include "au4audiomodule.h"

#include "framework/global/log.h"
#include "framework/global/modularity/ioc.h"

#include "audio/iaudiobackendregister.h"
#include "portaudiodevices/iportaudiodeviceaccess.h"

#include "internal/au4audioengine.h"

using namespace au::au4audio;
using namespace muse::modularity;

static const std::string mname("au4audio");

std::string Au4AudioModule::moduleName() const
{
    return mname;
}

void Au4AudioModule::resolveImports()
{
    const auto backendRegister = globalIoc()->resolve<audio::IAudioBackendRegister>(mname);
    IF_ASSERT_FAILED(backendRegister) {
        return;
    }
    backendRegister->registerBackend({ "new-portaudio", "New audio engine (PortAudio)", [this] () -> audio::AudioBackendInstance {
            const auto portAudio = globalIoc()->resolve<portaudiodevices::IPortAudioDeviceAccess>(mname);
            IF_ASSERT_FAILED(portAudio) return {};
            return { std::make_shared<Au4AudioEngine>(portAudio->createDeviceOpener()), portAudio->createDevices() };
        } });
}
