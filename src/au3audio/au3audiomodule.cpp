/*
* Audacity: A Digital Audio Editor
*/
#include "au3audiomodule.h"

#include "framework/global/log.h"
#include "framework/global/modularity/ioc.h"

#include "audio/iaudiobackendregister.h"

#include "portaudiodevices/iportaudiodeviceaccess.h"

#include "internal/au3audioengine.h"

using namespace au::au3audio;
using namespace muse::modularity;

static const std::string mname("au3audio");

std::string Au3AudioModule::moduleName() const
{
    return mname;
}

void Au3AudioModule::resolveImports()
{
    const auto backendRegister = globalIoc()->resolve<audio::IAudioBackendRegister>(mname);
    IF_ASSERT_FAILED(backendRegister) {
        return;
    }
    backendRegister->registerBackend({ "portaudio", "PortAudio (AudioIO)", [this] () -> audio::AudioBackendInstance {
            const auto portAudio = globalIoc()->resolve<portaudiodevices::IPortAudioDeviceAccess>(mname);
            IF_ASSERT_FAILED(portAudio) return {};
            return { std::make_shared<Au3AudioEngine>(), portAudio->createDevices() };
        } });
}

void Au3AudioModule::onInit(const muse::IApplication::RunMode&)
{
    Au3AudioEngine::initAudioIO();
}

void Au3AudioModule::onDeinit()
{
    Au3AudioEngine::deinitAudioIO();
}
