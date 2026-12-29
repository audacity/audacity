/*
 * Audacity: A Digital Audio Editor
 */
#include "au4audiomodule.h"

#include "framework/global/log.h"
#include "framework/global/modularity/ioc.h"

#include "audio/iaudiobackendregister.h"
#include "portaudiodevices/iportaudiodeviceaccess.h"
#ifdef AU_USE_JUCE
#include "jucedevices/ijucedeviceaccess.h"
#endif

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

#ifdef AU_USE_JUCE
    backendRegister->registerBackend({ "new-juce", "New audio engine (JUCE)", [this] () -> audio::AudioBackendInstance {
            const auto juce = globalIoc()->resolve<jucedevices::IJuceDeviceAccess>(mname);
            IF_ASSERT_FAILED(juce) return {};
            const auto juceDevices = juce->createDevices();
            return { std::make_shared<Au4AudioEngine>(juceDevices.opener), juceDevices.devices };
        } });
#endif
}
