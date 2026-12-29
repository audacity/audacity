/*
* Audacity: A Digital Audio Editor
*/
#include "audiomodule.h"

#include "internal/audioconfiguration.h"
#include "internal/audioengineswitcher.h"
#include "internal/audiometers.h"
#include "internal/audiothreadsecurer.h"

namespace au::audio {
AudioModule::AudioModule()
    : m_configuration{std::make_shared<AudioConfiguration>()}, m_audioThreadSecurer{std::make_shared<AudioThreadSecurer>()},
    m_audioEngineSwitcher{std::make_shared<AudioEngineSwitcher>(m_configuration)}
{
}

std::string AudioModule::moduleName() const
{
    return "audio";
}

void AudioModule::registerExports()
{
    globalIoc()->registerExport<IAudioConfiguration>(moduleName(), m_configuration);
    globalIoc()->registerExport<IAudioEngine>(moduleName(), m_audioEngineSwitcher);
    globalIoc()->registerExport<IAudioDriverController>(moduleName(), m_audioEngineSwitcher);
    globalIoc()->registerExport<IAudioBackendRegister>(moduleName(), m_audioEngineSwitcher);

    // for muse
    globalIoc()->registerExport<muse::audio::IAudioThreadSecurer>(moduleName(), m_audioThreadSecurer);
}

void AudioModule::onInit(const muse::IApplication::RunMode&)
{
    m_configuration->init();

    m_audioThreadSecurer->setupMainThread();

    //! NOTE At the moment this is needed for VST plugins
    //! and everything is done in the main thread.
    m_audioThreadSecurer->setupAudioEngineThread();
}

void AudioModule::onAllInited(const muse::IApplication::RunMode&)
{
    m_audioEngineSwitcher->onAllInited();
}

muse::modularity::IContextSetup* AudioModule::newContext(const muse::modularity::ContextPtr& ctx) const
{
    return new AudioContext(ctx);
}

void AudioContext::registerExports()
{
    ioc()->registerExport<IAudioMeters>("audio", std::make_shared<AudioMeters>());
}
}
