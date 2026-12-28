/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <memory>

#include "modularity/imodulesetup.h"

namespace au::audio {
class AudioConfiguration;
class AudioEngineSwitcher;
class AudioThreadSecurer;
class ISystemAudioDevicesListener;
class AudioModule : public muse::modularity::IModuleSetup
{
public:
    AudioModule();

private:
    std::string moduleName() const override;
    void registerExports() override;
    void onInit(const muse::IApplication::RunMode& mode) override;
    void onAllInited(const muse::IApplication::RunMode& mode) override;
    void onDeinit() override;
    muse::modularity::IContextSetup* newContext(const muse::modularity::ContextPtr& ctx) const override;

    const std::shared_ptr<AudioConfiguration> m_configuration;
    const std::shared_ptr<AudioThreadSecurer> m_audioThreadSecurer;
    const std::shared_ptr<AudioEngineSwitcher> m_audioEngineSwitcher;
    const std::shared_ptr<ISystemAudioDevicesListener> m_systemAudioDevicesListener;
};

class AudioContext : public muse::modularity::IContextSetup
{
public:
    AudioContext(const muse::modularity::ContextPtr& ctx)
        : muse::modularity::IContextSetup(ctx) {}

    void registerExports() override;
};
}
