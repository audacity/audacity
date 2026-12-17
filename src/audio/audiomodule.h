/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <memory>

#include "modularity/imodulesetup.h"

namespace au::audio {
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

    const std::shared_ptr<AudioThreadSecurer> m_audioThreadSecurer;
    const std::shared_ptr<AudioEngineSwitcher> m_audioEngineSwitcher;
    const std::shared_ptr<ISystemAudioDevicesListener> m_systemAudioDevicesListener;
};
}
