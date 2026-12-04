/*
* Audacity: A Digital Audio Editor
*/

#include <QQmlEngine>
#include <QtQml>

#include "framework/interactive/iinteractiveuriregister.h"
#include "framework/rcommand/icommandsregister.h"
#include "framework/rcommand/icommandsstate.h"

#include "macromanager/imacroarguiregister.h"

#include "playbackcommands.h"

#include "internal/playbackcommandsregister.h"
#include "internal/playbackcommandsstate.h"
#include "internal/playbackconfiguration.h"
#include "internal/playbackcontroller.h"
#include "internal/playbackmetercontroller.h"
#include "internal/playbackuistate.h"
#include "internal/au3/au3playback.h"
#include "internal/au3/au3trackplaybackcontrol.h"

#include "view/common/playbackstatemodel.h"
#include "view/common/playbackstatusmodel.h"
#include "view/common/playbackmetermodel.h"
#include "view/common/metermodel.h"
#include "view/common/horizontalvolumepressuremeteritem.h"
#include "view/panels/playbackmeterpanelmodel.h"

#include "playbackmodule.h"

using namespace au::playback;
using namespace muse;
using namespace muse::modularity;

static const std::string mname("playback");

static void playback_init_qrc()
{
    Q_INIT_RESOURCE(playback);
}

std::string PlaybackModule::moduleName() const
{
    return mname;
}

void PlaybackModule::registerExports()
{
    m_configuration = std::make_shared<PlaybackConfiguration>();
    m_playbackMeterController = std::make_shared<PlaybackMeterController>();

    globalIoc()->registerExport<PlaybackConfiguration>(mname, m_configuration);
    globalIoc()->registerExport<IPlaybackMeterController>(mname, m_playbackMeterController);
}

void PlaybackModule::registerResources()
{
    playback_init_qrc();
}

void PlaybackModule::registerUiTypes()
{
    qmlRegisterType<PlaybackStateModel>("Audacity.Playback", 1, 0, "PlaybackStateModel");
    qmlRegisterType<PlaybackStatusModel>("Audacity.Playback", 1, 0, "PlaybackStatusModel");
    qmlRegisterType<PlaybackMeterPanelModel>("Audacity.Playback", 1, 0, "PlaybackMeterPanelModel");
    qmlRegisterType<PlaybackMeterModel>("Audacity.Playback", 1, 0, "PlaybackMeterModel");
    qmlRegisterType<MeterModel>("Audacity.Playback", 1, 0, "MeterModel");
    qmlRegisterType<HorizontalVolumePressureMeterItem>("Audacity.Playback", 1, 0, "HorizontalVolumePressureMeterItem");
    qmlRegisterUncreatableType<PlaybackQualityPrefs>("Audacity.Playback", 1, 0, "PlaybackQuality", "Not creatable from QML");
    qmlRegisterUncreatableType<DitherTypePrefs>("Audacity.Playback", 1, 0, "DitherType", "Not creatable from QML");
    qmlRegisterUncreatableType<PlaybackMeterType>("Audacity.Playback", 1, 0, "PlaybackMeterType", "Not creatable from QML");
    qmlRegisterUncreatableType<PlaybackMeterStyle>("Audacity.Playback", 1, 0, "PlaybackMeterStyle", "Not creatable from QML");
    qmlRegisterUncreatableType<PlaybackMeterPosition>("Audacity.Playback", 1, 0, "PlaybackMeterPosition", "Not creatable from QML");
    qmlRegisterUncreatableType<PlaybackMeterDbRange>("Audacity.Playback", 1, 0, "PlaybackMeterDbRange", "Not creatable from QML");
}

void PlaybackModule::resolveImports()
{
    auto ir = globalIoc()->resolve<muse::interactive::IInteractiveUriRegister>(mname);
    if (ir) {
        ir->registerQmlUri(muse::Uri("audacity://playback/loop_region_in_out"), "Audacity/Playback/dialogs/LoopRegionInOut.qml");
    }

    auto cr = globalIoc()->resolve<muse::rcommand::ICommandsRegister>(mname);
    if (cr) {
        cr->reg(std::make_shared<PlaybackCommandsRegister>());
    }
}

void PlaybackModule::onInit(const IApplication::RunMode& mode)
{
    if (mode == IApplication::RunMode::AudioPluginRegistration) {
        return;
    }

    if (mode != IApplication::RunMode::GuiApp) {
        return;
    }

    m_configuration->init();
    m_playbackMeterController->init();
}

IContextSetup* PlaybackModule::newContext(const muse::modularity::ContextPtr& ctx) const
{
    return new PlaybackContext(ctx);
}

// =====================================================
// PlaybackContext
// =====================================================

void PlaybackContext::registerExports()
{
    m_controller = std::make_shared<PlaybackController>(iocContext());
    m_playback = std::make_shared<Au3Playback>(iocContext());
    m_uiState = std::make_shared<PlaybackUiState>(iocContext());

    ioc()->registerExport<IPlaybackController>(mname, m_controller);
    ioc()->registerExport<audio::IAudioStreamSuspender>(mname, m_controller);
    ioc()->registerExport<IPlaybackUiState>(mname, m_uiState);
    ioc()->registerExport<playback::IPlayback>(mname, m_playback);
    ioc()->registerExport<ITrackPlaybackControl>(mname, std::make_shared<Au3TrackPlaybackControl>(iocContext()));
}

void PlaybackContext::resolveImports()
{
    auto cs = ioc()->resolve<muse::rcommand::ICommandsState>(mname);
    if (cs) {
        cs->reg(std::make_shared<PlaybackCommandsState>(iocContext()));
    }

    auto ar = ioc()->resolve<macromanager::IMacroArgUiRegister>(mname);
    if (ar) {
        ar->reg(PLAYBACK_SEEK_COMMAND, macromanager::CommandUi {
            .args = {
                { PLAYBACK_SEEK_TIME_PARAM, { .widget = macromanager::TimeWidget {} } },
            }
        });
    }
}

void PlaybackContext::onInit(const IApplication::RunMode& mode)
{
    if (mode == IApplication::RunMode::AudioPluginRegistration) {
        return;
    }

    if (mode != IApplication::RunMode::GuiApp) {
        return;
    }

    m_controller->init();
    m_uiState->init();
}

void PlaybackContext::onDeinit()
{
    m_controller->deinit();
}
