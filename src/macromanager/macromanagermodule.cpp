/*
* Audacity: A Digital Audio Editor
*/
#include "macromanagermodule.h"

#include <algorithm>
#include <iterator>
#include <vector>

#include "framework/global/modularity/ioc.h"
#include "framework/interactive/iinteractiveuriregister.h"
#include "framework/rcommand/icommandsregister.h"
#include "framework/rcommand/icommandsstate.h"

#include "playback/playbackcommands.h"
#include "project/projectcommands.h"
#include "projectscene/iprojectsceneconfiguration.h"
#include "trackedit/dom/track.h"
#include "trackedit/trackeditcommands.h"

#include "internal/macroarguiregister.h"
#include "internal/macrorunner.h"
#include "internal/macroscommandscontroller.h"
#include "internal/macroscommandsregister.h"
#include "internal/macroscommandsstate.h"
#include "internal/macrostephandlersregister.h"
#include "internal/macrosrepository.h"
#include "internal/runonfilesrequests.h"
#include "internal/runonfilesstarter.h"

using namespace au::macromanager;
using namespace muse;
using namespace muse::modularity;

static const std::string mname("macromanager");

std::string MacroManagerModule::moduleName() const
{
    return mname;
}

void MacroManagerModule::registerExports()
{
    m_repository = std::make_shared<MacrosRepository>();
    m_runOnFilesRequests = std::make_shared<RunOnFilesRequests>();

    globalIoc()->registerExport<IMacrosRepository>(mname, m_repository);
    globalIoc()->registerExport<IRunOnFilesRequests>(mname, m_runOnFilesRequests);
}

void MacroManagerModule::resolveImports()
{
    auto ir = globalIoc()->resolve<muse::interactive::IInteractiveUriRegister>(mname);
    if (ir) {
        ir->registerQmlUri(muse::Uri("audacity://macromanager/macroname"), "Audacity.MacroManager", "MacroNameDialog");
        ir->registerQmlUri(muse::Uri("audacity://macromanager/editmacro"), "Audacity.MacroManager", "EditMacroDialog");
        ir->registerQmlUri(muse::Uri("audacity://macromanager/commandparams"), "Audacity.MacroManager", "CommandParamsDialog");
        ir->registerQmlUri(muse::Uri("audacity://macromanager/runonfiles"), "Audacity.MacroManager", "RunOnFilesDialog");
    }

    m_commandsRegister = std::make_shared<MacrosCommandsRegister>();
    auto cr = globalIoc()->resolve<muse::rcommand::ICommandsRegister>(mname);
    if (cr) {
        cr->reg(m_commandsRegister);
    }
}

void MacroManagerModule::onInit(const IApplication::RunMode& mode)
{
    if (mode == IApplication::RunMode::AudioPluginRegistration) {
        return;
    }

    m_repository->init();
    m_commandsRegister->init();
}

IContextSetup* MacroManagerModule::newContext(const ContextPtr& ctx) const
{
    return new MacroManagerContext(ctx);
}

void MacroManagerContext::registerExports()
{
    m_runner = std::make_shared<MacroRunner>(iocContext());
    m_stepHandlersRegister = std::make_shared<MacroStepHandlersRegister>();
    m_argUiRegister = std::make_shared<MacroArgUiRegister>();

    ioc()->registerExport<IMacroRunner>(mname, m_runner);
    ioc()->registerExport<IMacroStepHandlersRegister>(mname, m_stepHandlersRegister);
    ioc()->registerExport<IMacroArgUiRegister>(mname, m_argUiRegister);
}

void MacroManagerContext::resolveImports()
{
    auto cs = ioc()->resolve<muse::rcommand::ICommandsState>(mname);
    if (cs) {
        cs->reg(std::make_shared<MacrosCommandsState>(iocContext()));
    }

    const ArgUi halfTime { .widget = TimeWidget {}, .width = ArgWidth::Half };
    const ArgUi sampleAccurateOffset { .decimals = 6 };

    std::vector<Choice> formats;
    std::ranges::transform(trackedit::availableTrackFormats(), std::back_inserter(formats), [](const trackedit::TrackFormatInfo& info) {
        return Choice { .value = Val(static_cast<int>(info.format)), .label = info.description };
    });

    const std::vector<projectscene::ClipColorInfo>& colorInfos
        = globalIoc()->resolve<projectscene::IProjectSceneConfiguration>(mname)->clipColorInfos();

    std::vector<Choice> colors;
    std::ranges::transform(colorInfos, std::back_inserter(colors), [](const projectscene::ClipColorInfo& info) {
        return Choice { .value = Val(info.index), .label = info.title };
    });
    const ArgUi color { .widget = ChoiceWidget { .choices = colors } };

    m_argUiRegister->reg(project::OpenFileCommand::id, CommandUi {
        .args = {
            { project::PROJECT_FILE_PARAM, { .widget = FileWidget {} } },
        }
    });
    m_argUiRegister->reg(project::ImportFileCommand::id, CommandUi {
        .args = {
            { project::PROJECT_FILE_PARAM, { .widget = FileWidget {} } },
        }
    });
    m_argUiRegister->reg(playback::PLAYBACK_SEEK_COMMAND, CommandUi {
        .args = {
            { playback::PLAYBACK_SEEK_TIME_PARAM, { .widget = TimeWidget {} } },
        }
    });
    m_argUiRegister->reg(trackedit::TRACKEDIT_SET_SELECTION_COMMAND, CommandUi {
        .args = {
            { trackedit::TRACKEDIT_START_PARAM, halfTime },
            { trackedit::TRACKEDIT_END_PARAM, halfTime },
        }
    });
    m_argUiRegister->reg(trackedit::SelectTimeCommand::id, CommandUi {
        .args = {
            { trackedit::TRACKEDIT_START_PARAM, sampleAccurateOffset },
            { trackedit::TRACKEDIT_END_PARAM, sampleAccurateOffset },
        }
    });
    m_argUiRegister->reg(trackedit::TRACKEDIT_TRACK_CHANGE_FORMAT_COMMAND, CommandUi {
        .args = {
            { trackedit::TRACKEDIT_FORMAT_PARAM, { .widget = ChoiceWidget { .choices = formats } } },
        }
    });
    m_argUiRegister->reg(trackedit::TRACKEDIT_CLIP_CHANGE_COLOR_COMMAND, CommandUi {
        .args = {
            { trackedit::TRACKEDIT_COLOR_INDEX_PARAM, color },
        }
    });
    m_argUiRegister->reg(trackedit::TRACKEDIT_TRACK_CHANGE_COLOR_COMMAND, CommandUi {
        .args = {
            { trackedit::TRACKEDIT_COLOR_INDEX_PARAM, color },
        }
    });
}

void MacroManagerContext::onAllInited(const IApplication::RunMode& mode)
{
    if (mode == IApplication::RunMode::AudioPluginRegistration) {
        return;
    }

    m_runOnFilesStarter = std::make_shared<RunOnFilesStarter>(iocContext());
    m_runOnFilesStarter->init();

    m_commandsController = std::make_shared<MacrosCommandsController>(iocContext());
    m_commandsController->init();
}
