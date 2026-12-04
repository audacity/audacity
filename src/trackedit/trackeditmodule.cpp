/*
 * SPDX-License-Identifier: GPL-3.0-only
 * MuseScore-CLA-applies
 *
 * MuseScore
 * Music Composition & Notation
 *
 * Copyright (C) 2021 MuseScore BVBA and others
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License version 3 as
 * published by the Free Software Foundation.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <https://www.gnu.org/licenses/>.
 */
#include "trackeditmodule.h"

#include <algorithm>
#include <iterator>
#include <vector>

#include <QtQml>

#include "framework/global/modularity/ioc.h"

#include "framework/interactive/iinteractiveuriregister.h"
#include "framework/global/api/iapiregister.h"
#include "framework/rcommand/icommandsregister.h"
#include "framework/rcommand/icommandsstate.h"
#include "macromanager/imacroarguiregister.h"
#include "macromanager/imacrostephandlersregister.h"

#include "api/projectapi.h"

#include "dom/track.h"
#include "trackeditcommands.h"

#include "internal/trackeditactionscontroller.h"
#include "internal/trackeditcommandsregister.h"
#include "internal/trackeditcommandsstate.h"
#include "internal/trackeditinteraction.h"
#include "internal/trackeditconfiguration.h"
#include "internal/trackeditoperationcontroller.h"
#include "internal/clipboarddata.h"
#include "internal/selectstephandler.h"
#include "internal/clipfades.h"
#include "internal/tracknavigationcontroller.h"
#include "internal/tracksviewrequestsservice.h"
#include "internal/trackspectrogramsettingsupdater.h"
#include "internal/undomanager.h"

#include "view/deletebehaviorpanelmodel.h"
#include "view/pastebehaviorpanelmodel.h"
#include "view/tracknavigationmodel.h"
#include "view/selectstepparamsmodel.h"

#include "internal/au3/au3trackeditproject.h"
#include "internal/au3/au3selectioncontroller.h"
#include "internal/au3/au3projecthistory.h"
#include "internal/au3/au3trackeditclipboard.h"

#include "internal/au3/au3tracksinteraction.h"
#include "internal/au3/au3clipsinteraction.h"
#include "internal/au3/au3labelsinteraction.h"

using namespace au::trackedit;
using namespace muse;
using namespace muse::modularity;
using namespace muse::ui;

static const std::string mname("trackedit");

TrackeditModule::TrackeditModule()
{
}

static void trackedit_init_qrc()
{
    Q_INIT_RESOURCE(trackedit);
}

std::string TrackeditModule::moduleName() const
{
    return mname;
}

void TrackeditModule::registerExports()
{
    m_configuration = std::make_shared<TrackeditConfiguration>();

    globalIoc()->registerExport<ITrackeditConfiguration>(mname, m_configuration);
    globalIoc()->registerExport<IClipboardData>(mname, std::make_shared<ClipboardData>());
    globalIoc()->registerExport<ITrackeditProjectCreator>(mname, std::make_shared<Au3TrackeditProjectCreator>());
}

void TrackeditModule::registerUiTypes()
{
    qmlRegisterType<DeleteBehaviorPanelModel>("Audacity.TrackEdit", 1, 0, "DeleteBehaviorPanelModel");
    qmlRegisterType<PasteBehaviorPanelModel>("Audacity.TrackEdit", 1, 0, "PasteBehaviorPanelModel");
    qmlRegisterType<TrackNavigationModel>("Audacity.TrackEdit", 1, 0, "TrackNavigationModel");
    qmlRegisterType<SelectStepParamsModel>("Audacity.TrackEdit", 1, 0, "SelectStepParamsModel");
}

void TrackeditModule::resolveImports()
{
    auto ar = globalIoc()->resolve<muse::api::IApiRegister>(mname);
    if (ar) {
        ar->regApiCreator(mname, "Audacity.Project", new muse::api::ApiCreator<api::ProjectApi>());
    }

    auto cr = globalIoc()->resolve<muse::rcommand::ICommandsRegister>(mname);
    if (cr) {
        cr->reg(std::make_shared<TrackeditCommandsRegister>());
    }

    auto ir = globalIoc()->resolve<muse::interactive::IInteractiveUriRegister>(mname);
    if (ir) {
        ir->registerQmlUri(muse::Uri("audacity://trackedit/custom_rate"), "Audacity/TrackEdit/CustomRateDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://trackedit/custom_time"), "Audacity/TrackEdit/CustomTimeDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://trackedit/delete_behavior"), "Audacity/TrackEdit/DeleteBehaviorOnboardingDialog.qml");
        ir->registerQmlUri(muse::Uri(
                               "audacity://trackedit/delete_behavior_followup"),
                           "Audacity/TrackEdit/DeleteBehaviorOnboardingFollowupDialog.qml");
        ir->registerQmlUri(SELECT_STEP_DIALOG_URI, "Audacity/TrackEdit/SelectStepDialog.qml");
    }
}

void TrackeditModule::registerResources()
{
    trackedit_init_qrc();
}

void TrackeditModule::onInit(const muse::IApplication::RunMode&)
{
    m_configuration->init();

    TimeSignatureRestorer::reg();
}

IContextSetup* TrackeditModule::newContext(const muse::modularity::ContextPtr& ctx) const
{
    return new TrackeditContext(ctx);
}

// =====================================================
// TrackeditContext
// =====================================================

void TrackeditContext::registerExports()
{
    m_trackeditController = std::make_shared<TrackeditActionsController>(iocContext());
    m_selectionController = std::make_shared<Au3SelectionController>(iocContext());
    m_trackNavigationController = std::make_shared<TrackNavigationController>(iocContext());
    m_trackSpectrogramSettingsUpdater = std::make_shared<TrackSpectrogramSettingsUpdater>(iocContext());
    m_tracksViewRequestsService = std::make_shared<TracksViewRequestsService>(iocContext());
    m_clipFades = std::make_shared<ClipFades>(iocContext());

    ioc()->registerExport<ITrackeditInteraction>(mname,
                                                 new TrackeditInteraction(iocContext(), std::make_unique<TrackeditOperationController>(
                                                                              iocContext(), std::make_unique<UndoManager>(iocContext()))));
    ioc()->registerExport<ISelectionController>(mname, m_selectionController);
    ioc()->registerExport<IProjectHistory>(mname, new Au3ProjectHistory(iocContext()));
    ioc()->registerExport<ITrackeditClipboard>(mname, new Au3TrackeditClipboard(iocContext()));
    ioc()->registerExport<ITrackNavigationController>(mname, m_trackNavigationController);
    ioc()->registerExport<ITracksViewRequestsService>(mname, m_tracksViewRequestsService);
    ioc()->registerExport<IClipFades>(mname, m_clipFades);

    ioc()->registerExport<ITracksInteraction>(mname, new Au3TracksInteraction(iocContext()));
    ioc()->registerExport<IClipsInteraction>(mname, new Au3ClipsInteraction(iocContext()));
    ioc()->registerExport<ILabelsInteraction>(mname, new Au3LabelsInteraction(iocContext()));
}

void TrackeditContext::resolveImports()
{
    auto cs = ioc()->resolve<muse::rcommand::ICommandsState>(mname);
    if (cs) {
        cs->reg(std::make_shared<TrackeditCommandsState>(iocContext()));
    }

    auto sr = ioc()->resolve<macromanager::IMacroStepHandlersRegister>(mname);
    if (sr) {
        sr->reg(std::make_shared<SelectStepHandler>(iocContext()));
    }

    auto ar = ioc()->resolve<macromanager::IMacroArgUiRegister>(mname);
    if (ar) {
        const macromanager::ArgUi halfTime { .widget = macromanager::TimeWidget {}, .width = macromanager::ArgWidth::Half };

        std::vector<macromanager::Choice> formats;
        std::ranges::transform(availableTrackFormats(), std::back_inserter(formats), [](const TrackFormatInfo& info) {
            return macromanager::Choice { .value = Val(static_cast<int>(info.format)), .label = info.description };
        });

        ar->reg(TRACKEDIT_SET_SELECTION_COMMAND, macromanager::CommandUi {
            .args = {
                { TRACKEDIT_START_PARAM, halfTime },
                { TRACKEDIT_END_PARAM, halfTime },
            }
        });
        ar->reg(TRACKEDIT_TRACK_CHANGE_FORMAT_COMMAND, macromanager::CommandUi {
            .args = {
                { TRACKEDIT_FORMAT_PARAM, { .widget = macromanager::ChoiceWidget { .choices = formats } } },
            }
        });
    }
}

void TrackeditContext::onInit(const muse::IApplication::RunMode&)
{
    m_trackeditController->init();
    m_selectionController->init();
    m_trackNavigationController->init();
    m_trackSpectrogramSettingsUpdater->init();
    m_clipFades->init();
}

void TrackeditContext::onDeinit()
{
}
