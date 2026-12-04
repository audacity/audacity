/*
 * SPDX-License-Identifier: GPL-3.0-only
 * Audacity-CLA-applies
 *
 * Audacity
 * A Digital Audio Editor
 *
 * Copyright (C) 2024 Audacity BVBA and others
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
#include "projectmodule.h"

#include "framework/global/modularity/ioc.h"

#include "framework/interactive/iinteractiveuriregister.h"
#include "framework/rcommand/icommandsregister.h"
#include "framework/rcommand/icommandsstate.h"

#include "macromanager/imacroarguiregister.h"

#include "projectcommands.h"

#include "internal/projectactionscontroller.h"
#include "internal/projectconfiguration.h"
#include "internal/projectcreator.h"
#include "internal/projectcommandsregister.h"
#include "internal/projectcommandsstate.h"
#include "internal/thumbnailcreator.h"
#include "internal/projectautosaver.h"
#include "internal/projectprovider.h"
#include "internal/au3/au3metadata.h"

#include "view/projectpropertiesmodel.h"
#include "view/projectspagemodel.h"
#include "view/recentprojectsmodel.h"
#include "view/cloudprojectsmodel.h"
#include "view/cloudprojectsyncmodel.h"
#include "view/cloudaudiofilesmodel.h"
#include "view/projectthumbnailloader.h"
#include "view/thumbnailloader.h"
#include "view/pixmapprojectthumbnailview.h"
#include "view/newprojectmodel.h"
#include "internal/opensaveprojectscenario.h"

#ifdef Q_OS_MAC
#include "internal/platform/macos/macosrecentfilescontroller.h"
#elif defined (Q_OS_WIN)
#include "internal/platform/windows/windowsrecentfilescontroller.h"
#else
#include "internal/recentfilescontroller.h"
#endif

using namespace au::project;
using namespace muse::modularity;

static const std::string mname("project");

static void project_init_qrc()
{
    Q_INIT_RESOURCE(project);
}

std::string ProjectModule::moduleName() const
{
    return mname;
}

void ProjectModule::registerExports()
{
    m_configuration = std::make_shared<ProjectConfiguration>();

#ifdef Q_OS_MAC
    m_recentFilesController = std::make_shared<MacOSRecentFilesController>();
#elif defined(Q_OS_WIN)
    m_recentFilesController = std::make_shared<WindowsRecentFilesController>();
#else
    m_recentFilesController = std::make_shared<RecentFilesController>();
#endif

    globalIoc()->registerExport<IProjectConfiguration>(mname, m_configuration);
    globalIoc()->registerExport<IRecentFilesController>(mname, m_recentFilesController);
}

void ProjectModule::resolveImports()
{
    auto ir = globalIoc()->resolve<muse::interactive::IInteractiveUriRegister>(mname);
    if (ir) {
        ir->registerQmlUri(muse::Uri("audacity://project/new"), "Audacity/Project/NewProjectDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://project/asklocationtype"), "Audacity/Project/AskLocationTypeDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://project/savetocloud"), "Audacity/Project/SaveToCloudDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://project/cloudprojectsyncing"), "Audacity/Project/CloudProjectSyncDialog.qml");
    }

    auto cr = globalIoc()->resolve<muse::rcommand::ICommandsRegister>(mname);
    if (cr) {
        cr->reg(std::make_shared<ProjectCommandsRegister>());
    }
}

void ProjectModule::registerResources()
{
    project_init_qrc();
}

void ProjectModule::registerUiTypes()
{
    qmlRegisterType<ProjectsPageModel>("Audacity.Project", 1, 0, "ProjectsPageModel");
    qmlRegisterUncreatableType<AbstractItemModel>("Audacity.Project", 1, 0, "AbstractItemModel",
                                                  "Not creatable as it is an abstract type");
    qmlRegisterType<RecentProjectsModel>("Audacity.Project", 1, 0, "RecentProjectsModel");
    qmlRegisterType<CloudProjectsModel>("Audacity.Project", 1, 0, "CloudProjectsModel");
    qmlRegisterType<CloudAudioFilesModel>("Audacity.Project", 1, 0, "CloudAudioFilesModel");
    qmlRegisterType<NewProjectModel>("Audacity.Project", 1, 0, "NewProjectModel");
    qmlRegisterType<ProjectThumbnailLoader>("Audacity.Project", 1, 0, "ProjectThumbnailLoader");
    qmlRegisterType<ThumbnailLoader>("Audacity.Project", 1, 0, "ThumbnailLoader");
    qmlRegisterType<PixmapProjectThumbnailView>("Audacity.Project", 1, 0, "PixmapProjectThumbnailView");
    qmlRegisterType<ProjectPropertiesModel>("Audacity.Project", 1, 0, "ProjectPropertiesModel");
    qmlRegisterType<CloudProjectSyncModel>("Audacity.Project", 1, 0, "CloudProjectSyncModel");

    qmlRegisterUncreatableType<QMLSaveLocationType>("Audacity.Project", 1, 0, "SaveLocationType",
                                                    "Not creatable as it is an enum type");
}

void ProjectModule::onInit(const muse::IApplication::RunMode&)
{
    m_configuration->init();
    m_recentFilesController->init();
}

IContextSetup* ProjectModule::newContext(const muse::modularity::ContextPtr& ctx) const
{
    return new ProjectContext(ctx);
}

// =====================================================
// ProjectContext
// =====================================================

void ProjectContext::registerExports()
{
    m_actionsController = std::make_shared<ProjectActionsController>(iocContext());
    m_thumbnailCreator = std::make_shared<ThumbnailCreator>();
    m_tagsAccessor = std::make_shared<Au3Metadata>(iocContext());

    ioc()->registerExport<IProjectCreator>(mname, std::make_shared<ProjectCreator>(iocContext()));
    ioc()->registerExport<IProjectFilesController>(mname, m_actionsController);
    ioc()->registerExport<muse::mi::IProjectProvider>(mname, std::make_shared<ProjectProvider>(iocContext()));
    ioc()->registerExport<IOpenSaveProjectScenario>(mname, new OpenSaveProjectScenario(iocContext()));
    ioc()->registerExport<IThumbnailCreator>(mname, m_thumbnailCreator);
    ioc()->registerExport<IMetadata>(mname, m_tagsAccessor);
}

void ProjectContext::resolveImports()
{
    auto cs = ioc()->resolve<muse::rcommand::ICommandsState>(mname);
    if (cs) {
        cs->reg(std::make_shared<ProjectCommandsState>(iocContext()));
    }

    auto ar = ioc()->resolve<macromanager::IMacroArgUiRegister>(mname);
    if (ar) {
        ar->reg(OpenFileCommand::id, macromanager::CommandUi {
            .args = {
                { PROJECT_FILE_PARAM, { .widget = macromanager::FileWidget {} } },
            }
        });
        ar->reg(ImportFileCommand::id, macromanager::CommandUi {
            .args = {
                { PROJECT_FILE_PARAM, { .widget = macromanager::FileWidget {} } },
            }
        });
    }
}

void ProjectContext::onInit(const muse::IApplication::RunMode&)
{
    m_actionsController->init();
}

void ProjectContext::onDeinit()
{
}
