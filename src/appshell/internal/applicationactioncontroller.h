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
#ifndef AU_APPSHELL_APPLICATIONCONTROLLER_H
#define AU_APPSHELL_APPLICATIONCONTROLLER_H

#include <QObject>

#include "../iapplicationactioncontroller.h"

#include "framework/global/async/asyncable.h"
#include "framework/global/modularity/ioc.h"
#include "framework/global/iapplicationeventcontroller.h"
#include "framework/rcommand/commandable.h"
#include "framework/rcommand/icommanddispatcher.h"
#include "framework/interactive/iplatforminteractive.h"
#include "framework/ui/imainwindow.h"
#include "framework/ui/inavigationcontroller.h"
#include "framework/update/iappupdateservice.h"

#include "iappshellconfiguration.h"
#include "iapplication.h"
#include "startupscenario.h"
#include "project/iprojectfilescontroller.h"
#include "record/irecordcontroller.h"
#include "context/iuicontextresolver.h"
#include "context/iglobalcontext.h"
#include "extensions/iextensioninstaller.h"
//! TODO AU4
// #include "languages/ilanguagesservice.h"
#include "multiwindows/imultiwindowsprovider.h"
// #include "audio/isoundfontrepository.h"
// #include "istartupscenario.h"

class QFileOpenEvent;

namespace au::appshell {
class ApplicationActionController : public QObject, public IApplicationActionController, public muse::rcommand::Commandable,
    public muse::async::Asyncable, public muse::Contextable
{
    muse::GlobalInject<muse::IApplication> application;
    muse::GlobalInject<IAppShellConfiguration> configuration;
    muse::GlobalInject<muse::IPlatformInteractive> platformInteractive;
    muse::GlobalInject<muse::mi::IMultiWindowsProvider> multiwindowsProvider;
    muse::GlobalInject<muse::IApplicationEventController> applicationEventController;
    muse::GlobalInject<muse::update::IAppUpdateService> appUpdateService;

    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher { this };
    muse::ContextInject<muse::ui::IMainWindow> mainWindow { this };
    muse::ContextInject<muse::ui::INavigationController> navigationController { this };
    muse::ContextInject<muse::IInteractive> interactive { this };
    muse::ContextInject<appshell::IStartupScenario> startupScenario { this };
    muse::ContextInject<project::IProjectFilesController> projectFilesController { this };
    muse::ContextInject<record::IRecordController> recordController { this };
    muse::ContextInject<context::IUiContextResolver> uiContextResolver { this };
    muse::ContextInject<context::IGlobalContext> globalContext { this };
    muse::ContextInject<muse::extensions::IExtensionInstaller> extensionInstaller { this };

public:

    friend class FactoryResetActionTests;

    ApplicationActionController(const muse::modularity::ContextPtr& ctx)
        : muse::Contextable(ctx) {}

    void preInit();
    void init();
    void processPendingEvents();

    muse::ValCh<bool> isFullScreen() const;

    void onDragEnterEvent(QDragEnterEvent* event) override;
    void onDragMoveEvent(QDragMoveEvent* event) override;
    void onDropEvent(QDropEvent* event) override;

    muse::async::Channel<DockName> dockToggleRequested() const override;

private:
    bool eventFilter(QObject* watched, QEvent* event) override;

    void handleFileOpenEvent(const QFileOpenEvent* event);

    void setupConnections();

    bool quit(muse::IApplication::FinishMode mode = muse::IApplication::FinishMode::Default, const muse::io::path_t& installerPath = "");
    muse::Ret restart();

    muse::Ret toggleFullScreen();
    muse::Ret minimizeWindow();
    muse::Ret zoomWindow();
    muse::Ret openAboutDialog();
    muse::Ret openAboutQtDialog();

    muse::Ret openOnlineHandbookPage();
    muse::Ret openAskForHelpPage();
    muse::Ret openPreferencesDialog();
    muse::Ret openAudioSettingsDialog();
    muse::Ret openShortcutsPreferencesDialog();
    muse::Ret openEditingPreferencesDialog();
    muse::Ret openSpectrogramPreferencesDialog();

    muse::Ret revertToFactorySettings();

    bool isProjectOpened() const;

    muse::Ret doGlobalContextMenu();

    bool m_quiting = false;

    muse::async::Channel<DockName> m_dockToggleRequested;
};
}

#endif // AU_APPSHELL_APPLICATIONCONTROLLER_H
