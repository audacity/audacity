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
#ifndef AU_APPSHELL_STARTUPSCENARIO_H
#define AU_APPSHELL_STARTUPSCENARIO_H

#include "istartupscenario.h"

#include <QTimer>

#include "framework/global/async/asyncable.h"
#include "framework/global/modularity/ioc.h"
#include "framework/interactive/iinteractive.h"
#include "framework/rcommand/icommanddispatcher.h"
#include "framework/multiwindows/imultiwindowsprovider.h"
#include "framework/ui/iuiconfiguration.h"
#include "update/iappupdatescenario.h"
#include "record/irecordcontroller.h"
#include "playback/iplaybackcontroller.h"

#include "appshell/iappshellconfiguration.h"
#include "appshell/internal/isessionsmanager.h"
#include "effects/effects_base/ieffectsproviderinitializer.h"

namespace au::appshell {
class StartupScenario : public au::appshell::IStartupScenario, public muse::async::Asyncable, public muse::Contextable
{
protected:
    muse::GlobalInject<IAppShellConfiguration> configuration;
    muse::GlobalInject<muse::mi::IMultiWindowsProvider> multiwindowsProvider;
    muse::GlobalInject<muse::ui::IUiConfiguration> uiConfiguration;

    muse::ContextInject<muse::IInteractive> interactive { this };
    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher { this };
    muse::ContextInject<ISessionsManager> sessionsManager { this };
    muse::ContextInject<effects::IEffectsProviderInitializer> effectsProviderInitializer { this };
    muse::ContextInject<muse::update::IAppUpdateScenario> appUpdateScenario { this };
    muse::ContextInject<record::IRecordController> recordController { this };
    muse::ContextInject<playback::IPlaybackController> playbackController { this };

public:
    StartupScenario(const muse::modularity::ContextPtr& ctx)
        : muse::Contextable(ctx) {}
    virtual ~StartupScenario() = default;

    void setStartupType(const std::optional<std::string>& type) override;

    bool isStartWithNewFileAsSecondaryInstance() const override;

    const au::project::ProjectFile& startupProjectFile() const override;
    void setStartupProjectFile(const std::optional<au::project::ProjectFile>& file) override;
    const muse::io::paths_t& startupMediaFiles() const override;
    void setStartupMediaFiles(const muse::io::paths_t& files) override;
    bool removeMediaFilesAfterImport() const override;
    void setRemoveMediaFilesAfterImport(bool remove) override;
    void setStartupUrl(const QString& url) override;

    muse::async::Promise<muse::Ret> runOnSplashScreen() override;
    muse::async::Promise<muse::Ret> runAfterSplashScreen() override;
    muse::async::Notification startupPageOpened() const override;
    bool startupCompleted() const override;

protected:
    virtual StartupModeType resolveStartupModeType() const;
    virtual bool allowsFirstLaunchOverride() const;
    virtual bool allowsRecoveryOverride() const;
    virtual void showStartupDialogsIfNeed(StartupModeType modeType);

    bool hasExplicitStartupTarget() const;

private:
    void onStartupPageOpened(StartupModeType modeType);

    muse::Uri startupPageUri(StartupModeType modeType) const;

    void openProject(const au::project::ProjectFile& file);

    void restoreLastSession();
    bool alreadyCheckedForUpdateToday() const;
    bool isAudioActive() const;
    void tryCheckForUpdate();
    void startUpdateCheckTimer();

    std::string m_startupTypeStr;
    au::project::ProjectFile m_startupProjectFile;
    muse::io::paths_t m_startupMediaFiles;
    bool m_removeMediaFilesAfterImport = false;
    QString m_startupUrl;
    bool m_startupCompleted = false;
    muse::async::Notification m_startupPageOpened;
    QTimer m_updateCheckTimer;
};
}

#endif // AU_APPSHELL_STARTUPSCENARIO_H
