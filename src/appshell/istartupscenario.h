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
#ifndef AU_APPSHELL_ISTARTUPSCENARIO_H
#define AU_APPSHELL_ISTARTUPSCENARIO_H

#include <optional>

#include <QString>

#include "global/async/notification.h"
#include "global/async/promise.h"
#include "modularity/imoduleinterface.h"

#include "project/types/projecttypes.h"

namespace au::appshell {
class IStartupScenario : MODULE_EXPORT_INTERFACE
{
    INTERFACE_ID(IStartupScenario)

public:
    virtual ~IStartupScenario() = default;

    virtual void setStartupType(const std::optional<std::string>& type) = 0;

    virtual bool isStartWithNewFileAsSecondaryInstance() const = 0;

    virtual const project::ProjectFile& startupProjectFile() const = 0;
    virtual void setStartupProjectFile(const std::optional<project::ProjectFile>& file) = 0;
    virtual const muse::io::paths_t& startupMediaFiles() const = 0;
    virtual void setStartupMediaFiles(const muse::io::paths_t& files) = 0;
    virtual bool removeMediaFilesAfterImport() const = 0;
    virtual void setRemoveMediaFilesAfterImport(bool remove) = 0;
    virtual void setStartupUrl(const QString& url) = 0;

    virtual muse::async::Promise<muse::Ret> runOnSplashScreen() = 0;
    virtual muse::async::Promise<muse::Ret> runAfterSplashScreen() = 0;
    virtual muse::async::Notification startupPageOpened() const = 0;
    virtual bool startupCompleted() const = 0;
};
}

#endif // AU_APPSHELL_ISTARTUPSCENARIO_H
