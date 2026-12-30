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
#include "firstlaunchsetupmodel.h"

#include "global/translation.h"
#include "global/async/async.h"

namespace {
const char* THEMES_PAGE = "ThemesPage.qml";
const char* CLIP_VISUALIZATION_PAGE = "ClipVisualizationPage.qml";
const char* WORKSPACE_LAYOUT_PAGE = "WorkspaceLayoutPage.qml";
const char* SIGNIN_AUDIO_COM_PAGE = "SigninAudiocomPage.qml";
const char* APP_UPDATES_AND_USAGE_INFO_PAGE = "AppUpdatesAndUsageInfoPage.qml";
}

using namespace muse;
using namespace au::appshell;

FirstLaunchSetupModel::FirstLaunchSetupModel(QObject* parent)
    : QObject(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
    m_pages = {
        Page { THEMES_PAGE, "audacity://project" },
        Page { CLIP_VISUALIZATION_PAGE, "audacity://project" },
        Page { WORKSPACE_LAYOUT_PAGE, "audacity://project" },
    };
}

void FirstLaunchSetupModel::load()
{
    if (m_loaded) {
        return;
    }

    if (au3CloudService()->enabled()) {
        m_signInPageIndex = m_pages.size();
        m_pages.append(Page { SIGNIN_AUDIO_COM_PAGE, "audacity://project", { { "isCreateAccountMode", true } } });

        m_usageInfoPageIndex = m_pages.size();
        m_pages.append(Page { APP_UPDATES_AND_USAGE_INFO_PAGE, "audacity://project" });
    }

    setCurrentPageIndex(0);
    m_loaded = true;
}

int FirstLaunchSetupModel::numberOfPages() const
{
    return m_pages.size();
}

int FirstLaunchSetupModel::currentPageIndex() const
{
    return m_currentPageIndex;
}

QVariantMap FirstLaunchSetupModel::Page::toMap() const
{
    return {
        { "url", m_url },
        { "properties", m_properties },
    };
}

QVariantMap FirstLaunchSetupModel::currentPage() const
{
    if (m_currentPageIndex < 0 || m_currentPageIndex >= m_pages.size()) {
        return {};
    }

    return m_pages.at(m_currentPageIndex).toMap();
}

bool FirstLaunchSetupModel::canGoBack() const
{
    return m_currentPageIndex > 0;
}

bool FirstLaunchSetupModel::canGoForward() const
{
    return m_currentPageIndex < m_pages.size() - 1;
}

bool FirstLaunchSetupModel::canFinish() const
{
    return m_currentPageIndex == m_pages.size() - 1;
}

void FirstLaunchSetupModel::setCurrentPageIndex(int index)
{
    if (index == m_currentPageIndex || index < 0 || index >= m_pages.size()) {
        return;
    }

    m_currentPageIndex = index;
    emit currentPageChanged();
    emit nextButtonTextChanged();

    async::Async::call(this, [this]() {
        interactive()->open(m_pages.at(m_currentPageIndex).m_backgroundUri);
    });
}

QString FirstLaunchSetupModel::dialogTitle() const
{
    //: Title of the setup dialog that opens when Audacity starts for the first time.
    return muse::qtrc("appshell/gettingstarted", "Getting started");
}

QString FirstLaunchSetupModel::backButtonText() const
{
    //: This button returns to the previous setup page.
    return muse::qtrc("global", "Back");
}

QString FirstLaunchSetupModel::nextButtonText() const
{
    if (m_currentPageIndex < 0 || m_currentPageIndex >= m_pages.size()) {
        return "";
    }

    if (m_currentPageIndex == m_signInPageIndex) {
        //: This button continues setup without signing in to audio.com.
        return muse::qtrc("global", "Skip");
    }

    if (m_currentPageIndex == m_usageInfoPageIndex) {
        //: This button completes setup with anonymous usage sharing on. It leaves update and crash report settings unchanged.
        return muse::qtrc("appshell/gettingstarted", "Turn on");
    }

    if (canFinish()) {
        //: This button accepts the selected settings and completes setup.
        return muse::qtrc("appshell/gettingstarted", "Accept & continue");
    }

    //: This button opens the next setup page.
    return muse::qtrc("global", "Next");
}

QString FirstLaunchSetupModel::formatPageProgress(int current, int total) const
{
    //: %1 is the current setup page number. %2 is the total number of setup pages.
    return muse::qtrc("appshell/gettingstarted", "%1 of %2").arg(current).arg(total);
}

void FirstLaunchSetupModel::finish()
{
    configuration()->setHasCompletedFirstLaunchSetup(true);
}
