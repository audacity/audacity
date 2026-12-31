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
import QtQuick

import Muse.Ui
import Muse.UiComponents
import Audacity.AppShell
import Audacity.Preferences

PreferencesPage {
    id: root

    Component.onCompleted: {
        preferencesModel.load()
    }

    GeneralPreferencesModel {
        id: preferencesModel

        onReceivingUpdateForCurrentLanguage: function (current, total, status) {
            languagesSection.setUpdateProgress(current, total, status)
        }
    }

    UpdatePreferencesModel {
        id: updateModel
    }

    UsageInfoPreferencesModel {
        id: usageInfoModel
    }

    Column {
        width: parent.width
        spacing: root.sectionsSpacing

        LanguagesSection {
            id: languagesSection

            languages: preferencesModel.languages
            currentLanguageCode: preferencesModel.currentLanguageCode
            isNeedRestart: preferencesModel.restartRequired
            canCheckForUpdate: preferencesModel.canUpdateCurrentLanguage

            navigation.section: root.navigationSection
            navigation.order: root.navigationOrderStart + 1

            onLanguageSelected: function (languageCode) {
                preferencesModel.currentLanguageCode = languageCode
            }

            onCheckForUpdateRequested: {
                preferencesModel.checkUpdateForCurrentLanguage()
            }

            onFocusChanged: {
                if (activeFocus) {
                    root.ensureContentVisibleRequested(Qt.rect(x, y, width, height))
                }
            }
        }

        NumberFormatSection {
            id: numberFormatSection

            //! TODO AU4: implement the formats model. This selector does nothing yet and its entry is a placeholder.
            //! It should name the system language like the language selector does ("System: %1").
            numberFormats: ["System (English)"]
            currentNumberFormatCode: "System (English)"

            navigation.section: root.navigationSection
            navigation.order: root.navigationOrderStart + 2

            onNumberFormatSelected: function (numberFormatCode) {
                preferencesModel.setNumberFormat(numberFormatCode)
            }

            onFocusChanged: {
                if (activeFocus) {
                    root.ensureContentVisibleRequested(Qt.rect(x, y, width, height))
                }
            }
        }

        SeparatorLine {
            visible: automaticUpdateSection.visible
        }

        AutomaticUpdateSection {
            id: automaticUpdateSection

            visible: updateModel.isAppUpdatable()

            isAppUpdatable: updateModel.isAppUpdatable()
            needCheckForNewAppVersion: updateModel.needCheckForNewAppVersion
            privacyPolicyUrl: updateModel.privacyPolicyUrl()

            navigation.section: root.navigationSection
            navigation.order: root.navigationOrderStart + 3

            onNeedCheckForNewAppVersionChangeRequested: function (check) {
                updateModel.needCheckForNewAppVersion = check
            }

            onFocusChanged: {
                if (activeFocus) {
                    root.ensureContentVisibleRequested(Qt.rect(x, y, width, height))
                }
            }
        }

        SeparatorLine {
            visible: crashReportsSection.visible
        }

        CrashReportsSection {
            id: crashReportsSection

            visible: usageInfoModel.isCrashReportingAvailable()

            sendCrashReports: usageInfoModel.sendCrashReports
            privacyPolicyUrl: updateModel.privacyPolicyUrl()

            navigation.section: root.navigationSection
            navigation.order: root.navigationOrderStart + 4

            onSendCrashReportsChangeRequested: function (send) {
                usageInfoModel.sendCrashReports = send
            }

            onFocusChanged: {
                if (activeFocus) {
                    root.ensureContentVisibleRequested(Qt.rect(x, y, width, height))
                }
            }
        }

        SeparatorLine {
            visible: usageInfoSection.visible
        }

        UsageInfoSection {
            id: usageInfoSection

            visible: usageInfoModel.isUsageInfoAvailable()

            sendAnonymousUsageInfo: usageInfoModel.sendAnonymousUsageInfo
            privacyPolicyUrl: updateModel.privacyPolicyUrl()

            navigation.section: root.navigationSection
            navigation.order: root.navigationOrderStart + 5

            onSendAnonymousUsageInfoChangeRequested: function (send) {
                usageInfoModel.sendAnonymousUsageInfo = send
            }

            onFocusChanged: {
                if (activeFocus) {
                    root.ensureContentVisibleRequested(Qt.rect(x, y, width, height))
                }
            }
        }

        SeparatorLine {}

        TemporaryFilesSection {
            id: temporaryFilesSection

            navigation.section: root.navigationSection
            navigation.order: root.navigationOrderStart + 6

            temporaryPath: preferencesModel.temporaryDir

            onTemporaryFilesLocationChanged: function (path) {
                preferencesModel.setTemporaryDir(path)
            }

            onFocusChanged: {
                if (activeFocus) {
                    root.ensureContentVisibleRequested(Qt.rect(x, y, width, height))
                }
            }
        }

        FreeSpaceSection {
            id: freeSpaceSection

            availableSpace: preferencesModel.availableSpace
        }

        SeparatorLine {}

        FFmpegLibrarySection {
            id: ffmpegLibrarySection

            navigation.section: root.navigationSection
            navigation.order: root.navigationOrderStart + 7

            onFocusChanged: {
                if (activeFocus) {
                    root.ensureContentVisibleRequested(Qt.rect(x, y, width, height))
                }
            }
        }
    }
}
