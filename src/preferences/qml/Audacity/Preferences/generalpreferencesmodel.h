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
#ifndef AU_APPSHELL_GENERALPREFERENCESMODEL_H
#define AU_APPSHELL_GENERALPREFERENCESMODEL_H

#include <QObject>
#include <QtQml/qqmlregistration.h>

#include "framework/global/modularity/ioc.h"
#include "framework/global/async/asyncable.h"
#include "framework/global/progress.h"

#include "framework/interactive/iinteractive.h"
#include "framework/languages/ilanguagesconfiguration.h"
#include "framework/languages/ilanguagesservice.h"
#include "framework/shortcuts_v2/ishortcutsconfiguration.h"

#include "project/iprojectconfiguration.h"

namespace au::appshell {
class GeneralPreferencesModel : public QObject, public muse::async::Asyncable, public muse::Contextable
{
    Q_OBJECT
    QML_ELEMENT

    muse::GlobalInject<muse::languages::ILanguagesConfiguration> languagesConfiguration;
    muse::GlobalInject<muse::languages::ILanguagesService> languagesService;
    muse::GlobalInject<muse::shortcuts::IShortcutsConfiguration> shortcutsConfiguration;
    muse::GlobalInject<au::project::IProjectConfiguration> projectConfiguration;

    muse::ContextInject<muse::IInteractive> interactive { this };

    Q_PROPERTY(QVariantList languages READ languages NOTIFY languagesChanged)
    Q_PROPERTY(QString currentLanguageCode READ currentLanguageCode WRITE setCurrentLanguageCode NOTIFY currentLanguageCodeChanged)
    Q_PROPERTY(bool canUpdateCurrentLanguage READ canUpdateCurrentLanguage NOTIFY currentLanguageCodeChanged)

    Q_PROPERTY(QStringList keyboardLayouts READ keyboardLayouts CONSTANT)
    Q_PROPERTY(QString currentKeyboardLayout READ currentKeyboardLayout WRITE setCurrentKeyboardLayout NOTIFY currentKeyboardLayoutChanged)

    Q_PROPERTY(bool isOSCRemoteControl READ isOSCRemoteControl WRITE setIsOSCRemoteControl NOTIFY isOSCRemoteControlChanged)
    Q_PROPERTY(int oscPort READ oscPort WRITE setOscPort NOTIFY oscPortChanged)

    Q_PROPERTY(bool restartRequired READ restartRequired WRITE setRestartRequired NOTIFY restartRequiredChanged)

    Q_PROPERTY(QString temporaryDir READ temporaryDir NOTIFY temporaryDirChanged)
    Q_PROPERTY(QString availableSpace READ availableSpace NOTIFY availableSpaceChanged)

public:
    explicit GeneralPreferencesModel(QObject* parent = nullptr);

    Q_INVOKABLE void load();
    Q_INVOKABLE void checkUpdateForCurrentLanguage();

    Q_INVOKABLE void setNumberFormat(int format);

    QString temporaryDir() const;
    Q_INVOKABLE void setTemporaryDir(const QString& path);

    QVariantList languages() const;
    QString currentLanguageCode() const;
    bool canUpdateCurrentLanguage() const;

    QStringList keyboardLayouts() const;
    QString currentKeyboardLayout() const;

    bool isOSCRemoteControl() const;
    int oscPort() const;
    bool restartRequired() const;

    QString availableSpace() const;

public slots:
    void setCurrentLanguageCode(const QString& currentLanguageCode);
    void setCurrentKeyboardLayout(const QString& keyboardLayout);
    void setIsOSCRemoteControl(bool isOSCRemoteControl);
    void setOscPort(int oscPort);
    void setRestartRequired(bool restartRequired);

signals:
    void languagesChanged(QVariantList languages);
    void currentLanguageCodeChanged(QString currentLanguageCode);
    void currentKeyboardLayoutChanged();
    void isOSCRemoteControlChanged(bool isOSCRemoteControl);
    void oscPortChanged(int oscPort);

    void receivingUpdateForCurrentLanguage(int current, int total, QString status);
    void restartRequiredChanged();

    void temporaryDirChanged();
    void availableSpaceChanged();

private:
    QString systemLanguageEntryName() const;

    muse::Progress m_languageUpdateProgress;

    bool m_restartRequired = false;
};
}

#endif // AU_APPSHELL_GENERALPREFERENCESMODEL_H
