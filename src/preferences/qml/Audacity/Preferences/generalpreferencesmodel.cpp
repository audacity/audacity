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
#include "generalpreferencesmodel.h"

#include "languages/languageserrors.h"

#include <QLocale>
#include <QStorageInfo>

#include "log.h"
#include "translation.h"

using namespace au::appshell;
using namespace muse::languages;

GeneralPreferencesModel::GeneralPreferencesModel(QObject* parent)
    : QObject(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

void GeneralPreferencesModel::load()
{
    languagesConfiguration()->currentLanguageCode().ch.onReceive(this, [this](const QString& languageCode) {
        emit currentLanguageCodeChanged(languageCode);
    });

    setRestartRequired(languagesService()->restartRequiredToApplyLanguage());
    languagesService()->restartRequiredToApplyLanguageChanged().onReceive(this, [this](bool required) {
        setRestartRequired(required);
    });

    projectConfiguration()->temporaryDirChanged().onReceive(this, [this](muse::io::path_t) {
        emit temporaryDirChanged();
    });
}

void GeneralPreferencesModel::checkUpdateForCurrentLanguage()
{
    QString languageCode = currentLanguageCode();

    m_languageUpdateProgress = languagesService()->update(languageCode);

    m_languageUpdateProgress.progressChanged().onReceive(this, [this](int64_t current, int64_t total, const std::string& status) {
        emit receivingUpdateForCurrentLanguage(current, total, QString::fromStdString(status));
    });

    m_languageUpdateProgress.finished().onReceive(this, [this, languageCode](const muse::ProgressResult& res) {
        // A failed download stops halfway, which would leave the progress bar in place of the button
        emit receivingUpdateForCurrentLanguage(0, 0, QString());

        QString languageName = languagesService()->language(languageCode).name;
        if (res.ret.code() == static_cast<int>(Err::AlreadyUpToDate)) {
            //: %1 is the name of the language whose translation files are up to date
            QString msg = muse::qtrc("preferences", "Your version of “%1” is up to date.").arg(languageName);
            interactive()->info(msg.toStdString(), std::string());
        } else if (!res.ret) {
            //: %1 is the name of the language whose translation files could not be updated
            QString msg = muse::qtrc("preferences", "Could not update “%1”.").arg(languageName);
            interactive()->error(msg.toStdString(), res.ret.text());
        }
    });
}

QVariantList GeneralPreferencesModel::languages() const
{
    QList<Language> languages = languagesService()->languages().values();

    std::sort(languages.begin(), languages.end(), [](const Language& l, const Language& r) {
        return l.code < r.code;
    });

    QVariantList result;

    for (const Language& language : languages) {
        QVariantMap languageObj;
        languageObj["code"] = language.code;
        languageObj["name"] = language.name;
        result << languageObj;
    }

    if (languagesService()->hasPlaceholderLanguage()) {
        QVariantMap placeholderLanguageObj;
        placeholderLanguageObj["code"] = PLACEHOLDER_LANGUAGE_CODE;
        placeholderLanguageObj["name"] = "«Placeholder translations»";
        result.prepend(placeholderLanguageObj);
    }

    QVariantMap systemLanguageObj;
    systemLanguageObj["code"] = SYSTEM_LANGUAGE_CODE;
    systemLanguageObj["name"] = systemLanguageEntryName();
    result.prepend(systemLanguageObj);

    return result;
}

QString GeneralPreferencesModel::currentLanguageCode() const
{
    return languagesConfiguration()->currentLanguageCode().val;
}

QString GeneralPreferencesModel::systemLanguageEntryName() const
{
    // The name from the languages list, when the app supports the system language
    QString languageName = languagesService()->language(SYSTEM_LANGUAGE_CODE).name;
    if (languageName.isEmpty()) {
        languageName = QLocale::system().nativeLanguageName();
    }
    if (languageName.isEmpty()) {
        return muse::qtrc("preferences", "System default");
    }

    //: %1 is the name of the language of the system, in that language. Example: "System: Français"
    return muse::qtrc("preferences", "System: %1").arg(languageName);
}

bool GeneralPreferencesModel::canUpdateCurrentLanguage() const
{
    // The app is written in this language, so there is no translation of it to download
    static const QString SOURCE_LANGUAGE_CODE("en_US");

    // Empty when "System default" finds no supported language
    const QString code = languagesService()->language(currentLanguageCode()).code;

    // The placeholder translations are built with the app, the server has none
    return !code.isEmpty() && code != SOURCE_LANGUAGE_CODE && code != PLACEHOLDER_LANGUAGE_CODE;
}

QStringList GeneralPreferencesModel::keyboardLayouts() const
{
    NOT_IMPLEMENTED;
    return { "US-QWERTY", "UK-QWERTY", "QWERTZ", "AZERTY" };
}

QString GeneralPreferencesModel::currentKeyboardLayout() const
{
    return shortcutsConfiguration()->currentKeyboardLayout();
}

bool GeneralPreferencesModel::isOSCRemoteControl() const
{
    return false;
}

int GeneralPreferencesModel::oscPort() const
{
    return 0;
}

void GeneralPreferencesModel::setCurrentLanguageCode(const QString& currentLanguageCode)
{
    if (currentLanguageCode == this->currentLanguageCode()) {
        return;
    }

    languagesConfiguration()->setCurrentLanguageCode(currentLanguageCode);
    emit currentLanguageCodeChanged(currentLanguageCode);
}

void GeneralPreferencesModel::setCurrentKeyboardLayout(const QString& keyboardLayout)
{
    if (keyboardLayout == this->currentKeyboardLayout()) {
        return;
    }

    shortcutsConfiguration()->setCurrentKeyboardLayout(keyboardLayout);
    emit currentKeyboardLayoutChanged();
}

void GeneralPreferencesModel::setIsOSCRemoteControl(bool isOSCRemoteControl)
{
    NOT_IMPLEMENTED;
    emit isOSCRemoteControlChanged(isOSCRemoteControl);
}

void GeneralPreferencesModel::setOscPort(int oscPort)
{
    NOT_IMPLEMENTED;
    emit oscPortChanged(oscPort);
}

bool GeneralPreferencesModel::restartRequired() const
{
    return m_restartRequired;
}

void GeneralPreferencesModel::setRestartRequired(bool restartRequired)
{
    if (m_restartRequired == restartRequired) {
        return;
    }
    m_restartRequired = restartRequired;
    emit restartRequiredChanged();
}

QString GeneralPreferencesModel::availableSpace() const
{
    QString path = projectConfiguration()->temporaryDir().toQString();
    QStorageInfo storage(path);

    QString msg = muse::qtrc("preferences", "%1 GB")
                  .arg(QString::number(storage.bytesAvailable() / (1024 * 1024 * 1024)));

    return msg;
}

QString GeneralPreferencesModel::temporaryDir() const
{
    return projectConfiguration()->temporaryDir().toQString();
}

void GeneralPreferencesModel::setTemporaryDir(const QString& path)
{
    if (path == projectConfiguration()->temporaryDir().toQString()) {
        return;
    }

    auto newPath = muse::io::path_t(path);
    projectConfiguration()->setTemporaryDir(newPath);

    QString title = muse::qtrc("preferences", "Temp directory update");
    QString msg = muse::qtrc("preferences", "Changes to temporary directory will not take effect until Audacity is restarted");
    interactive()->info(title.toStdString(), msg.toStdString());
}

void GeneralPreferencesModel::setNumberFormat(int format)
{
    Q_UNUSED(format);
    NOT_IMPLEMENTED;
}
