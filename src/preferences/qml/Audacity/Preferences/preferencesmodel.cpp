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
#include <QCursor>
#include <QGuiApplication>

#include "preferencesmodel.h"

#include "log.h"
#include "translation.h"
#include "ui/view/iconcodes.h"

using namespace au::appshell;
using namespace muse::ui;

namespace {
QString audioConfigurationFailureMessage(au::audio::ApplyStatus status)
{
    switch (status) {
    case au::audio::ApplyStatus::Busy:
        return muse::qtrc("preferences", "Audio settings are already being changed.");
    case au::audio::ApplyStatus::InvalidConfiguration:
        return muse::qtrc("preferences", "The default audio settings are invalid.");
    case au::audio::ApplyStatus::OwnerUnavailable:
        return muse::qtrc("preferences", "The active audio stream could not be stopped.");
    case au::audio::ApplyStatus::InvalidRouting:
    case au::audio::ApplyStatus::NoUsableAudioApi:
    case au::audio::ApplyStatus::NoAsioDevice:
    case au::audio::ApplyStatus::InternalError:
        return muse::qtrc("preferences", "An internal error occurred while resetting the audio settings.");
    case au::audio::ApplyStatus::Applied:
    case au::audio::ApplyStatus::NoChange:
        return {};
    }
    return {};
}

QString audioConfigurationMessage(const au::audio::ApplyResult& result,
                                  QString message,
                                  const QString& restorationFailure)
{
    if (result.streamRestorationFailed) {
        if (!message.isEmpty()) {
            message += " ";
        }
        message += restorationFailure;
    }
    return message;
}
}

PreferencesModel::PreferencesModel(QObject* parent)
    : QAbstractListModel(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

PreferencesModel::~PreferencesModel()
{
    cancel();
}

int PreferencesModel::rowCount(const QModelIndex& parent) const
{
    return parent.isValid() ? 0 : m_items.size();
}

QVariant PreferencesModel::data(const QModelIndex& index, int role) const
{
    if (!index.isValid() || index.row() >= m_items.size() || role != ItemRole) {
        return QVariant();
    }

    return QVariant::fromValue(qobject_cast<QObject*>(m_items.at(index.row())));
}

QHash<int, QByteArray> PreferencesModel::roleNames() const
{
    return { { ItemRole, "item" } };
}

QString PreferencesModel::currentPageId() const
{
    return m_currentPageId;
}

void PreferencesModel::load(const QString& currentPageId)
{
    m_context = iocContext();
    configuration()->startEditSettings();
    m_editing = true;

    beginResetModel();

    if (!currentPageId.isEmpty()) {
        setCurrentPageId(currentPageId);
    } else {
        const QString& lastOpenedPageId = configuration()->preferencesDialogLastOpenedPageId();
        if (lastOpenedPageId.isEmpty()) {
            setCurrentPageId("general");
        } else {
            setCurrentPageId(lastOpenedPageId);
        }
    }

    qDeleteAll(m_items);

    //! TODO AU4
    m_items = {
        makeItem("general", QT_TRANSLATE_NOOP("preferences", "General"), IconCode::Code::SETTINGS_COG,
                 "Preferences/GeneralPreferencesPage.qml"),

        makeItem("appearance", QT_TRANSLATE_NOOP("preferences", "Appearance"), IconCode::Code::BRUSH,
                 "Preferences/AppearancePreferencesPage.qml"),

        makeItem("audio-settings", QT_TRANSLATE_NOOP("preferences", "Audio settings"), IconCode::Code::AUDIO,
                 "Preferences/AudioPreferencesPage.qml"),

        makeItem("editing", QT_TRANSLATE_NOOP("preferences",
                                              "Audio editing"), IconCode::Code::IBEAM, "Preferences/EditPreferencesPage.qml"),

        makeItem("tracks", QT_TRANSLATE_NOOP("preferences", "Tracks"), IconCode::Code::WAVEFORM,
                 "Preferences/TracksPreferencesPage.qml"),

        makeItem("playback-recording", QT_TRANSLATE_NOOP("preferences",
                                                         "Playback/Recording"), IconCode::Code::MICROPHONE,
                 "Preferences/PlaybackPreferencesPage.qml"),

        makeItem("spectral-display", QT_TRANSLATE_NOOP("preferences",
                                                       "Spectral display"), IconCode::Code::SPECTROGRAM,
                 "Preferences/SpectrogramPreferencesPage.qml"),

        makeItem("music", QT_TRANSLATE_NOOP("preferences", "Music"), IconCode::Code::MUSIC_NOTES,
                 "Preferences/MusicPreferencesPage.qml"),

#ifdef AU_BUILD_CLOUD_AUDIOCOM
        makeItem("export", QT_TRANSLATE_NOOP("preferences", "Export"), IconCode::Code::SHARE_FILE,
                 "Preferences/ExportPreferencesPage.qml"),
#endif

        // makeItem("cloud", QT_TRANSLATE_NOOP("preferences", "Cloud"), IconCode::Code::CLOUD, ""),

        makeItem("shortcuts", QT_TRANSLATE_NOOP("preferences", "Shortcuts"), IconCode::Code::SHORTCUTS,
                 "Preferences/ShortcutsPreferencesPage.qml"),

        makeItem("plugin", QT_TRANSLATE_NOOP("preferences",
                                             "Plugins"), IconCode::Code::PLUGIN, "Preferences/PluginPreferencesPage.qml"),

        // makeItem("advanced", QT_TRANSLATE_NOOP("preferences", "Advanced options"), IconCode::Code::SETTINGS_COG, ""),
    };

    endResetModel();
}

void PreferencesModel::resetFactorySettings()
{
    static constexpr bool KEEP_DEFAULT_SETTINGS = true;
    QGuiApplication::setOverrideCursor(Qt::WaitCursor);
    QCoreApplication::processEvents();
    commandShortcutsRegister()->resetShortcuts();
    configuration()->revertToFactorySettings(KEEP_DEFAULT_SETTINGS);
    const auto result = audioDriverController()->reload(m_context);
    if (!result.succeeded() && interactive()) {
        const auto message = audioConfigurationMessage(
            result,
            audioConfigurationFailureMessage(result.status),
            muse::qtrc("preferences", "The previous audio state could not be restored."));
        interactive()->error(
            muse::qtrc("preferences", "Unable to reset audio settings")
            .toStdString(),
            message.toStdString());
    } else {
        const auto notice = audioConfigurationMessage(
            result,
            {},
            muse::qtrc(
                "preferences",
                "The audio stream could not be restored after resetting the audio settings."));
        if (!notice.isEmpty() && interactive()) {
            interactive()->warning(
                muse::qtrc("preferences", "Audio settings").toStdString(),
                notice.toStdString());
        }
    }
    configuration()->startEditSettings();
    QGuiApplication::restoreOverrideCursor();
}

void PreferencesModel::apply()
{
    if (!m_editing) {
        return;
    }

    configuration()->setPreferencesDialogLastOpenedPageId(m_currentPageId);
    configuration()->applySettings();
    m_editing = false;
}

void PreferencesModel::cancel()
{
    if (!m_editing) {
        return;
    }

    configuration()->rollbackSettings();
    audioDriverController()->reload(m_context);
    m_editing = false;
}

void PreferencesModel::selectRow(int row)
{
    if (row < 0 || row >= m_items.size()) {
        return;
    }

    setCurrentPageId(m_items.at(row)->id());
}

QVariantList PreferencesModel::availablePages() const
{
    QVariantList result;

    for (const PreferencePageItem* item : m_items) {
        QVariantMap page;
        page["id"] = item->id();
        page["path"] = item->path();
        result << page;
    }

    return result;
}

void PreferencesModel::setCurrentPageId(QString currentPageId)
{
    if (m_currentPageId == currentPageId) {
        return;
    }

    m_currentPageId = currentPageId;
    emit currentPageIdChanged(m_currentPageId);
}

PreferencePageItem* PreferencesModel::makeItem(const QString& id, const QString& title, muse::ui::IconCode::Code icon,
                                               const QString& path)
{
    PreferencePageItem* item = new PreferencePageItem(this);
    item->setId(id);
    item->setTitle(title);
    item->setIcon(icon);
    item->setPath(path);

    return item;
}
