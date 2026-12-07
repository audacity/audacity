/*
 * SPDX-License-Identifier: GPL-3.0-only
 * Audacity-CLA-applies
 *
 * Audacity
 * A Digital Audio Editor
 *
 * Copyright (C) 2024 Audacity Limited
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
#include "projectpropertiesmodel.h"

#include <QByteArray>
#include <QBuffer>
#include <QImage>
#include <QQuickItem>
#include <QQuickWindow>

#include "modularity/ioc.h"
#include "translation.h"
#include "log.h"

using namespace muse;
using namespace muse::modularity;
using namespace au::project;

ProjectPropertiesModel::ProjectPropertiesModel(QObject* parent)
    : QAbstractListModel(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

void ProjectPropertiesModel::init()
{
    globalContext()->currentProjectChanged().onNotify(this, [this]() {
        init();
    }, muse::async::Asyncable::Mode::SetReplace);

    thumbnailCreator()->captureThumbnailRequested().onNotify(this, [this]() {
        emit captureThumbnail();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_project = globalContext()->currentProject();

    load();
}

void ProjectPropertiesModel::grabThumbnail(QQuickItem* item)
{
    QImage image;
    QQuickWindow* window = item ? item->window() : nullptr;
    if (window) {
        const QImage frame = window->grabWindow();
        const qreal ratio = window->width() > 0 ? static_cast<qreal>(frame.width()) / window->width() : 1.0;
        const QRectF rect = item->mapRectToScene(QRectF(0.0, 0.0, item->width(), item->height()));
        image = frame.copy(QRectF(rect.topLeft() * ratio, rect.size() * ratio).toRect());
    }

    if (image.isNull()) {
        LOGE() << "grabThumbnail: no image";
        thumbnailCreator()->onThumbnailCreated({});
        return;
    }

    QByteArray bytes;
    QBuffer buffer(&bytes);
    buffer.open(QIODevice::WriteOnly);
    image.save(&buffer, "PNG");
    buffer.close();

    thumbnailCreator()->onThumbnailCreated(std::vector<uint8_t>(bytes.begin(), bytes.end()));
}

void ProjectPropertiesModel::load()
{
    beginResetModel();

    QVariantMap additionalProperties = m_projectMetaInfo.additionalTags;

    m_properties = {
        //! TODO AU4: add properties according to
        //! /au4/src/project/types/projectmeta.h
        // { WORK_TITLE_TAG, muse::qtrc("project", "Title"), m_projectMetaInfo.title, true },
        // { AUDIO_COM_URL_TAG, muse::qtrc("project", "Audio.com URL"), m_projectMetaInfo.audioComUrl, true }
    };

    for (const QString& propertyName : additionalProperties.keys()) {
        if (!isStandardTag(propertyName)) {
            m_properties.append({ "", propertyName, additionalProperties[propertyName].toString() });
        }
    }

    endResetModel();
}

QVariant ProjectPropertiesModel::data(const QModelIndex& index, int role) const
{
    if (!index.isValid() || index.row() >= rowCount()) {
        return QVariant();
    }

    const Property& property = m_properties[index.row()];

    switch (role) {
    case PropertyName:
        return property.name;
    case PropertyValue:
        return property.value;
    case IsStandardProperty:
        return property.isStandardProperty;
    case IsMultiLineEdit:
        return property.isMultiLineEdit;
    }

    return QVariant();
}

bool ProjectPropertiesModel::setData(const QModelIndex& index, const QVariant& value, int role)
{
    if (!index.isValid() || index.row() >= rowCount()) {
        return false;
    }

    Property& property = m_properties[index.row()];

    switch (role) {
    case PropertyName:
        if (!value.canConvert<QString>()) {
            return false;
        }
        property.name = value.toString();
        return true;
    case PropertyValue:
        if (!value.canConvert<QString>()) {
            return false;
        }
        property.value = value.toString();
        return true;
    default:
        return false;
    }
}

int ProjectPropertiesModel::rowCount(const QModelIndex&) const
{
    return m_properties.size();
}

QHash<int, QByteArray> ProjectPropertiesModel::roleNames() const
{
    static const QHash<int, QByteArray> roles {
        { PropertyName, "propertyName" },
        { PropertyValue, "propertyValue" },
        { IsStandardProperty, "isStandardProperty" },
        { IsMultiLineEdit, "isMultiLineEdit" }
    };

    return roles;
}

QString ProjectPropertiesModel::filePath() const
{
    return m_project->path().toQString();
}

QString ProjectPropertiesModel::version() const
{
    NOT_IMPLEMENTED;
    return QString();
}

QString ProjectPropertiesModel::revision() const
{
    NOT_IMPLEMENTED;
    return QString();
}

QString ProjectPropertiesModel::apiLevel() const
{
    NOT_IMPLEMENTED;
    return QString();
}

void ProjectPropertiesModel::newProperty()
{
    int destinationIndex = m_properties.size();
    beginInsertRows(QModelIndex(), destinationIndex, destinationIndex);

    Property property = { "", "", "" };
    m_properties.append(property);

    endInsertRows();

    emit propertyAdded(destinationIndex);
}

void ProjectPropertiesModel::deleteProperty(int index)
{
    if (index < 0 && index >= m_properties.size()) {
        return;
    }

    beginRemoveRows(QModelIndex(), index, index);

    m_properties.removeAt(index);

    endRemoveRows();
}

void ProjectPropertiesModel::saveProperties()
{
    NOT_IMPLEMENTED;
}

void ProjectPropertiesModel::openFileLocation()
{
    Ret ret = platformInteractive()->revealInFileBrowser(m_projectMetaInfo.filePath.toQString());

    if (!ret) {
        LOGE() << "Could not open folder: " << m_projectMetaInfo.filePath.toQString();
    }
}
