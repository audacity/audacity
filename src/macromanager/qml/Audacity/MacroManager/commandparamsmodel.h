/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <QAbstractListModel>
#include <QVariantMap>
#include <QtQml/qqmlregistration.h>

#include "framework/global/modularity/ioc.h"
#include "framework/rcommand/icommandsregister.h"
#include "macromanager/imacroarguiregister.h"

namespace au::macromanager {
class CommandParamsModel : public QAbstractListModel, public muse::Contextable
{
    Q_OBJECT
    QML_ELEMENT;

    muse::GlobalInject<muse::rcommand::ICommandsRegister> commandsRegister;
    muse::ContextInject<IMacroArgUiRegister> argUiRegister = { this };

public:
    enum class ParamType {
        String,
        Integer,
        Float,
        Boolean,
        Array,
        Enum,
        Time,
        FilePath,
        Choice
    };
    Q_ENUM(ParamType)

    explicit CommandParamsModel(QObject* parent = nullptr);

    QVariant data(const QModelIndex& index, int role) const override;
    int rowCount(const QModelIndex& parent = QModelIndex()) const override;
    QHash<int, QByteArray> roleNames() const override;

    Q_INVOKABLE void load(const QString& command, const QVariantMap& params);
    Q_INVOKABLE void setValue(int row, const QVariant& value);
    Q_INVOKABLE void setIncluded(int row, bool included);
    Q_INVOKABLE QVariantMap params() const;

private:
    enum Roles {
        KeyRole = Qt::UserRole + 1,
        DescriptionRole,
        TypeRole,
        MinRole,
        MaxRole,
        ValueRole,
        OptionsRole,
        OptionalRole,
        IncludedRole,
        HalfWidthRole,
        DecimalsRole
    };

    struct Item {
        QString key;
        QString description;
        ParamType type = ParamType::String;
        QVariant min;
        QVariant max;
        QVariant value;
        QVariantList options;
        bool optional = false;
        bool included = true;
        bool halfWidth = false;
        int decimals = 0;
    };

    QList<Item> m_items;
};
}
