/*
* Audacity: A Digital Audio Editor
*/
#include "commandparamsmodel.h"

#include <algorithm>
#include <limits>
#include <ranges>
#include <variant>
#include <vector>

using namespace au::macromanager;
using namespace muse;
using namespace muse::rcommand;

namespace {
constexpr int DEFAULT_FLOAT_DECIMALS = 2;

template<class ... Ts>
struct Overloaded : Ts ... {
    using Ts::operator() ...;
};

CommandParamsModel::ParamType toParamType(DataType type)
{
    switch (type) {
    case DataType::Int:
    case DataType::Int64: return CommandParamsModel::ParamType::Integer;
    case DataType::Float:
    case DataType::Double: return CommandParamsModel::ParamType::Float;
    case DataType::Bool: return CommandParamsModel::ParamType::Boolean;
    case DataType::List: return CommandParamsModel::ParamType::Array;
    case DataType::Enum: return CommandParamsModel::ParamType::Enum;
    default: return CommandParamsModel::ParamType::String;
    }
}

CommandParamsModel::ParamType toParamType(const ArgWidget& widget)
{
    return std::visit(Overloaded {
            [](const TimeWidget&) { return CommandParamsModel::ParamType::Time; },
            [](const FileWidget&) { return CommandParamsModel::ParamType::FilePath; },
            [](const ChoiceWidget&) { return CommandParamsModel::ParamType::Choice; },
        }, widget);
}

QVariantList choiceOptions(const std::vector<Choice>& choices)
{
    QVariantList options;
    for (const Choice& choice : choices) {
        options << QVariantMap { { "text", choice.label.qTranslated() }, { "value", choice.value.toQVariant() } };
    }
    return options;
}

QVariant defaultValue(CommandParamsModel::ParamType type, const QVariant& min)
{
    switch (type) {
    case CommandParamsModel::ParamType::Integer: return min.isValid() ? min.toInt() : 0;
    case CommandParamsModel::ParamType::Float:
    case CommandParamsModel::ParamType::Time: return min.isValid() ? min.toDouble() : 0.0;
    case CommandParamsModel::ParamType::Boolean: return false;
    default: return QString();
    }
}

QVariant boundValue(const std::optional<Val>& val)
{
    return val ? val->toQVariant() : QVariant();
}

QVariant minBound(CommandParamsModel::ParamType type, const std::optional<Val>& min)
{
    if (min) {
        return min->toQVariant();
    }

    switch (type) {
    case CommandParamsModel::ParamType::Integer: return -std::numeric_limits<int>::max();
    case CommandParamsModel::ParamType::Float:
    case CommandParamsModel::ParamType::Time: return std::numeric_limits<double>::lowest();
    default: return QVariant();
    }
}

QVariant maxBound(CommandParamsModel::ParamType type, const std::optional<Val>& max)
{
    if (max) {
        return max->toQVariant();
    }

    switch (type) {
    case CommandParamsModel::ParamType::Integer: return std::numeric_limits<int>::max();
    case CommandParamsModel::ParamType::Float:
    case CommandParamsModel::ParamType::Time: return std::numeric_limits<double>::max();
    default: return QVariant();
    }
}

QVariant toParamValue(CommandParamsModel::ParamType type, const QVariant& value)
{
    switch (type) {
    case CommandParamsModel::ParamType::Integer: return value.toInt();
    case CommandParamsModel::ParamType::Float:
    case CommandParamsModel::ParamType::Time: return value.toDouble();
    case CommandParamsModel::ParamType::Boolean: return value.toBool();
    case CommandParamsModel::ParamType::Array: {
        QVariantList list;
        for (const QString& part : value.toString().split(',', Qt::SkipEmptyParts)) {
            list << part.trimmed();
        }
        return list;
    }
    case CommandParamsModel::ParamType::Choice: return value;
    default: return value.toString();
    }
}
}

CommandParamsModel::CommandParamsModel(QObject* parent)
    : QAbstractListModel(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

QVariant CommandParamsModel::data(const QModelIndex& index, int role) const
{
    if (!index.isValid() || index.row() >= rowCount()) {
        return QVariant();
    }

    const Item& item = m_items.at(index.row());

    switch (role) {
    case KeyRole: return item.key;
    case DescriptionRole: return item.description;
    case TypeRole: return static_cast<int>(item.type);
    case MinRole: return item.min;
    case MaxRole: return item.max;
    case ValueRole: return item.value;
    case OptionsRole: return item.options;
    case OptionalRole: return item.optional;
    case IncludedRole: return item.included;
    case HalfWidthRole: return item.halfWidth;
    case DecimalsRole: return item.decimals;
    default: return QVariant();
    }
}

int CommandParamsModel::rowCount(const QModelIndex&) const
{
    return m_items.size();
}

QHash<int, QByteArray> CommandParamsModel::roleNames() const
{
    static const QHash<int, QByteArray> roles {
        { KeyRole, "key" },
        { DescriptionRole, "description" },
        { TypeRole, "type" },
        { MinRole, "min" },
        { MaxRole, "max" },
        { ValueRole, "value" },
        { OptionsRole, "options" },
        { OptionalRole, "optional" },
        { IncludedRole, "included" },
        { HalfWidthRole, "halfWidth" },
        { DecimalsRole, "decimals" }
    };

    return roles;
}

void CommandParamsModel::load(const QString& command, const QVariantMap& params)
{
    const Command cmd(command.toStdString());
    const CommandInfo& info = commandsRegister()->commandInfo(cmd);

    std::vector<std::pair<std::string, Arg> > args(info.inputSchema.args.begin(), info.inputSchema.args.end());
    std::ranges::stable_sort(args, {}, [](const std::pair<std::string, Arg>& entry) {
        return entry.second.uiHints.order;
    });

    beginResetModel();

    m_items.clear();
    for (const auto& [key, arg] : args) {
        Item item;
        item.key = QString::fromStdString(key);
        item.description = arg.label.isEmpty() ? arg.description.qTranslated() : arg.label.qTranslated();

        const std::optional<ArgUi> ui = argUiRegister()->argUi(cmd, key);
        item.type = ui && ui->widget ? toParamType(*ui->widget) : toParamType(arg.dataType);
        item.halfWidth = ui && ui->width == ArgWidth::Half;
        if (item.type == ParamType::Float) {
            item.decimals = ui && ui->decimals ? *ui->decimals : DEFAULT_FLOAT_DECIMALS;
        }

        item.min = minBound(item.type, arg.min);
        item.max = maxBound(item.type, arg.max);
        const ChoiceWidget* choice = ui && ui->widget ? std::get_if<ChoiceWidget>(&*ui->widget) : nullptr;
        item.options = choice ? choiceOptions(choice->choices) : Val(arg.allowedValues.value_or(ValList())).toQVariant().toList();
        item.optional = arg.presence == Presence::Optional;
        item.included = !item.optional || params.contains(item.key);

        const QVariant stored = params.value(item.key);
        if (item.type == ParamType::Array) {
            item.value = stored.toStringList().join(", ");
        } else if (item.type == ParamType::Choice) {
            item.value = stored.isValid() ? stored : item.options.value(0).toMap().value("value");
        } else if (item.type == ParamType::Enum) {
            item.value = item.options.contains(stored) ? stored : item.options.value(0, QString());
        } else {
            item.value = stored.isValid() ? stored : defaultValue(item.type, boundValue(arg.min));
        }

        m_items.append(item);
    }

    endResetModel();
}

void CommandParamsModel::setValue(int row, const QVariant& value)
{
    if (row < 0 || row >= m_items.size()) {
        return;
    }

    m_items[row].value = value;

    const QModelIndex idx = index(row);
    emit dataChanged(idx, idx, { ValueRole });
}

void CommandParamsModel::setIncluded(int row, bool included)
{
    if (row < 0 || row >= m_items.size() || !m_items.at(row).optional) {
        return;
    }

    m_items[row].included = included;

    const QModelIndex idx = index(row);
    emit dataChanged(idx, idx, { IncludedRole });
}

QVariantMap CommandParamsModel::params() const
{
    QVariantMap params;
    for (const Item& item : m_items | std::views::filter(&Item::included)) {
        params[item.key] = toParamValue(item.type, item.value);
    }

    return params;
}
