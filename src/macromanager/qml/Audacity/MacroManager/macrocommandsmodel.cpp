/*
* Audacity: A Digital Audio Editor
*/
#include "macrocommandsmodel.h"

#include <algorithm>

#include "framework/global/stringutils.h"

#include "effects/effects_base/effectscommands.h"

#include "macromanager/macroserialization.h"

using namespace au::macromanager;
using namespace muse;
using namespace muse::rcommand;

namespace {
const Uri COMMAND_PARAMS_URI("audacity://macromanager/commandparams");
const std::string EFFECT_APPLY_PATH_PREFIX("effects/apply/");
const std::string EFFECT_CONFIGURE_PATH_PREFIX("effects/configure/");

bool isEffectApplyCommand(const Command& command)
{
    return strings::startsWith(command.path(), EFFECT_APPLY_PATH_PREFIX);
}

Command effectConfigureCommand(const Command& applyCommand)
{
    const std::string encodedId = applyCommand.path().substr(EFFECT_APPLY_PATH_PREFIX.size());
    return Command(std::string(COMMAND_SCHEME) + "://" + EFFECT_CONFIGURE_PATH_PREFIX + encodedId);
}
}

MacroCommandsModel::MacroCommandsModel(QObject* parent)
    : QAbstractListModel(parent), muse::Contextable(muse::iocCtxForQmlObject(this)), m_actions(this), m_runOnFilesLauncher(this)
{
}

QVariant MacroCommandsModel::data(const QModelIndex& index, int role) const
{
    if (!index.isValid() || !isRowValid(index.row())) {
        return QVariant();
    }

    const MacroStep& item = m_macro.steps.at(index.row());

    if (const CustomStep* custom = std::get_if<CustomStep>(&item)) {
        const IMacroStepHandlerPtr handler = stepHandlersRegister()->handler(custom->handlerId);

        switch (role) {
        case StepRole: return index.row() + 1;
        case CodeRole: return QString::fromStdString(custom->handlerId);
        case TitleRole: return displayOf(*custom).title;
        case SubtitleRole: return displayOf(*custom).subtitle;
        case HasParamsRole: return handler && handler->editUri().has_value();
        case IsMacroRole: return false;
        default: return QVariant();
        }
    }

    const CommandStep* step = std::get_if<CommandStep>(&item);
    const QString macroName = step ? QString() : QString::fromStdString(std::get<MacroReference>(item).name);

    switch (role) {
    case StepRole: return index.row() + 1;
    case CodeRole: return step ? QString::fromStdString(step->command.toString()) : macroName;
    case TitleRole: return step ? displayOf(step->command).title : macroName;
    case SubtitleRole: return step ? subtitleOf(*step) : QString();
    case HasParamsRole: return step && hasParams(step->command);
    case IsMacroRole: return !step;
    default: return QVariant();
    }
}

int MacroCommandsModel::rowCount(const QModelIndex&) const
{
    return static_cast<int>(m_macro.steps.size());
}

QHash<int, QByteArray> MacroCommandsModel::roleNames() const
{
    static const QHash<int, QByteArray> roles {
        { StepRole, "step" },
        { CodeRole, "code" },
        { TitleRole, "title" },
        { SubtitleRole, "subtitle" },
        { HasParamsRole, "hasParams" },
        { IsMacroRole, "isMacro" }
    };

    return roles;
}

QString MacroCommandsModel::name() const
{
    return QString::fromStdString(m_macro.name);
}

bool MacroCommandsModel::isEmpty() const
{
    return m_macro.steps.empty();
}

bool MacroCommandsModel::isRunning() const
{
    return runner()->isRunning();
}

void MacroCommandsModel::load(const QString& macroId)
{
    m_macroId = MacroId(macroId.toStdString());

    const std::optional<Macro> macro = repository()->macro(*m_macroId);
    if (!macro) {
        emit macroDeleted();
        return;
    }

    beginResetModel();
    m_macro = *macro;
    endResetModel();

    emit nameChanged();
    emit isEmptyChanged();

    runner()->isRunningChanged().onNotify(this, [this]() {
        emit isRunningChanged();
    });

    repository()->macroRemoved().onReceive(this, [this](const std::string& name) {
        onMacroRemoved(name);
    });

    repository()->macroRenamed().onReceive(this, [this](const std::string& oldName, const std::string& newName) {
        onMacroRenamed(oldName, newName);
    });
}

bool MacroCommandsModel::save()
{
    if (!isModified()) {
        return true;
    }

    const Ret ret = repository()->save(m_macro);
    if (!ret) {
        interactive()->error(trc("macromanager", "The macro could not be saved"), ret.text());
        return false;
    }

    return true;
}

void MacroCommandsModel::discardChanges()
{
    if (const std::optional<Macro> saved = repository()->macro(*m_macroId)) {
        setSteps(saved->steps);
    }
}

bool MacroCommandsModel::confirmClose()
{
    if (!isModified()) {
        return true;
    }

    const std::string title = qtrc("macromanager", "Do you want to save changes to the macro “%1” before closing?")
                              .arg(name()).toStdString();
    const std::string body = trc("macromanager", "Your changes will be lost if you don’t save them.");

    const IInteractive::Result result = interactive()->warningSync(title, body, interactive()->buttonDataList({
        IInteractive::Button::DontSave,
        IInteractive::Button::Cancel,
        IInteractive::Button::Save
    }), int(IInteractive::Button::Save), { IInteractive::Option::WithIcon },
                                                                   trc("macromanager", "Unsaved changes"));

    if (result.isButton(IInteractive::Button::Save)) {
        return save();
    }

    return result.isButton(IInteractive::Button::DontSave);
}

void MacroCommandsModel::add(const QString& code)
{
    insert(rowCount(), code);
}

void MacroCommandsModel::insert(int row, const QString& code)
{
    if (const IMacroStepHandlerPtr handler = stepHandlersRegister()->handler(code.toStdString())) {
        const std::string handlerId = handler->id();
        if (!handler->editUri()) {
            insertStep(row, CustomStep { handlerId, handler->defaultData() });
            return;
        }

        requestStepData(*handler, handler->defaultData(), [this, row, handlerId](const Val& data) {
            insertStep(row, CustomStep { handlerId, data });
        });
        return;
    }

    const Command command(code.toStdString());
    if (!command.isValid()) {
        return;
    }

    if (!hasParams(command)) {
        insertStep(row, CommandStep { command, {} });
        return;
    }

    requestParams(command, {}, [this, row, command](const Params& params) {
        insertStep(row, CommandStep { command, params });
    });
}

void MacroCommandsModel::addMacro(const QString& name)
{
    insertMacro(rowCount(), name);
}

void MacroCommandsModel::insertMacro(int row, const QString& name)
{
    if (name.isEmpty()) {
        return;
    }

    insertStep(row, MacroReference { name.toStdString() });
}

void MacroCommandsModel::move(int from, int to)
{
    to = std::clamp(to, 0, rowCount() - 1);

    if (!isRowValid(from) || from == to) {
        return;
    }

    beginMoveRows(QModelIndex(), from, from, QModelIndex(), to > from ? to + 1 : to);
    MacroStep item = std::move(m_macro.steps.at(from));
    m_macro.steps.erase(m_macro.steps.begin() + from);
    m_macro.steps.insert(m_macro.steps.begin() + to, std::move(item));
    endMoveRows();

    notifyStepsChanged(std::min(from, to), std::max(from, to));
}

void MacroCommandsModel::remove(int row)
{
    if (!isRowValid(row)) {
        return;
    }

    beginRemoveRows(QModelIndex(), row, row);
    m_macro.steps.erase(m_macro.steps.begin() + row);
    endRemoveRows();

    notifyStepsChanged(row, rowCount() - 1);
    emit isEmptyChanged();
}

void MacroCommandsModel::editParams(int row)
{
    if (!isRowValid(row)) {
        return;
    }

    if (const CustomStep* custom = std::get_if<CustomStep>(&m_macro.steps.at(row))) {
        if (const IMacroStepHandlerPtr handler = stepHandlersRegister()->handler(custom->handlerId)) {
            requestStepData(*handler, custom->data, [this, row](const Val& data) {
                setStepData(row, data);
            });
        }
        return;
    }

    const CommandStep* step = std::get_if<CommandStep>(&m_macro.steps.at(row));
    if (!step) {
        return;
    }

    requestParams(step->command, step->params, [this, row](const Params& params) {
        setStepParams(row, params);
    });
}

void MacroCommandsModel::run()
{
    runner()->run(m_macro);
}

void MacroCommandsModel::runOnFiles()
{
    m_runOnFilesLauncher.launch(m_macro);
}

void MacroCommandsModel::removeAllSteps()
{
    if (m_macro.steps.empty()) {
        return;
    }

    beginResetModel();
    m_macro.steps.clear();
    endResetModel();

    emit isEmptyChanged();
}

void MacroCommandsModel::rename()
{
    m_actions.rename(m_macro.name);
}

void MacroCommandsModel::exportMacro()
{
    m_actions.exportMacro(m_macro);
}

void MacroCommandsModel::deleteMacro()
{
    m_actions.remove(m_macro.name);
}

bool MacroCommandsModel::isRowValid(int row) const
{
    return row >= 0 && row < rowCount();
}

CommandDisplay MacroCommandsModel::displayOf(const Command& command) const
{
    const CommandInfo& info = commandsRegister()->commandInfo(command);
    if (!info.isValid()) {
        return { QString::fromStdString(command.toString()), QString() };
    }

    return commandDisplay(info, *effectsProvider());
}

CommandDisplay MacroCommandsModel::displayOf(const CustomStep& step) const
{
    const IMacroStepHandlerPtr handler = stepHandlersRegister()->handler(step.handlerId);
    if (!handler) {
        return { QString::fromStdString(step.handlerId), QString() };
    }

    return { handler->title().qTranslated(), handler->summary(step.data).toQString() };
}

QString MacroCommandsModel::subtitleOf(const CommandStep& step) const
{
    if (step.params.empty() || isEffectApplyCommand(step.command)) {
        return displayOf(step.command).subtitle;
    }

    return paramsSummary(commandsRegister()->commandInfo(step.command).inputSchema, step.params);
}

bool MacroCommandsModel::hasParams(const Command& command) const
{
    if (isEffectApplyCommand(command)) {
        return effectsProvider()->meta(effects::effectIdFromCommand(command)).isInteractive.value_or(true);
    }

    return !commandsRegister()->commandInfo(command).inputSchema.args.empty();
}

void MacroCommandsModel::notifyStepsChanged(int fromRow, int toRow)
{
    if (fromRow > toRow || !isRowValid(fromRow) || !isRowValid(toRow)) {
        return;
    }

    emit dataChanged(index(fromRow), index(toRow), { StepRole });
}

bool MacroCommandsModel::isModified() const
{
    const std::optional<Macro> saved = repository()->macro(*m_macroId);
    const auto stepsJson = [](const Macro& macro) {
        return JsonDocument(toJson(macro).value("steps").toArray()).toJson(JsonDocument::Format::Compact);
    };

    return saved && stepsJson(*saved) != stepsJson(m_macro);
}

void MacroCommandsModel::onMacroRemoved(const std::string& name)
{
    if (name == m_macro.name) {
        emit macroDeleted();
        return;
    }

    std::vector<MacroStep> steps = m_macro.steps;
    std::erase_if(steps, [&name](const MacroStep& step) {
        const MacroReference* reference = std::get_if<MacroReference>(&step);
        return reference && reference->name == name;
    });

    setSteps(std::move(steps));
}

void MacroCommandsModel::onMacroRenamed(const std::string& oldName, const std::string& newName)
{
    if (oldName == m_macro.name) {
        m_macro.name = newName;
        emit nameChanged();
        return;
    }

    std::vector<MacroStep> steps = m_macro.steps;
    for (MacroStep& step : steps) {
        MacroReference* reference = std::get_if<MacroReference>(&step);
        if (reference && reference->name == oldName) {
            reference->name = newName;
        }
    }

    setSteps(std::move(steps));
}

void MacroCommandsModel::setSteps(std::vector<MacroStep> steps)
{
    if (steps.size() == m_macro.steps.size()) {
        m_macro.steps = std::move(steps);
        if (rowCount() > 0) {
            emit dataChanged(index(0), index(rowCount() - 1));
        }
        return;
    }

    beginResetModel();
    m_macro.steps = std::move(steps);
    endResetModel();
    emit isEmptyChanged();
}

void MacroCommandsModel::insertStep(int row, const MacroStep& item)
{
    row = std::clamp(row, 0, rowCount());

    beginInsertRows(QModelIndex(), row, row);
    m_macro.steps.insert(m_macro.steps.begin() + row, item);
    endInsertRows();

    notifyStepsChanged(row + 1, rowCount() - 1);
    emit isEmptyChanged();
}

void MacroCommandsModel::setStepParams(int row, const Params& params)
{
    if (!isRowValid(row)) {
        return;
    }

    CommandStep* step = std::get_if<CommandStep>(&m_macro.steps[row]);
    if (!step) {
        return;
    }

    step->params = params;
    emit dataChanged(index(row), index(row), { SubtitleRole });
}

void MacroCommandsModel::setStepData(int row, const Val& data)
{
    if (!isRowValid(row)) {
        return;
    }

    CustomStep* custom = std::get_if<CustomStep>(&m_macro.steps[row]);
    if (!custom) {
        return;
    }

    custom->data = data;
    emit dataChanged(index(row), index(row), { SubtitleRole });
}

void MacroCommandsModel::requestParams(const Command& command, const Params& current, const OnParams& onParams)
{
    if (isEffectApplyCommand(command)) {
        requestEffectParams(command, current, onParams);
    } else {
        requestSchemaParams(command, current, onParams);
    }
}

void MacroCommandsModel::requestEffectParams(const Command& command, const Params& current, const OnParams& onParams)
{
    commandDispatcher()->dispatch(effectConfigureCommand(command), current)
    .onResolve(this, [onParams](const Response& response) {
        if (!response.ret) {
            return;
        }

        onParams(response.result);
    });
}

void MacroCommandsModel::requestSchemaParams(const Command& command, const Params& current, const OnParams& onParams)
{
    UriQuery uri(COMMAND_PARAMS_URI);
    uri.addParam("title", Val(displayOf(command).title));
    uri.addParam("command", Val(command.toString()));
    uri.addParam("params", Val(ValMap(current)));

    interactive()->open(uri).onResolve(this, [onParams](const Val& result) {
        Params params;
        for (const auto& [key, val] : result.toMap()) {
            params[key] = val;
        }

        onParams(params);
    });
}

void MacroCommandsModel::requestStepData(const IMacroStepHandler& handler, const Val& current, const OnData& onData)
{
    UriQuery uri = *handler.editUri();
    uri.addParam("stepData", current);

    interactive()->open(uri).onResolve(this, [onData](const Val& result) {
        onData(result);
    });
}
