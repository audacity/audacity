/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <functional>
#include <optional>

#include <QAbstractListModel>
#include <QtQml/qqmlregistration.h>

#include "framework/global/async/asyncable.h"

#include "framework/global/modularity/ioc.h"
#include "framework/interactive/iinteractive.h"
#include "framework/rcommand/icommanddispatcher.h"
#include "framework/rcommand/icommandsregister.h"
#include "effects/effects_base/ieffectsprovider.h"
#include "macromanager/imacrorunner.h"
#include "macromanager/imacrosrepository.h"
#include "macromanager/imacrostephandlersregister.h"

#include "macromanager/macromanagertypes.h"
#include "commanddisplay.h"
#include "macroactions.h"
#include "runonfileslauncher.h"

namespace au::macromanager {
class MacroCommandsModel : public QAbstractListModel, public muse::Contextable, public muse::async::Asyncable
{
    Q_OBJECT
    QML_ELEMENT;

    Q_PROPERTY(QString name READ name NOTIFY nameChanged FINAL)
    Q_PROPERTY(bool isEmpty READ isEmpty NOTIFY isEmptyChanged FINAL)
    Q_PROPERTY(bool isRunning READ isRunning NOTIFY isRunningChanged FINAL)

    muse::GlobalInject<IMacrosRepository> repository;
    muse::GlobalInject<muse::rcommand::ICommandsRegister> commandsRegister;
    muse::GlobalInject<effects::IEffectsProvider> effectsProvider;

    muse::ContextInject<IMacroRunner> runner = { this };
    muse::ContextInject<IMacroStepHandlersRegister> stepHandlersRegister = { this };
    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher = { this };
    muse::ContextInject<muse::IInteractive> interactive = { this };

public:
    explicit MacroCommandsModel(QObject* parent = nullptr);

    QVariant data(const QModelIndex& index, int role) const override;
    int rowCount(const QModelIndex& parent = QModelIndex()) const override;
    QHash<int, QByteArray> roleNames() const override;

    QString name() const;
    bool isEmpty() const;
    bool isRunning() const;

    Q_INVOKABLE void load(const QString& macroId);
    Q_INVOKABLE bool save();
    Q_INVOKABLE void discardChanges();
    Q_INVOKABLE bool confirmClose();
    Q_INVOKABLE void add(const QString& code);
    Q_INVOKABLE void insert(int row, const QString& code);
    Q_INVOKABLE void addMacro(const QString& name);
    Q_INVOKABLE void insertMacro(int row, const QString& name);
    Q_INVOKABLE void move(int from, int to);
    Q_INVOKABLE void remove(int row);
    Q_INVOKABLE void removeAllSteps();
    Q_INVOKABLE void editParams(int row);
    Q_INVOKABLE void run();
    Q_INVOKABLE void runOnFiles();
    Q_INVOKABLE void rename();
    Q_INVOKABLE void exportMacro();
    Q_INVOKABLE void deleteMacro();

signals:
    void nameChanged();
    void isEmptyChanged();
    void isRunningChanged();
    void macroDeleted();

private:
    enum Roles {
        StepRole = Qt::UserRole + 1,
        CodeRole,
        TitleRole,
        SubtitleRole,
        HasParamsRole,
        IsMacroRole
    };

    using OnParams = std::function<void (const muse::rcommand::Params&)>;
    using OnData = std::function<void (const muse::Val&)>;

    bool isRowValid(int row) const;
    CommandDisplay displayOf(const muse::rcommand::Command& command) const;
    CommandDisplay displayOf(const CustomStep& step) const;
    QString subtitleOf(const CommandStep& step) const;
    bool hasParams(const muse::rcommand::Command& command) const;
    void notifyStepsChanged(int fromRow, int toRow);
    bool isModified() const;
    void onMacroRemoved(const std::string& name);
    void onMacroRenamed(const std::string& oldName, const std::string& newName);
    void setSteps(std::vector<MacroStep> steps);
    void insertStep(int row, const MacroStep& item);
    void setStepParams(int row, const muse::rcommand::Params& params);
    void setStepData(int row, const muse::Val& data);
    void requestParams(const muse::rcommand::Command& command, const muse::rcommand::Params& current, const OnParams& onParams);
    void requestEffectParams(const muse::rcommand::Command& command, const muse::rcommand::Params& current, const OnParams& onParams);
    void requestSchemaParams(const muse::rcommand::Command& command, const muse::rcommand::Params& current, const OnParams& onParams);
    void requestStepData(const IMacroStepHandler& handler, const muse::Val& current, const OnData& onData);

    std::optional<MacroId> m_macroId;
    Macro m_macro;
    MacroActions m_actions;
    RunOnFilesLauncher m_runOnFilesLauncher;
};
}
