/*
* Audacity: A Digital Audio Editor
*/
#include "macrorunner.h"

#include <algorithm>
#include <chrono>
#include <iterator>

#include <QStringList>

#include "framework/global/translation.h"
#include "framework/global/io/path.h"
#include "framework/global/log.h"

#include "trackedit/trackeditcommands.h"

#include "macrooutputnames.h"

using namespace au::macromanager;
using namespace muse;
using namespace muse::rcommand;

namespace {
constexpr std::chrono::seconds COMPLETED_TOAST_TIMEOUT(5);

async::Promise<Ret> resolved(const Ret& ret)
{
    return async::make_promise<Ret>([ret](auto resolve) {
        return resolve(ret);
    });
}
}

Ret MacroRunner::validate(const Macro& macro) const
{
    const Ret references = repository()->validateReferences(macro);
    if (!references) {
        return references;
    }

    return validateStepsExist(macro);
}

async::Promise<Ret> MacroRunner::run(const Macro& macro)
{
    if (const Ret ready = begin(macro); !ready) {
        return resolved(ready);
    }

    const std::weak_ptr startProject = globalContext()->currentProject();
    const size_t startStateIndex = projectHistory()->currentStateIndex();

    return runSteps(macro.steps).then<Ret>(this, [this, macro, startProject, startStateIndex](const Ret& ret, auto resolve) {
        const auto project = globalContext()->currentProject();
        const bool sameProject = project && project == startProject.lock();

        projectHistory()->stopConsolidating();
        if (ret) {
            showCompleted(macro.name);
        } else if (sameProject) {
            undoToState(startStateIndex);
        }

        finish(macro, ret);
        return resolve(ret);
    });
}

async::Promise<Ret> MacroRunner::runOnFiles(const Macro& macro, const io::paths_t& files)
{
    if (const Ret ready = begin(macro); !ready) {
        return resolved(ready);
    }

    m_outputNames = uniqueOutputNames(files);

    return runFiles(macro, files).then<Ret>(this, [this, macro](const Ret& ret, auto resolve) {
        finish(macro, ret);
        return resolve(ret);
    });
}

void MacroRunner::abort()
{
    m_abortRequested = true;
}

bool MacroRunner::isRunning() const
{
    return m_running;
}

async::Notification MacroRunner::isRunningChanged() const
{
    return m_isRunningChanged;
}

size_t MacroRunner::currentFileIndex() const
{
    return m_fileResults.size();
}

std::optional<std::string> MacroRunner::currentFileName() const
{
    if (m_fileResults.size() >= m_outputNames.size()) {
        return std::nullopt;
    }

    return m_outputNames.at(m_fileResults.size());
}

std::vector<Ret> MacroRunner::fileResults() const
{
    return m_fileResults;
}

async::Notification MacroRunner::currentFileChanged() const
{
    return m_currentFileChanged;
}

Ret MacroRunner::begin(const Macro& macro)
{
    if (m_running) {
        return make_ret(Ret::Code::NotSupported, "a macro is already running");
    }

    if (!globalContext()->currentProject()) {
        return make_ret(Ret::Code::NotSupported, "no project is open");
    }

    const Ret valid = validate(macro);
    if (!valid) {
        showError(valid, macro.name);
        return valid;
    }

    m_outputNames.clear();
    m_fileResults.clear();
    m_appliedStepCount = 0;
    m_abortRequested = false;
    m_running = true;
    m_isRunningChanged.notify();

    return make_ok();
}

Ret MacroRunner::validateStepsExist(const Macro& macro) const
{
    std::vector<MissingStep> missing;
    collectMissingSteps(macro, missing);

    if (missing.empty()) {
        return make_ok();
    }

    QStringList lines;
    std::ranges::transform(missing, std::back_inserter(lines), [](const MissingStep& step) {
        return qtrc("macromanager", "Step %1 of “%2”: %3")
               .arg(step.stepNumber)
               .arg(QString::fromStdString(step.macroName), step.item);
    });

    const QString message = qtrc("macromanager", "The macro uses steps that do not exist:\n%1").arg(lines.join("\n"));
    return make_ret(Ret::Code::NotSupported, message.toStdString());
}

void MacroRunner::collectMissingSteps(const Macro& macro, std::vector<MissingStep>& missing) const
{
    const auto addMissing = [&missing](MissingStep step) {
        if (std::ranges::find(missing, step) == missing.end()) {
            missing.push_back(std::move(step));
        }
    };

    for (size_t index = 0; index < macro.steps.size(); ++index) {
        const MacroStep& item = macro.steps.at(index);

        if (const CommandStep* step = std::get_if<CommandStep>(&item)) {
            if (!commandsRegister()->commandInfo(step->command).isValid()) {
                addMissing({ macro.name, index + 1, QString::fromStdString(step->command.toString()) });
            }
            continue;
        }

        if (const CustomStep* custom = std::get_if<CustomStep>(&item)) {
            if (!stepHandlersRegister()->handler(custom->handlerId)) {
                addMissing({ macro.name, index + 1, QString::fromStdString(custom->handlerId) });
            }
            continue;
        }

        const std::string& name = std::get<MacroReference>(item).name;
        const std::optional<Macro> referenced = repository()->macro(name);
        if (!referenced) {
            const QString reference = qtrc("macromanager", "macro “%1”").arg(QString::fromStdString(name));
            addMissing({ macro.name, index + 1, reference });
            continue;
        }

        collectMissingSteps(*referenced, missing);
    }
}

void MacroRunner::finish(const Macro& macro, const Ret& ret)
{
    if (!ret) {
        showError(ret, macro.name);
    }

    m_outputNames.clear();
    m_running = false;
    m_isRunningChanged.notify();
}

async::Promise<Ret> MacroRunner::runFiles(const Macro& macro, const io::paths_t& files)
{
    async::Promise<Ret> chain = resolved(make_ok());

    for (const io::path_t& file : files) {
        chain = chain.then<Ret>(this, [this, macro, file](const Ret& previous, auto resolve) {
            if (!previous || m_abortRequested || !globalContext()->currentProject()) {
                return resolve(make_ret(Ret::Code::Cancel));
            }

            m_currentFileChanged.notify();

            runFile(macro, file).onResolve(this, [this, file, resolve](const Ret& ret) {
                if (!ret) {
                    LOGE() << "macro failed on file " << file << ": " << ret.toString();
                }

                m_fileResults.push_back(ret);
                (void)resolve(make_ok());
            });

            return async::Promise<Ret>::dummy_result();
        });
    }

    return chain;
}

async::Promise<Ret> MacroRunner::runFile(const Macro& macro, const io::path_t& file)
{
    const Ret importRet = globalContext()->currentProject()->import(file);
    async::Promise<Ret> stepsRun = importRet ? runSteps(macro.steps) : resolved(importRet);

    return stepsRun.then<Ret>(this, [this](const Ret& stepsRet, auto resolve) {
        resetProject().onResolve(this, [stepsRet, resolve](const Ret& resetRet) {
            (void)resolve(stepsRet ? resetRet : stepsRet);
        });

        return async::Promise<Ret>::dummy_result();
    });
}

async::Promise<Ret> MacroRunner::runSteps(const std::vector<MacroStep>& items)
{
    async::Promise<Ret> chain = resolved(make_ok());

    for (const MacroStep& item : items) {
        chain = chain.then<Ret>(this, [this, item](const Ret& previous, auto resolve) {
            if (!previous) {
                return resolve(previous);
            }

            if (m_abortRequested) {
                return resolve(make_ret(Ret::Code::Cancel));
            }

            projectHistory()->stopConsolidating();
            runItem(item).onResolve(this, [resolve](const Ret& ret) {
                (void)resolve(ret);
            });

            return async::Promise<Ret>::dummy_result();
        });
    }

    return chain;
}

async::Promise<Ret> MacroRunner::runItem(const MacroStep& item)
{
    if (const MacroReference* reference = std::get_if<MacroReference>(&item)) {
        return runMacro(*reference);
    }

    if (!globalContext()->currentProject() && !canRunWithoutProject(item)) {
        return resolved(make_ret(Ret::Code::NotSupported, trc("macromanager", "The remaining steps need an open project")));
    }

    async::Promise<Ret> applied = std::holds_alternative<CommandStep>(item)
                                  ? runCommand(std::get<CommandStep>(item))
                                  : runCustomStep(std::get<CustomStep>(item));

    return applied.then<Ret>(this, [this](const Ret& ret, auto resolve) {
        if (ret) {
            ++m_appliedStepCount;
        }

        return resolve(ret);
    });
}

bool MacroRunner::canRunWithoutProject(const MacroStep& item) const
{
    const CommandStep* step = std::get_if<CommandStep>(&item);
    return step && commandsState()->commandState(step->command).enabled();
}

async::Promise<Ret> MacroRunner::runCommand(const CommandStep& step)
{
    return commandDispatcher()->dispatch(step.command, step.params)
           .then<Ret>(this, [](const Response& response, auto resolve) {
        return resolve(response.ret);
    });
}

async::Promise<Ret> MacroRunner::runCustomStep(const CustomStep& step)
{
    const IMacroStepHandlerPtr handler = stepHandlersRegister()->handler(step.handlerId);
    if (!handler) {
        const QString name = QString::fromStdString(step.handlerId);
        return resolved(make_ret(Ret::Code::NotSupported,
                                 qtrc("macromanager", "The step type “%1” is not available").arg(name).toStdString()));
    }

    return handler->execute(step.data);
}

async::Promise<Ret> MacroRunner::runMacro(const MacroReference& reference)
{
    const std::optional<Macro> macro = repository()->macro(reference.name);
    if (!macro) {
        const QString name = QString::fromStdString(reference.name);
        return resolved(make_ret(Ret::Code::NotSupported, qtrc("macromanager", "Macro “%1” not found").arg(name).toStdString()));
    }

    return runSteps(macro->steps);
}

async::Promise<Ret> MacroRunner::resetProject()
{
    return commandDispatcher()->dispatch(trackedit::TRACKEDIT_SELECT_ALL_TRACKS_COMMAND)
           .then<Ret>(this, [this](const Response& selectResponse, auto resolve) {
        if (!selectResponse.ret) {
            return resolve(selectResponse.ret);
        }

        commandDispatcher()->dispatch(trackedit::TRACKEDIT_TRACK_DELETE_COMMAND)
        .onResolve(this, [this, resolve](const Response& deleteResponse) {
            clipboard()->clearTrackData();
            if (deleteResponse.ret) {
                projectHistory()->init();
            }
            (void)resolve(deleteResponse.ret);
        });

        return async::Promise<Ret>::dummy_result();
    });
}

void MacroRunner::undoToState(size_t stateIndex)
{
    projectHistory()->rollbackState();
    globalContext()->currentTrackeditProject()->reload();

    trackeditInteraction()->undoRedoToIndex(stateIndex);
}

void MacroRunner::showCompleted(const std::string& macroName)
{
    const QString name = QString::fromStdString(macroName);
    const QString title = qtrc("macromanager", "“%1” ran successfully").arg(name);
    const QString result = qtrc("macromanager", "%n step(s) applied to the project", nullptr, int(m_appliedStepCount));
    const std::string message = QString("\n%1\n%2\n\n").arg(title, result).toStdString();

    toastService()->showWithTimeout(trc("macromanager", "Macro completed"), message, COMPLETED_TOAST_TIMEOUT,
                                    ui::IconCode::Code::TICK);
}

void MacroRunner::showError(const Ret& ret, const std::string& macroName)
{
    if (Ret::Code(ret.code()) == Ret::Code::Cancel) {
        return;
    }

    LOGE() << "macro failed: " << ret.toString();

    interactive()->error(trc("macromanager", "The macro could not be completed"), ret.text(), {},
                         int(IInteractive::Button::NoButton), { IInteractive::Option::WithIcon }, macroName);
}
