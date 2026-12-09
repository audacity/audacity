/*
* Audacity: A Digital Audio Editor
*/
#include "macroscommandscontroller.h"

#include "context/shortcutscopes.h"

#include "../macromanagercommands.h"

using namespace au::macromanager;
using namespace muse;
using namespace muse::rcommand;

void MacrosCommandsController::init()
{
    repository()->macroListChanged().onNotify(this, [this]() {
        registerHandlers();
    });

    registerHandlers();
}

void MacrosCommandsController::registerHandlers()
{
    commandDispatcher()->unreg(this);

    for (const Macro& macro : repository()->macros()) {
        const Command command = makeMacroRunCommand(macro.name);
        commandDispatcher()->onRequest(this, command,
                                       ICommandDispatcher::CallBackParamsPromiseRet([this, name = macro.name](const Params&) {
            return runMacro(name);
        }));
        commandShortcutsRegister()->setCommandScope(command, au::context::PROJECT_PAGE_SHORTCUT_SCOPE);
    }

    commandShortcutsRegister()->reload();
}

async::Promise<Ret> MacrosCommandsController::runMacro(const std::string& name)
{
    const std::optional<Macro> macro = repository()->macro(name);
    if (!macro) {
        return async::make_promise<Ret>([](auto resolve) {
            return resolve(make_ret(Ret::Code::BadArgs, "macro not found"));
        });
    }

    return runner()->run(*macro);
}
