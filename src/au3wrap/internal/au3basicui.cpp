/*
* Audacity: A Digital Audio Editor
*/

#include "framework/global/modularity/ioc.h"
#include "framework/global/runtime.h"
#include "framework/global/async/async.h"
#include "framework/interactive/iinteractive.h"
#include "framework/ui/imainwindow.h"

#include <QGuiApplication>

#include "au3-project/Project.h"
#include "context/iglobalcontext.h"
#include "project/iaudacityproject.h"

#include "genericprogressdialog.h"
#include "progressdialog.h"
#include "au3basicui.h"

#include "log.h"

namespace {
void logError(const ::TranslatableString& dlogTitle, const ::TranslatableString& message, const BasicUI::ErrorDialogOptions& options)
{
    LOGE() << dlogTitle.translated().toStdString();
    LOGE() << message.translated().toStdString();

    if (!options.log.empty()) {
        LOGE() << QString::fromStdWString(options.log);
    }
}

class HeadlessProgressDialog final : public BasicUI::ProgressDialog
{
public:
    BasicUI::ProgressResult Poll(unsigned long long, unsigned long long, const ::TranslatableString&) override
    {
        return BasicUI::ProgressResult::Success;
    }

    bool Cancelled() const override { return false; }
    void SetMessage(const ::TranslatableString&) override {}
    void SetDialogTitle(const ::TranslatableString&) override {}
    void Reinit() override {}
};

class HeadlessGenericProgressDialog final : public BasicUI::GenericProgressDialog
{
public:
    BasicUI::ProgressResult Pulse() override
    {
        // The macOS importer must stop waiting if the file is unavailable and the user cannot cancel.
        return BasicUI::ProgressResult::Stopped;
    }
};

class HeadlessBasicUI final : public Au3BasicUI
{
public:
    void DoShowErrorDialog(const BasicUI::WindowPlacement&, const ::TranslatableString& dlogTitle,
                           const ::TranslatableString& message, const ManualPageID&, const BasicUI::ErrorDialogOptions& options) override
    {
        logError(dlogTitle, message, options);
    }

    BasicUI::MessageBoxResult DoMessageBox(const ::TranslatableString& message, BasicUI::MessageBoxOptions) override
    {
        LOGI() << message.translated().toStdString();
        return BasicUI::MessageBoxResult::None;
    }

    std::unique_ptr<BasicUI::ProgressDialog> DoMakeProgress(const ::TranslatableString&, const ::TranslatableString&,
                                                            unsigned, const ::TranslatableString&) override
    {
        return std::make_unique<HeadlessProgressDialog>();
    }

    std::unique_ptr<BasicUI::GenericProgressDialog> DoMakeGenericProgress(const BasicUI::WindowPlacement&, const ::TranslatableString&,
                                                                          const ::TranslatableString&, int) override
    {
        return std::make_unique<HeadlessGenericProgressDialog>();
    }
};

// WindowPlacement subclass that carries a muse context.
// Created by WindowPlacementFactory when au3 code calls
// ProjectFramePlacement(&project).
class Au3WindowPlacement : public BasicUI::WindowPlacement, public kors::modularity::Contextable
{
public:
    Au3WindowPlacement(muse::modularity::ContextPtr ctx)
        : Contextable(std::move(ctx)) {}
};

class GuiBasicUI final : public Au3BasicUI
{
public:
    explicit GuiBasicUI(std::shared_ptr<muse::IApplication> app)
        : m_app(std::move(app)) {}

    void DoShowErrorDialog(const BasicUI::WindowPlacement& placement, const ::TranslatableString& dlogTitle,
                           const ::TranslatableString& message, const ManualPageID& helpPage,
                           const BasicUI::ErrorDialogOptions& options) override;
    BasicUI::MessageBoxResult DoMessageBox(
        const ::TranslatableString& message, BasicUI::MessageBoxOptions options) override;
    std::unique_ptr<BasicUI::ProgressDialog>
    DoMakeProgress(const ::TranslatableString& title, const ::TranslatableString& message, unsigned flags,
                   const ::TranslatableString& remainingLabelText) override;
    std::unique_ptr<BasicUI::GenericProgressDialog>
    DoMakeGenericProgress(const BasicUI::WindowPlacement& placement, const ::TranslatableString& title, const ::TranslatableString& message,
                          int style) override;

private:
    muse::modularity::ContextPtr contextFromPlacement(const BasicUI::WindowPlacement& placement) const;
    muse::modularity::ContextPtr contextFromPlacement(const BasicUI::WindowPlacement* placement) const;
    muse::modularity::ContextPtr activeContext() const;
    std::shared_ptr<muse::IInteractive> interactiveForContext(const muse::modularity::ContextPtr& ctx) const;

    std::shared_ptr<muse::IApplication> m_app;

    // Map AudacityProject to context for WindowPlacement
    WindowPlacementFactory::Scope m_windowPlacementFactory {
        [app = m_app](AudacityProject& project) -> std::unique_ptr<const BasicUI::WindowPlacement> {
            auto projectAddr = reinterpret_cast<uintptr_t>(&project);
            for (const auto& ctx : app->contexts()) {
                auto gc = muse::modularity::ioc(ctx)->resolve<au::context::IGlobalContext>("au3wrap");
                if (!gc) {
                    continue;
                }
                auto prj = gc->currentProject();
                if (prj && prj->au3ProjectPtr() == projectAddr) {
                    return std::make_unique<Au3WindowPlacement>(ctx);
                }
            }
            return std::make_unique<BasicUI::WindowPlacement>();
        }
    };
};
}

std::shared_ptr<Au3BasicUI> Au3BasicUI::create(const std::shared_ptr<muse::IApplication>& app)
{
    if (app->noGui()) {
        return std::make_shared<HeadlessBasicUI>();
    }
    return std::make_shared<GuiBasicUI>(app);
}

muse::modularity::ContextPtr GuiBasicUI::contextFromPlacement(const BasicUI::WindowPlacement& placement) const
{
    if (auto* p = dynamic_cast<const Au3WindowPlacement*>(&placement)) {
        return p->iocContext();
    }
    return nullptr;
}

muse::modularity::ContextPtr GuiBasicUI::contextFromPlacement(const BasicUI::WindowPlacement* placement) const
{
    if (!placement) {
        return nullptr;
    }
    return contextFromPlacement(*placement);
}

muse::modularity::ContextPtr GuiBasicUI::activeContext() const
{
    QWindow* focused = QGuiApplication::focusWindow();
    for (const auto& ctx : m_app->contexts()) {
        auto w = muse::modularity::ioc(ctx)->resolve<muse::ui::IMainWindow>("au3wrap");
        if (w && w->qWindow() == focused) {
            return ctx;
        }
    }

    auto ctxs = m_app->contexts();
    if (!ctxs.empty()) {
        return ctxs.front();
    }
    return nullptr;
}

std::shared_ptr<muse::IInteractive> GuiBasicUI::interactiveForContext(const muse::modularity::ContextPtr& ctx) const
{
    auto resolvedCtx = ctx ? ctx : activeContext();
    if (!resolvedCtx) {
        return nullptr;
    }
    return muse::modularity::ioc(resolvedCtx)->resolve<muse::IInteractive>("au3wrap");
}

void Au3BasicUI::DoCallAfter(const BasicUI::Action& action)
{
    muse::async::Async::call(this, action, muse::runtime::mainThreadId());
}

void Au3BasicUI::DoYield()
{
}

void GuiBasicUI::DoShowErrorDialog(const BasicUI::WindowPlacement& placement, const ::TranslatableString& dlogTitle,
                                   const ::TranslatableString& message, const ManualPageID& helpPage,
                                   const BasicUI::ErrorDialogOptions& options)
{
    Q_UNUSED(helpPage);
    logError(dlogTitle, message, options);

    auto inter = interactiveForContext(contextFromPlacement(placement));
    if (inter) {
        inter->error(dlogTitle.translated().toStdString(), message.translated().toStdString());
    }
}

BasicUI::MessageBoxResult GuiBasicUI::DoMessageBox(const ::TranslatableString& message, BasicUI::MessageBoxOptions options)
{
    LOGI() << message.translated().toStdString();

    auto inter = interactiveForContext(contextFromPlacement(options.parent));
    if (!inter) {
        return BasicUI::MessageBoxResult::None;
    }

    muse::IInteractive::ButtonDatas buttons;

    if (options.cancelButton) {
        buttons.push_back(inter->buttonData(muse::IInteractive::Button::Cancel));
    }

    switch (options.buttonStyle) {
    case BasicUI::Button::Default:
    case BasicUI::Button::Ok:
        buttons.push_back(inter->buttonData(muse::IInteractive::Button::Ok));
        break;
    case BasicUI::Button::YesNo:
        buttons.push_back(inter->buttonData(muse::IInteractive::Button::Yes));
        buttons.push_back(inter->buttonData(muse::IInteractive::Button::No));
    }

    const std::string defaultCaption = BasicUI::DefaultCaption().translated().toStdString();
    const std::string dialogTitle = options.caption.translated().toStdString() != defaultCaption
                                    ? options.caption.translated().toStdString()
                                    : defaultCaption;

    const std::string contentTitle = dialogTitle;
    const std::string body = message.translated().toStdString();

    muse::IInteractive::Result iret;

    switch (options.iconStyle) {
    case BasicUI::Icon::None:
        iret = inter->infoSync(contentTitle, body, buttons,
                               int(muse::IInteractive::Button::NoButton), {}, dialogTitle);
        break;
    case BasicUI::Icon::Information:
        iret = inter->infoSync(contentTitle, body, buttons,
                               int(muse::IInteractive::Button::NoButton),
                               { muse::IInteractive::Option::WithIcon }, dialogTitle);
        break;
    case BasicUI::Icon::Question:
        iret = inter->questionSync(contentTitle, body, buttons,
                                   int(muse::IInteractive::Button::NoButton), {}, dialogTitle);
        break;
    case BasicUI::Icon::Error:
        iret = inter->errorSync(contentTitle, body, buttons,
                                int(muse::IInteractive::Button::NoButton),
                                { muse::IInteractive::Option::WithIcon }, dialogTitle);
        break;
    case BasicUI::Icon::Warning:
        iret = inter->warningSync(contentTitle, body, buttons,
                                  int(muse::IInteractive::Button::NoButton),
                                  { muse::IInteractive::Option::WithIcon }, dialogTitle);
        break;
    default:
        iret = { static_cast<int>(muse::IInteractive::Button::NoButton) };
        break;
    }

    BasicUI::MessageBoxResult ret;

    switch (iret.standardButton()) {
    case muse::IInteractive::Button::Ok:
        ret = BasicUI::MessageBoxResult::Ok;
        break;
    case muse::IInteractive::Button::Cancel:
        ret = BasicUI::MessageBoxResult::Cancel;
        break;
    case muse::IInteractive::Button::Yes:
        ret = BasicUI::MessageBoxResult::Yes;
        break;
    case muse::IInteractive::Button::No:
        ret = BasicUI::MessageBoxResult::No;
        break;
    default:
        ret = BasicUI::MessageBoxResult::None;
        break;
    }

    return ret;
}

std::unique_ptr<BasicUI::ProgressDialog> GuiBasicUI::DoMakeProgress(const ::TranslatableString& title, const ::TranslatableString& message,
                                                                    unsigned int flags, const ::TranslatableString& remainingLabelText)
{
    Q_UNUSED(flags);
    Q_UNUSED(remainingLabelText);
    auto dialog = std::make_unique<au::au3::ProgressDialog>(activeContext());
    dialog->SetDialogTitle(title);
    dialog->SetMessage(message);
    return dialog;
}

std::unique_ptr<BasicUI::GenericProgressDialog> GuiBasicUI::DoMakeGenericProgress(const BasicUI::WindowPlacement& placement,
                                                                                  const ::TranslatableString& title,
                                                                                  const ::TranslatableString& message, int style)
{
    muse::modularity::ContextPtr ctx = contextFromPlacement(placement);
    if (!ctx) {
        ctx = activeContext();
    }

    return std::make_unique<au::au3::GenericProgressDialog>(ctx, title, message, style);
}

int Au3BasicUI::DoMultiDialog(const ::TranslatableString& message, const ::TranslatableString& title, const ::TranslatableStrings& buttons,
                              const ManualPageID& helpPage, const ::TranslatableString& boxMsg, bool log)
{
    Q_UNUSED(message);
    Q_UNUSED(buttons);
    Q_UNUSED(helpPage);
    Q_UNUSED(boxMsg);
    Q_UNUSED(log);
    Q_UNUSED(title);
    return -1;
}

bool Au3BasicUI::DoOpenInDefaultBrowser(const wxString& url)
{
    Q_UNUSED(url);
    return false;
}

std::unique_ptr<BasicUI::WindowPlacement> Au3BasicUI::DoFindFocus()
{
    return nullptr;
}

void Au3BasicUI::DoSetFocus(const BasicUI::WindowPlacement& focus)
{
    Q_UNUSED(focus);
}

bool Au3BasicUI::IsUsingRtlLayout() const
{
    return false;
}

bool Au3BasicUI::IsUiThread() const
{
    return false;
}
