/*
* Audacity: A Digital Audio Editor
*/

#include <QCoreApplication>

#include "genericprogressdialog.h"

#include "log.h"

using namespace au::au3;

static const muse::Uri GENERIC_PROGRESS_URI("audacity://genericprogress");
static constexpr std::chrono::milliseconds OPEN_DELAY(500);

GenericProgressDialog::GenericProgressDialog(const muse::modularity::ContextPtr& ctx, const ::TranslatableString& title,
                                             const ::TranslatableString& message, int style)
    : muse::Contextable(ctx),
    m_title(title.translated().toStdString()),
    m_message(message.translated().toStdString()),
    m_style(style),
    m_startTime(std::chrono::steady_clock::now())
{
}

GenericProgressDialog::~GenericProgressDialog()
{
    if (m_opened) {
        m_closing = true;
        interactive()->close(m_query);
    }
}

void GenericProgressDialog::open()
{
    using namespace std::chrono;
    const int elapsedMs = duration_cast<milliseconds>(steady_clock::now() - m_startTime).count();

    m_query = muse::UriQuery(GENERIC_PROGRESS_URI);
    m_query.set("title", m_title);
    m_query.set("message", m_message);
    m_query.set("elapsedMs", elapsedMs);
    m_query.set("showElapsedTime", bool(m_style & BasicUI::ProgressShowElapsedTime));
    m_query.set("canAbort", bool(m_style & BasicUI::ProgressCanAbort));

    m_openRequested = true;
    muse::async::Promise<muse::Val> opening = interactive()->open(m_query);

    m_opened = interactive()->isOpened(m_query).val;
    if (!m_opened) {
        m_openFailed = true;
        LOGW() << "no progress dialog for: " << m_title;
        return;
    }

    opening.onResolve(this, [this](const muse::Val&) {
        onDialogClosed();
    });
    opening.onReject(this, [this](int, const std::string&) {
        onDialogClosed();
    });
}

void GenericProgressDialog::onDialogClosed()
{
    m_opened = false;

    if (!m_closing && (m_style & BasicUI::ProgressCanAbort)) {
        m_cancelled = true;
    }
}

BasicUI::ProgressResult GenericProgressDialog::Pulse()
{
    if (!m_openRequested && std::chrono::steady_clock::now() - m_startTime >= OPEN_DELAY) {
        open();
    }

    if (m_opened) {
        QCoreApplication::processEvents(QEventLoop::AllEvents);
    }

    if (m_cancelled) {
        return BasicUI::ProgressResult::Cancelled;
    }

    return m_openFailed ? BasicUI::ProgressResult::Stopped : BasicUI::ProgressResult::Success;
}
