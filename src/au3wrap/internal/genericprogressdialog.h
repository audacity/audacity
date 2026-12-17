/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include <chrono>
#include <string>

#include "au3-basic-ui/BasicUI.h"

#include "framework/global/modularity/ioc.h"
#include "framework/global/async/asyncable.h"
#include "framework/interactive/iinteractive.h"

namespace au::au3 {
class GenericProgressDialog : public BasicUI::GenericProgressDialog, public muse::async::Asyncable, public muse::Contextable
{
    muse::ContextInject<muse::IInteractive> interactive { this };

public:
    GenericProgressDialog(const muse::modularity::ContextPtr& ctx, const ::TranslatableString& title, const ::TranslatableString& message,
                          int style);
    ~GenericProgressDialog() override;

    BasicUI::ProgressResult Pulse() override;

private:
    void open();
    void onDialogClosed();

    const std::string m_title;
    const std::string m_message;
    const int m_style = 0;
    const std::chrono::steady_clock::time_point m_startTime;

    muse::UriQuery m_query;
    bool m_openRequested = false;
    bool m_openFailed = false;
    bool m_opened = false;
    bool m_closing = false;
    bool m_cancelled = false;
};
}
