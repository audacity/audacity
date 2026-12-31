/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include "framework/global/async/asyncable.h"
#include "framework/global/iapplication.h"

#include "au3-basic-ui/BasicUI.h"

class Au3BasicUI : public BasicUI::Services, public muse::async::Asyncable
{
public:
    static std::shared_ptr<Au3BasicUI> create(const std::shared_ptr<muse::IApplication>& app);

protected:
    void DoCallAfter(const BasicUI::Action& action) override;
    void DoYield() override;
    int DoMultiDialog(const ::TranslatableString& message, const ::TranslatableString& title, const ::TranslatableStrings& buttons,
                      const ManualPageID& helpPage, const ::TranslatableString& boxMsg, bool log) override;

    bool DoOpenInDefaultBrowser(const wxString& url) override;

    std::unique_ptr<BasicUI::WindowPlacement> DoFindFocus() override;
    void DoSetFocus(const BasicUI::WindowPlacement& focus) override;

    bool IsUsingRtlLayout() const override;

    bool IsUiThread() const override;
};
