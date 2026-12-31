/*
* Audacity: A Digital Audio Editor
*/

#include <memory>
#include <vector>

#include <gtest/gtest.h>

#include "global/tests/mocks/applicationstub.h"

#include "au3-project/Project.h"
#include "../internal/au3basicui.h"

namespace {
class HeadlessApplication final : public muse::ApplicationStub
{
public:
    std::vector<muse::modularity::ContextPtr> contexts() const override
    {
        ADD_FAILURE() << "The headless service requested window contexts.";
        return {};
    }
};

class GuiApplication final : public muse::ApplicationStub
{
public:
    bool noGui() const override { return false; }
};

TEST(Au3BasicUIFactoryTests, OnlyTheGuiServiceInstallsWindowPlacement)
{
    WindowPlacementFactory::Scope emptyFactory { nullptr };
    {
        auto ui = Au3BasicUI::create(std::make_shared<GuiApplication>());
        EXPECT_TRUE(WindowPlacementFactory::Get());
    }
    EXPECT_FALSE(WindowPlacementFactory::Get());

    auto ui = Au3BasicUI::create(std::make_shared<HeadlessApplication>());
    EXPECT_FALSE(WindowPlacementFactory::Get());
}

class Au3BasicUITests : public ::testing::Test
{
protected:
    std::shared_ptr<BasicUI::Services> m_ui = Au3BasicUI::create(std::make_shared<HeadlessApplication>());
};

TEST_F(Au3BasicUITests, HeadlessGenericProgressStopsWaiting)
{
    auto dialog = m_ui->DoMakeGenericProgress({}, {}, {}, BasicUI::ProgressAppModal);
    ASSERT_NE(dialog, nullptr);
    EXPECT_EQ(dialog->Pulse(), BasicUI::ProgressResult::Stopped);
    EXPECT_EQ(dialog->Pulse(), BasicUI::ProgressResult::Stopped);
}

TEST_F(Au3BasicUITests, HeadlessProgressAllowsTheCopyToContinue)
{
    auto dialog = m_ui->DoMakeProgress({}, {}, BasicUI::ProgressShowCancel, {});
    ASSERT_NE(dialog, nullptr);
    EXPECT_EQ(dialog->Poll(1, 2), BasicUI::ProgressResult::Success);
    EXPECT_EQ(dialog->Poll(2, 2), BasicUI::ProgressResult::Success);
    EXPECT_FALSE(dialog->Cancelled());
}

TEST_F(Au3BasicUITests, HeadlessMessagesDoNotSelectAButton)
{
    m_ui->DoShowErrorDialog({}, {}, {}, {}, {});
    EXPECT_EQ(m_ui->DoMessageBox({}, {}), BasicUI::MessageBoxResult::None);
}
}
