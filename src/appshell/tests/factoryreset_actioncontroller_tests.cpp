/*
* Audacity: A Digital Audio Editor
*/
#include <vector>

#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include <QCoreApplication>

#include "global/tests/mocks/applicationmock.h"
#include "interactive/tests/mocks/interactivemock.h"
#include "rcommand/tests/mocks/commanddispatchermock.h"

#include "mocks/appshellconfigurationmock.h"
#include "project/tests/mocks/projectfilescontrollermock.h"

#include "../appshellcommands.h"
#include "../internal/applicationactioncontroller.h"

using ::testing::_;
using ::testing::Return;
using ::testing::NiceMock;
using ::testing::HasSubstr;
using ::testing::InSequence;

using namespace muse;
using namespace au::appshell;

namespace au::appshell {
class FactoryResetActionTests : public ::testing::Test
{
public:
    using CommandCB = muse::rcommand::ICommandDispatcher::CallBack;
    using ProjectController = NiceMock<au::project::ProjectFilesControllerMock>;
    using WarningPromise = muse::async::Promise<IInteractive::Result>;
    using QuestionPromise = muse::async::Promise<IInteractive::Result>;

    void SetUp() override
    {
        m_controller = new ApplicationActionController(m_activeContext);

        m_commandDispatcher = std::make_shared<NiceMock<muse::rcommand::CommandDispatcherMock> >();
        m_controller->commandDispatcher.set(m_commandDispatcher);

        ON_CALL(*m_commandDispatcher, onRequest(_, _, ::testing::Matcher<const CommandCB&>(_)))
        .WillByDefault([this](muse::rcommand::Commandable*, const muse::rcommand::Command& command,
                              const CommandCB& cb) {
            m_registeredCommands[command] = cb;
        });

        ON_CALL(*m_commandDispatcher, dispatch(_, _))
        .WillByDefault([this](const muse::rcommand::Request& request, bool) {
            auto it = m_registeredCommands.find(request.command);
            const muse::rcommand::Response response = it != m_registeredCommands.end()
                                                      ? it->second(request)
                                                      : muse::rcommand::make_response(request,
                                                                                      make_ret(Ret::Code::UnknownError));
            return muse::async::make_promise<muse::rcommand::Response>([response](auto resolve) {
                return resolve(response);
            });
        });

        m_interactive = std::make_shared<NiceMock<InteractiveMock> >();
        m_controller->interactive.set(m_interactive);

        ON_CALL(*m_interactive, buttonData(IInteractive::Button::Cancel))
        .WillByDefault(Return(IInteractive::ButtonData(IInteractive::Button::Cancel, "Cancel")));

        m_application = std::make_shared<NiceMock<ApplicationMock> >();
        m_controller->application.set(m_application);

        m_configuration = std::make_shared<NiceMock<AppShellConfigurationMock> >();
        m_controller->configuration.set(m_configuration);

        m_projectFilesController = registerProjectController(m_activeContext);
        ON_CALL(*m_application, contexts()).WillByDefault(Return(std::vector { m_activeContext }));

        setupWarningDialog();

        m_controller->init();
    }

    void TearDown() override
    {
        delete m_controller;
        modularity::removeIoC(m_activeContext);
        modularity::removeIoC(m_otherContext);
    }

    std::shared_ptr<ProjectController> registerProjectController(const modularity::ContextPtr& ctx)
    {
        auto controller = std::make_shared<ProjectController>();
        modularity::ioc(ctx)->registerExport<au::project::IProjectFilesController>("project", controller);
        return controller;
    }

    std::shared_ptr<ProjectController> addOtherWindow()
    {
        // The active window must close its project first, regardless of the context order.
        ON_CALL(*m_application, contexts()).WillByDefault(Return(std::vector { m_otherContext, m_activeContext }));
        return registerProjectController(m_otherContext);
    }

    void setupWarningDialog()
    {
        EXPECT_CALL(*m_interactive, warning(
                        HasSubstr("revert to factory settings"),
                        _, _,
                        static_cast<int>(IInteractive::Button::Cancel),
                        _, _))
        .WillOnce([this](const std::string&, const IInteractive::Text&,
                         const IInteractive::ButtonDatas&, int,
                         const IInteractive::Options&, const std::string&) -> WarningPromise {
            return WarningPromise([this](WarningPromise::Resolve resolve,
                                         WarningPromise::Reject) -> WarningPromise::Result {
                m_warningResolve = resolve;
                return WarningPromise::Result::unchecked();
            }, muse::async::PromiseType::AsyncByBody);
        });
    }

    void setupRestartDialog()
    {
        EXPECT_CALL(*m_interactive, question(
                        HasSubstr("restart Audacity"),
                        _, _, _, _, _))
        .WillOnce([this](const std::string&, const IInteractive::Text&,
                         const IInteractive::ButtonDatas&, int,
                         const IInteractive::Options&, const std::string&) -> QuestionPromise {
            return QuestionPromise([this](QuestionPromise::Resolve resolve,
                                          QuestionPromise::Reject) -> QuestionPromise::Result {
                m_questionResolve = resolve;
                return QuestionPromise::Result::unchecked();
            }, muse::async::PromiseType::AsyncByBody);
        });
    }

    void triggerRevertToFactory()
    {
        auto it = m_registeredCommands.find(APP_REVERT_FACTORY_COMMAND);
        ASSERT_NE(it, m_registeredCommands.end()) << "revert-factory command not registered";
        it->second(muse::rcommand::Request { 0, APP_REVERT_FACTORY_COMMAND, {} });
    }

    void confirmWarningDialog()
    {
        int btn = static_cast<int>(IInteractive::Button::Apply);
        IInteractive::Result result(btn);
        (void)m_warningResolve(result);
    }

    void cancelWarningDialog()
    {
        int btn = static_cast<int>(IInteractive::Button::Cancel);
        IInteractive::Result result(btn);
        (void)m_warningResolve(result);
    }

    void confirmRestartDialog()
    {
        int btn = static_cast<int>(IInteractive::Button::Apply);
        IInteractive::Result result(btn);
        (void)m_questionResolve(result);
    }

    void cancelRestartDialog()
    {
        int btn = static_cast<int>(IInteractive::Button::Cancel);
        IInteractive::Result result(btn);
        (void)m_questionResolve(result);
    }

protected:
    const modularity::ContextPtr m_activeContext = std::make_shared<modularity::Context>(101);
    const modularity::ContextPtr m_otherContext = std::make_shared<modularity::Context>(102);
    ApplicationActionController* m_controller = nullptr;

    std::shared_ptr<NiceMock<muse::rcommand::CommandDispatcherMock> > m_commandDispatcher;
    std::shared_ptr<NiceMock<InteractiveMock> > m_interactive;
    std::shared_ptr<NiceMock<ApplicationMock> > m_application;
    std::shared_ptr<NiceMock<AppShellConfigurationMock> > m_configuration;
    std::shared_ptr<ProjectController> m_projectFilesController;

    std::map<muse::rcommand::Command, CommandCB> m_registeredCommands;
    WarningPromise::Resolve m_warningResolve;
    QuestionPromise::Resolve m_questionResolve;
};

/**
 * @brief Cancel the warning dialog — nothing should happen.
 */
TEST_F(FactoryResetActionTests, CancelWarningDialog_DoesNothing)
{
    //! [THEN] No reset, no restart
    EXPECT_CALL(*m_configuration, revertToFactorySettings(_, _, _)).Times(0);
    EXPECT_CALL(*m_application, restart()).Times(0);

    //! [WHEN] User triggers factory reset and cancels the warning
    triggerRevertToFactory();
    cancelWarningDialog();
}

/**
 * @brief Confirm the warning — settings are reset immediately.
 */
TEST_F(FactoryResetActionTests, ConfirmWarning_ResetsSettings)
{
    //! [GIVEN] Restart dialog will appear
    setupRestartDialog();

    //! [THEN] Settings are reset with keepDefault=false
    EXPECT_CALL(*m_configuration, revertToFactorySettings(false, false, false))
    .Times(1);

    //! [WHEN] User confirms the warning
    triggerRevertToFactory();
    confirmWarningDialog();

    //! [WHEN] User cancels the restart dialog
    cancelRestartDialog();
}

/**
 * @brief Confirm warning, cancel restart dialog — reset done but no restart.
 */
TEST_F(FactoryResetActionTests, ConfirmWarning_CancelRestart_NoRestart)
{
    //! [GIVEN] Restart dialog will appear
    setupRestartDialog();

    //! [THEN] Settings are reset
    EXPECT_CALL(*m_configuration, revertToFactorySettings(false, false, false))
    .Times(1);

    //! [THEN] No restart, no project close
    EXPECT_CALL(*m_projectFilesController, closeOpenedProject(_)).Times(0);
    EXPECT_CALL(*m_application, restart()).Times(0);

    //! [WHEN] User confirms warning, cancels restart
    triggerRevertToFactory();
    confirmWarningDialog();
    cancelRestartDialog();
    QCoreApplication::processEvents();
}

/**
 * @brief Confirm both dialogs, single window — restart via application()->restart().
 */
TEST_F(FactoryResetActionTests, ConfirmRestart_SingleWindow_Restarts)
{
    //! [GIVEN] Restart dialog will appear
    setupRestartDialog();

    //! [GIVEN] Single window, project closes successfully
    EXPECT_CALL(*m_projectFilesController, closeOpenedProject(false))
    .WillOnce(Return(true));

    //! [THEN] Settings are reset and app restarts
    EXPECT_CALL(*m_configuration, revertToFactorySettings(false, false, false))
    .Times(1);

    EXPECT_CALL(*m_application, restart())
    .Times(1);

    //! [WHEN] User confirms both dialogs
    triggerRevertToFactory();
    confirmWarningDialog();
    confirmRestartDialog();
    QCoreApplication::processEvents();
}

/**
 * @brief Audacity waits for the restart dialog to close before it closes either project.
 */
TEST_F(FactoryResetActionTests, ConfirmRestart_ClosesBothProjectsAfterDialogCallbackReturns)
{
    //! [GIVEN] Restart dialog will appear
    setupRestartDialog();

    //! [GIVEN] Two project windows are open
    auto otherController = addOtherWindow();
    ::testing::MockFunction<void()> dialogCallbackReturned;

    //! [THEN] Settings are reset
    InSequence order;
    EXPECT_CALL(*m_configuration, revertToFactorySettings(false, false, false));
    EXPECT_CALL(dialogCallbackReturned, Call());

    //! [THEN] Audacity closes the active project first and restarts after both projects close
    EXPECT_CALL(*m_projectFilesController, closeOpenedProject(false)).WillOnce(Return(true));
    EXPECT_CALL(*otherController, closeOpenedProject(false)).WillOnce(Return(true));
    EXPECT_CALL(*m_application, restart());

    //! [WHEN] User confirms both dialogs
    triggerRevertToFactory();
    confirmWarningDialog();
    confirmRestartDialog();
    dialogCallbackReturned.Call();
    QCoreApplication::processEvents();
}

/**
 * @brief The user cancels when Audacity asks to close the second project.
 */
TEST_F(FactoryResetActionTests, ConfirmRestart_OtherProjectCloseRejected_NoRestart)
{
    //! [GIVEN] Two project windows are open
    setupRestartDialog();
    auto otherController = addOtherWindow();

    //! [THEN] No restart occurs
    EXPECT_CALL(*m_application, restart()).Times(0);

    //! [THEN] The active project closes and the other project stays open
    InSequence order;
    EXPECT_CALL(*m_projectFilesController, closeOpenedProject(false)).WillOnce(Return(true));
    EXPECT_CALL(*otherController, closeOpenedProject(false)).WillOnce(Return(false));

    //! [WHEN] User confirms both dialogs
    triggerRevertToFactory();
    confirmWarningDialog();
    confirmRestartDialog();
    QCoreApplication::processEvents();
}

/**
 * @brief Confirm both dialogs, but user rejects project close — no restart.
 */
TEST_F(FactoryResetActionTests, ConfirmRestart_ProjectCloseRejected_NoRestart)
{
    //! [GIVEN] Restart dialog will appear
    setupRestartDialog();
    auto otherController = addOtherWindow();

    //! [GIVEN] Project close is rejected by user
    EXPECT_CALL(*m_projectFilesController, closeOpenedProject(false))
    .WillOnce(Return(false));

    //! [THEN] Settings are still reset (happens before restart attempt)
    EXPECT_CALL(*m_configuration, revertToFactorySettings(false, false, false))
    .Times(1);

    //! [THEN] Audacity does not restart or ask to close the other project
    EXPECT_CALL(*m_application, restart()).Times(0);
    EXPECT_CALL(*otherController, closeOpenedProject(_)).Times(0);

    //! [WHEN] User confirms both dialogs
    triggerRevertToFactory();
    confirmWarningDialog();
    confirmRestartDialog();
    QCoreApplication::processEvents();
}
}
