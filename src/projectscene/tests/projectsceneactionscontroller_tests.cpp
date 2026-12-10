/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include <map>

#include "testing/testcontext.h"

#include "rcommand/tests/mocks/commanddispatchermock.h"
#include "context/tests/mocks/globalcontextmock.h"
#include "project/tests/mocks/audacityprojectmock.h"

#include "projectscene/projectscenecommands.h"
#include "projectscene/internal/projectsceneactionscontroller.h"
#include "projectscene/internal/projectviewstate.h"

using namespace ::testing;
using namespace muse::rcommand;

namespace au::projectscene {
class ProjectSceneActionsControllerTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_ctx = testutils::makeTestContext();

        m_dispatcher = std::make_shared<NiceMock<CommandDispatcherMock> >();
        ON_CALL(*m_dispatcher, onRequest(_, _, Matcher<const ICommandDispatcher::CallBack&>(_)))
        .WillByDefault([this](Commandable*, const Command& command, const ICommandDispatcher::CallBack& callback) {
            m_handlers[command] = callback;
        });

        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_project = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        m_viewState = std::make_shared<ProjectViewState>(muse::modularity::globalCtx());

        ON_CALL(*m_globalContext, currentProject()).WillByDefault(Return(m_project));
        ON_CALL(*m_project, viewState()).WillByDefault(Return(m_viewState));

        muse::modularity::ioc(m_ctx)->registerExport<ICommandDispatcher>("utests", m_dispatcher);
        muse::modularity::ioc(m_ctx)->registerExport<context::IGlobalContext>("utests", m_globalContext);

        m_controller = std::make_unique<ProjectSceneActionsController>(m_ctx);
        m_controller->init();
    }

    void TearDown() override
    {
        m_controller.reset();
        muse::modularity::ioc(m_ctx)->unregister<context::IGlobalContext>("utests");
        muse::modularity::ioc(m_ctx)->unregister<ICommandDispatcher>("utests");
    }

    Response request(const Command& command)
    {
        const auto it = m_handlers.find(command);
        EXPECT_NE(it, m_handlers.end());
        if (it == m_handlers.end()) {
            return {};
        }
        return it->second(Request { 0, command, {} });
    }

    muse::modularity::ContextPtr m_ctx;
    std::shared_ptr<NiceMock<CommandDispatcherMock> > m_dispatcher;
    std::shared_ptr<NiceMock<context::GlobalContextMock> > m_globalContext;
    std::shared_ptr<NiceMock<project::AudacityProjectMock> > m_project;
    std::shared_ptr<ProjectViewState> m_viewState;
    std::unique_ptr<ProjectSceneActionsController> m_controller;
    std::map<Command, ICommandDispatcher::CallBack> m_handlers;
};

TEST_F(ProjectSceneActionsControllerTests, SnapCommandTogglesSnapping)
{
    m_viewState->setIsSnapEnabled(false);

    EXPECT_TRUE(request(PROJECTSCENE_SNAP_COMMAND).ret);
    EXPECT_TRUE(m_viewState->isSnapEnabled());

    EXPECT_TRUE(request(PROJECTSCENE_SNAP_COMMAND).ret);
    EXPECT_FALSE(m_viewState->isSnapEnabled());
}

TEST_F(ProjectSceneActionsControllerTests, SnapCommandWithoutProjectIsNotSupported)
{
    ON_CALL(*m_globalContext, currentProject()).WillByDefault(Return(nullptr));

    EXPECT_FALSE(request(PROJECTSCENE_SNAP_COMMAND).ret);
}
}
