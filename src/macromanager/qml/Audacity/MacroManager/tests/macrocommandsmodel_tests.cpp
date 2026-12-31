/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include <QTemporaryDir>

#include "global/modularity/ioc.h"
#include "global/iapplication.h"
#include "global/iglobalconfiguration.h"
#include "global/tests/mocks/applicationmock.h"
#include "global/tests/mocks/globalconfigurationmock.h"
#include "interactive/tests/mocks/interactivemock.h"

#include "../macrocommandsmodel.h"

#include "macromanager/internal/macrosrepository.h"
#include "macromanager/internal/macrostephandlersregister.h"
#include "macromanager/tests/mocks/commandsregistermock.h"
#include "macromanager/tests/mocks/macrorunnermock.h"

using namespace muse;
using namespace muse::rcommand;
using namespace au::macromanager;

using ::testing::_;
using ::testing::NiceMock;
using ::testing::Return;
using ::testing::ReturnRef;

namespace {
const std::string MACRO_NAME("Edited");
const Command PLAIN_COMMAND("command://test/plain");

using Names = std::vector<std::string>;

Names referenceNames(const std::vector<MacroStep>& steps)
{
    Names names;
    for (const MacroStep& step : steps) {
        names.push_back(std::get<MacroReference>(step).name);
    }
    return names;
}
}

class MacroManager_MacroCommandsModelTests : public ::testing::Test
{
protected:
    static constexpr const char* MODULE = "macromanager_qml_tests";

    void SetUp() override
    {
        ASSERT_TRUE(m_directory.isValid());

        m_globalConfiguration = std::make_shared<NiceMock<GlobalConfigurationMock> >();
        ON_CALL(*m_globalConfiguration, userAppDataPath()).WillByDefault(Return(io::path_t(m_directory.path())));
        ON_CALL(*m_globalConfiguration, appDataPath()).WillByDefault(Return(io::path_t(m_directory.path())));

        m_application = std::make_shared<NiceMock<ApplicationMock> >();
        ON_CALL(*m_application, fullVersion()).WillByDefault(Return(Version(4, 1, 0)));

        m_plainCommandInfo.command = PLAIN_COMMAND;
        m_commandsRegister = std::make_shared<NiceMock<CommandsRegisterMock> >();
        ON_CALL(*m_commandsRegister, commandInfo(_)).WillByDefault(ReturnRef(m_plainCommandInfo));

        auto ioc = modularity::globalIoc();
        ioc->unregister<IGlobalConfiguration>(MODULE);
        ioc->registerExport<IGlobalConfiguration>(MODULE, m_globalConfiguration);
        ioc->unregister<IApplication>(MODULE);
        ioc->registerExport<IApplication>(MODULE, m_application);
        ioc->unregister<ICommandsRegister>(MODULE);
        ioc->registerExport<ICommandsRegister>(MODULE, m_commandsRegister);

        m_repository = std::make_shared<MacrosRepository>();
        m_repository->init();
        ioc->unregister<IMacrosRepository>(MODULE);
        ioc->registerExport<IMacrosRepository>(MODULE, m_repository);

        ASSERT_TRUE(m_repository->save(Macro { MACRO_NAME, { MacroReference { "First" }, MacroReference { "Second" } } }));

        m_interactive = std::make_shared<NiceMock<InteractiveMock> >();
        ON_CALL(*m_interactive, buttonData(_)).WillByDefault([](IInteractive::Button button) {
            return IInteractive::ButtonData(static_cast<int>(button), "");
        });
        m_runner = std::make_shared<NiceMock<MacroRunnerMock> >();

        m_context = std::make_shared<modularity::Context>(1);
        modularity::ioc(m_context)->registerExport<IInteractive>(MODULE, m_interactive);
        modularity::ioc(m_context)->registerExport<IMacroRunner>(MODULE, m_runner);
        modularity::ioc(m_context)->registerExport<IMacroStepHandlersRegister>(MODULE, std::make_shared<MacroStepHandlersRegister>());

        m_model = std::make_unique<MacroCommandsModel>();
        m_model->setContext(m_context);
        m_model->load(QString::fromStdString(m_repository->macroId(MACRO_NAME)->toString()));
    }

    void TearDown() override
    {
        m_model.reset();
        modularity::removeIoC(m_context);

        auto ioc = modularity::globalIoc();
        ioc->unregister<IMacrosRepository>(MODULE);
        ioc->unregister<ICommandsRegister>(MODULE);
        ioc->unregister<IApplication>(MODULE);
        ioc->unregister<IGlobalConfiguration>(MODULE);
    }

    Names modelNames() const
    {
        const int role = m_model->roleNames().key("code");
        Names names;
        for (int row = 0; row < m_model->rowCount(); ++row) {
            names.push_back(m_model->data(m_model->index(row), role).toString().toStdString());
        }
        return names;
    }

    Names savedNames(const std::string& name = MACRO_NAME) const
    {
        return referenceNames(m_repository->macro(name)->steps);
    }

    void answerClosePrompt(IInteractive::Button button)
    {
        EXPECT_CALL(*m_interactive, warningSync(_, _, _, _, _, _))
        .WillOnce(Return(IInteractive::Result(static_cast<int>(button))));
    }

    void expectNoClosePrompt()
    {
        EXPECT_CALL(*m_interactive, warningSync(_, _, _, _, _, _)).Times(0);
    }

    QTemporaryDir m_directory;
    CommandInfo m_plainCommandInfo;
    std::shared_ptr<GlobalConfigurationMock> m_globalConfiguration;
    std::shared_ptr<ApplicationMock> m_application;
    std::shared_ptr<CommandsRegisterMock> m_commandsRegister;
    std::shared_ptr<MacrosRepository> m_repository;
    std::shared_ptr<InteractiveMock> m_interactive;
    std::shared_ptr<MacroRunnerMock> m_runner;
    modularity::ContextPtr m_context;
    std::unique_ptr<MacroCommandsModel> m_model;
};

TEST_F(MacroManager_MacroCommandsModelTests, AddMacroIsNotSaved)
{
    m_model->addMacro("Added");

    EXPECT_EQ(modelNames(), (Names { "First", "Second", "Added" }));
    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, AddCommandIsNotSaved)
{
    m_model->add(QString::fromStdString(PLAIN_COMMAND.toString()));

    EXPECT_EQ(modelNames(), (Names { "First", "Second", PLAIN_COMMAND.toString() }));
    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, RemoveIsNotSaved)
{
    m_model->remove(0);

    EXPECT_EQ(modelNames(), Names { "Second" });
    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, MoveIsNotSaved)
{
    m_model->move(0, 1);

    EXPECT_EQ(modelNames(), (Names { "Second", "First" }));
    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, RemoveAllStepsIsNotSaved)
{
    m_model->removeAllSteps();

    EXPECT_TRUE(modelNames().empty());
    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, SaveWritesChangedSteps)
{
    m_model->addMacro("Added");

    EXPECT_TRUE(m_model->save());

    EXPECT_EQ(savedNames(), (Names { "First", "Second", "Added" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, DiscardChangesRestoresSavedSteps)
{
    m_model->addMacro("Added");

    m_model->discardChanges();

    EXPECT_EQ(modelNames(), (Names { "First", "Second" }));
    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, CloseWithoutChangesDoesNotAsk)
{
    expectNoClosePrompt();

    EXPECT_TRUE(m_model->confirmClose());
}

TEST_F(MacroManager_MacroCommandsModelTests, CloseWithDontSaveKeepsSavedSteps)
{
    m_model->addMacro("Added");
    answerClosePrompt(IInteractive::Button::DontSave);

    EXPECT_TRUE(m_model->confirmClose());

    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, CloseWithCancelKeepsChanges)
{
    m_model->addMacro("Added");
    answerClosePrompt(IInteractive::Button::Cancel);

    EXPECT_FALSE(m_model->confirmClose());

    EXPECT_EQ(modelNames(), (Names { "First", "Second", "Added" }));
    EXPECT_EQ(savedNames(), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, CloseWithSaveWritesChangedSteps)
{
    m_model->addMacro("Added");
    answerClosePrompt(IInteractive::Button::Save);

    EXPECT_TRUE(m_model->confirmClose());

    EXPECT_EQ(savedNames(), (Names { "First", "Second", "Added" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, CloseAfterSaveDoesNotAsk)
{
    m_model->addMacro("Added");
    ASSERT_TRUE(m_model->save());
    expectNoClosePrompt();

    EXPECT_TRUE(m_model->confirmClose());
}

TEST_F(MacroManager_MacroCommandsModelTests, RepositoryChangeKeepsChangesAndTakesNewName)
{
    m_model->addMacro("Added");

    ASSERT_TRUE(m_repository->rename(MACRO_NAME, "Renamed"));

    EXPECT_EQ(m_model->name(), QString("Renamed"));
    EXPECT_EQ(modelNames(), (Names { "First", "Second", "Added" }));
    EXPECT_EQ(savedNames("Renamed"), (Names { "First", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, DeletingReferencedMacroRemovesItsStepAndKeepsChanges)
{
    ASSERT_TRUE(m_repository->save(Macro { "First", {} }));
    m_model->addMacro("Added");

    ASSERT_TRUE(m_repository->remove("First"));

    EXPECT_EQ(modelNames(), (Names { "Second", "Added" }));
    EXPECT_EQ(savedNames(), Names { "Second" });
}

TEST_F(MacroManager_MacroCommandsModelTests, RenamingReferencedMacroRenamesItsStepAndKeepsChanges)
{
    ASSERT_TRUE(m_repository->save(Macro { "First", {} }));
    m_model->addMacro("Added");

    ASSERT_TRUE(m_repository->rename("First", "Renamed"));

    EXPECT_EQ(modelNames(), (Names { "Renamed", "Second", "Added" }));
    EXPECT_EQ(savedNames(), (Names { "Renamed", "Second" }));
}

TEST_F(MacroManager_MacroCommandsModelTests, DeletingMacroAddedInThisEditRemovesItsStep)
{
    ASSERT_TRUE(m_repository->save(Macro { "Other", {} }));
    m_model->addMacro("Other");

    ASSERT_TRUE(m_repository->remove("Other"));

    EXPECT_EQ(modelNames(), (Names { "First", "Second" }));
    expectNoClosePrompt();
    EXPECT_TRUE(m_model->confirmClose());
}

TEST_F(MacroManager_MacroCommandsModelTests, CloseAfterMacroDeletedDoesNotAsk)
{
    m_model->addMacro("Added");
    ASSERT_TRUE(m_repository->remove(MACRO_NAME));
    expectNoClosePrompt();

    EXPECT_TRUE(m_model->confirmClose());
}
