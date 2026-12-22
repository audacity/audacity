/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "global/modularity/ioc.h"

#include "../commandparamsmodel.h"

#include "macromanager/internal/macroarguiregister.h"
#include "macromanager/tests/mocks/commandsregistermock.h"

using namespace muse;
using namespace muse::rcommand;
using namespace au::macromanager;

using ::testing::_;
using ::testing::NiceMock;
using ::testing::ReturnRef;

namespace {
const Command ENUM_COMMAND("command://test/enum");
const std::string ENUM_KEY("relativeTo");
}

class MacroManager_CommandParamsModelTests : public ::testing::Test
{
protected:
    static constexpr const char* MODULE = "macromanager_qml_tests";

    void SetUp() override
    {
        Arg arg(DataType::Enum, std::string("Reference point"));
        arg.allowedValues = ValList { Val("ProjectStart"), Val("Project"), Val("SelectionEnd") };

        m_info.command = ENUM_COMMAND;
        m_info.inputSchema = InputSchema({ { ENUM_KEY, arg } });

        m_commandsRegister = std::make_shared<NiceMock<CommandsRegisterMock> >();
        ON_CALL(*m_commandsRegister, commandInfo(_)).WillByDefault(ReturnRef(m_info));

        auto ioc = modularity::globalIoc();
        ioc->unregister<ICommandsRegister>(MODULE);
        ioc->registerExport<ICommandsRegister>(MODULE, m_commandsRegister);

        m_context = std::make_shared<modularity::Context>(1);
        modularity::ioc(m_context)->registerExport<IMacroArgUiRegister>(MODULE, std::make_shared<MacroArgUiRegister>());
        m_model.setContext(m_context);
    }

    void TearDown() override
    {
        modularity::globalIoc()->unregister<ICommandsRegister>(MODULE);
        modularity::removeIoC(m_context);
    }

    QVariant roleValue(const QByteArray& roleName) const
    {
        const int role = m_model.roleNames().key(roleName);
        return m_model.data(m_model.index(0), role);
    }

    QVariant roleValue(int row, const QByteArray& roleName) const
    {
        const int role = m_model.roleNames().key(roleName);
        return m_model.data(m_model.index(row), role);
    }

    void load(const QVariantMap& params)
    {
        m_model.load(QString::fromStdString(ENUM_COMMAND.toString()), params);
    }

    CommandInfo m_info;
    std::shared_ptr<CommandsRegisterMock> m_commandsRegister;
    modularity::ContextPtr m_context;
    CommandParamsModel m_model;
};

TEST_F(MacroManager_CommandParamsModelTests, EnumParamOffersTheAllowedValues)
{
    load({});

    ASSERT_EQ(m_model.rowCount(), 1);
    EXPECT_EQ(roleValue("type").toInt(), static_cast<int>(CommandParamsModel::ParamType::Enum));

    const QVariantList options = roleValue("options").toList();
    ASSERT_EQ(options.size(), 3);
    EXPECT_EQ(options.at(0).toString(), "ProjectStart");
    EXPECT_EQ(options.at(2).toString(), "SelectionEnd");
}

TEST_F(MacroManager_CommandParamsModelTests, EnumParamDefaultsToTheFirstAllowedValue)
{
    load({});

    EXPECT_EQ(roleValue("value").toString(), "ProjectStart");
    EXPECT_EQ(m_model.params().value(QString::fromStdString(ENUM_KEY)).toString(), "ProjectStart");
}

TEST_F(MacroManager_CommandParamsModelTests, EnumParamKeepsAStoredAllowedValue)
{
    load({ { QString::fromStdString(ENUM_KEY), "SelectionEnd" } });

    EXPECT_EQ(roleValue("value").toString(), "SelectionEnd");
}

TEST_F(MacroManager_CommandParamsModelTests, EnumParamReplacesAStoredValueThatIsNotAllowed)
{
    load({ { QString::fromStdString(ENUM_KEY), "Unknown" } });

    EXPECT_EQ(roleValue("value").toString(), "ProjectStart");
}

TEST_F(MacroManager_CommandParamsModelTests, EnumParamSavesTheSelectedValue)
{
    load({});

    m_model.setValue(0, "Project");

    EXPECT_EQ(m_model.params().value(QString::fromStdString(ENUM_KEY)).toString(), "Project");
}

TEST_F(MacroManager_CommandParamsModelTests, ParamsFollowTheDeclarationOrder)
{
    m_info.inputSchema = InputSchema({
        { "start", Arg(DataType::Float, u"Start") },
        { "end", Arg(DataType::Float, u"End") },
        { "relativeTo", Arg(DataType::String, u"Relative to") },
    });

    load({});

    ASSERT_EQ(m_model.rowCount(), 3);
    EXPECT_EQ(roleValue(0, "key").toString(), "start");
    EXPECT_EQ(roleValue(1, "key").toString(), "end");
    EXPECT_EQ(roleValue(2, "key").toString(), "relativeTo");
}

TEST_F(MacroManager_CommandParamsModelTests, ParamsWithTheSameOrderKeepTheKeyOrder)
{
    m_info.inputSchema = InputSchema();
    m_info.inputSchema.args = {
        { "start", Arg(DataType::Float, u"Start") },
        { "end", Arg(DataType::Float, u"End") },
    };

    load({});

    ASSERT_EQ(m_model.rowCount(), 2);
    EXPECT_EQ(roleValue(0, "key").toString(), "end");
    EXPECT_EQ(roleValue(1, "key").toString(), "start");
}

TEST_F(MacroManager_CommandParamsModelTests, ParamUsesTheLabelWhenSet)
{
    m_info.inputSchema = InputSchema({
        { "start", Arg(DataType::Float, TranslatableString("test", "Start (seconds)"),
                       TranslatableString::untranslatable("Start offset in seconds")) },
        { "end", Arg(DataType::Float, u"End offset in seconds") },
    });

    load({});

    EXPECT_EQ(roleValue(0, "description").toString(), "Start (seconds)");
    EXPECT_EQ(roleValue(1, "description").toString(), "End offset in seconds");
}

TEST_F(MacroManager_CommandParamsModelTests, FloatParamHasTwoDecimalsByDefault)
{
    //! [GIVEN] A command with a float and an integer parameter, without decimals registered
    m_info.inputSchema = InputSchema({
        { "amount", Arg(DataType::Float, u"Amount") },
        { "count", Arg(DataType::Int, u"Count") },
    });

    //! [WHEN] The parameters are loaded
    load({});

    //! [THEN] The float parameter shows two decimals and the integer none
    EXPECT_EQ(roleValue(0, "decimals").toInt(), 2);
    EXPECT_EQ(roleValue(1, "decimals").toInt(), 0);
}

TEST_F(MacroManager_CommandParamsModelTests, FloatParamUsesTheRegisteredDecimals)
{
    //! [GIVEN] A command with two float parameters, six decimals registered for the first one
    m_info.inputSchema = InputSchema({
        { "start", Arg(DataType::Float, u"Start") },
        { "end", Arg(DataType::Float, u"End") },
    });
    modularity::ioc(m_context)->resolve<IMacroArgUiRegister>(MODULE)->reg(ENUM_COMMAND, CommandUi {
        .args = {
            { "start", { .decimals = 6 } },
        }
    });

    //! [WHEN] The parameters are loaded with a value that needs more than two decimals
    load({ { "start", 0.00136 } });

    //! [THEN] The first parameter shows six decimals and keeps its value, the second keeps the default
    EXPECT_EQ(roleValue(0, "decimals").toInt(), 6);
    EXPECT_DOUBLE_EQ(roleValue(0, "value").toDouble(), 0.00136);
    EXPECT_EQ(roleValue(1, "decimals").toInt(), 2);
}
