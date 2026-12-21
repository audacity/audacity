/*
* SPDX-License-Identifier: GPL-3.0-only
 * Audacity-CLA-applies
 *
 * Audacity
 * A Digital Audio Editor
 *
 * Copyright (C) 2025 Audacity Limited
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License version 3 as
 * published by the Free Software Foundation.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <https://www.gnu.org/licenses/>.
 */

#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "sqlite3.h"

#include "global/io/fileinfo.h"
#include "global/types/ret.h"
#include "project/projecterrors.h"
#include "project/internal/audacityproject.h"

#include "project/tests/mocks/trackeditprojectcreatormock.h"
#include "project/tests/mocks/projectviewstatecreatormock.h"
#include "project/tests/mocks/cloudprojectsprovidermock.h"
#include "trackedit/tests/mocks/clipboardmock.h"
#include "context/tests/mocks/globalcontextmock.h"

#include "testtools.h"
#include "testing/testcontext.h"

namespace au::project {
enum class AccessMode
{
    Full,
    ReadProtected,
    WriteProtected
};

// @brief RAII wrapper for a temporary test file that is copied from a source and optionally made read/write protected.
class ScopedTestFile
{
public:
    ScopedTestFile(const std::string& source, const std::string& destination, const AccessMode mode)
        : m_destinationPath(destination)
    {
        assert(source != destination && "ScopedTestFile: source and destination paths must not be the same");

        switch (mode) {
        case AccessMode::Full:
            testtools::copyFile(source, destination);
            break;
        case AccessMode::ReadProtected:
            testtools::copyFileAndRestrictRead(source, destination);
            break;
        case AccessMode::WriteProtected:
            testtools::copyFileAndRestrictWrite(source, destination);
            break;
        }
    }

    ~ScopedTestFile()
    {
        testtools::removeProjectIfExists(m_destinationPath);
    }

    const std::string& getPath() const { return m_destinationPath; }

private:
    std::string m_destinationPath;
};

class Project_Audacity4ProjectTests : public ::testing::Test
{
protected:
    muse::modularity::ContextPtr m_testCtx;
    std::unique_ptr<Audacity4Project> m_currentProject = nullptr;
    std::shared_ptr<au::project::TrackeditProjectCreatorMock> m_trackeditProjectCreator;
    std::shared_ptr<au::projectscene::ProjectViewStateCreatorMock> m_projectViewStateCreator;
    std::shared_ptr<au::trackedit::ClipboardMock> m_clipboard;
    std::shared_ptr<au::au3cloud::CloudProjectsProviderMock> m_cloudProjectsProvider;
    std::shared_ptr<au::context::GlobalContextMock> m_globalContext;

    void SetUp() override
    {
        m_testCtx = au::testutils::makeTestContext();

        m_clipboard = std::make_shared<::testing::NiceMock<au::trackedit::ClipboardMock> >();

        m_cloudProjectsProvider = std::make_shared<::testing::NiceMock<au::au3cloud::CloudProjectsProviderMock> >();
        m_globalContext = std::make_shared<::testing::NiceMock<au::context::GlobalContextMock> >();

        m_currentProject = std::make_unique<Audacity4Project>(m_testCtx);
        m_currentProject->trackeditProjectCreator.set(m_trackeditProjectCreator);
        m_currentProject->viewStateCreator.set(m_projectViewStateCreator);
        m_currentProject->clipboard.set(m_clipboard);
        m_currentProject->cloudProjectsProvider.set(m_cloudProjectsProvider);
        m_currentProject->globalContext.set(m_globalContext);
    }

    void TearDown() override
    {
        if (m_currentProject) {
            // can't close project in all tests, please see individual tests:
            // m_currentProject->close();
            m_currentProject.reset();
        }
    }
};

TEST_F(Project_Audacity4ProjectTests, Load_ValidFile_ReturnsSuccess)
{
    const muse::io::path_t testPath = muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty.aup4";

    EXPECT_EQ(muse::io::FileInfo::exists(testPath), true);

    const muse::Ret ret = m_currentProject->load(testPath, false, "");

    EXPECT_TRUE(ret.success());
    EXPECT_EQ(ret.code(), static_cast<int>(Err::NoError));
    m_currentProject->close();
}

TEST_F(Project_Audacity4ProjectTests, Load_LegacySchema_UpgradesInPlace)
{
    const std::string srcPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/legacy_schema.aup4").toStdString();
    const std::string dstPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/legacy_schema_copy.aup4").toStdString();

    const ScopedTestFile tempFile{ srcPath, dstPath, AccessMode::Full };

    const auto readSchemaState = [&tempFile]() {
        sqlite3* db = nullptr;
        EXPECT_EQ(sqlite3_open(tempFile.getPath().c_str(), &db), SQLITE_OK);

        int userVersion = 0;
        sqlite3_stmt* stmt = nullptr;
        EXPECT_EQ(sqlite3_prepare_v2(db, "PRAGMA user_version;", -1, &stmt, nullptr), SQLITE_OK);
        if (sqlite3_step(stmt) == SQLITE_ROW) {
            userVersion = sqlite3_column_int(stmt, 0);
        }
        sqlite3_finalize(stmt);

        int historyTables = 0;
        stmt = nullptr;
        EXPECT_EQ(sqlite3_prepare_v2(
                      db, "SELECT count(*) FROM sqlite_master WHERE type='table' AND name='project_history';",
                      -1, &stmt, nullptr), SQLITE_OK);
        if (sqlite3_step(stmt) == SQLITE_ROW) {
            historyTables = sqlite3_column_int(stmt, 0);
        }
        sqlite3_finalize(stmt);
        sqlite3_close(db);
        return std::make_pair(userVersion, historyTables);
    };

    const auto [versionBefore, historyBefore] = readSchemaState();
    EXPECT_GT(versionBefore, 0);
    EXPECT_EQ(historyBefore, 0);

    const muse::Ret ret = m_currentProject->load(muse::io::path_t(tempFile.getPath()), false, "");
    EXPECT_TRUE(ret.success());
    m_currentProject->close();

    const auto [versionAfter, historyAfter] = readSchemaState();
    EXPECT_GT(versionAfter, versionBefore);
    EXPECT_EQ(historyAfter, 1);
}

TEST_F(Project_Audacity4ProjectTests, NewProjectHasNoUnsavedChangesUntilItIsEdited)
{
    //! [GIVEN] A project that was just created
    ASSERT_TRUE(m_currentProject->createNew().success());

    //! [THEN] It is newly created but has nothing to save
    EXPECT_TRUE(m_currentProject->isNewlyCreated());
    EXPECT_FALSE(m_currentProject->hasUnsavedChanges());

    //! [WHEN] A recording is ongoing
    ON_CALL(*m_globalContext, isRecording()).WillByDefault(::testing::Return(true));

    //! [THEN] The project has unsaved changes
    EXPECT_TRUE(m_currentProject->hasUnsavedChanges());

    m_currentProject->close();
}

TEST_F(Project_Audacity4ProjectTests, OngoingRecordingMarksProjectUnsavedOnlyWhileItLasts)
{
    //! [GIVEN] A saved project
    const muse::io::path_t testPath = muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty.aup4";
    ASSERT_TRUE(m_currentProject->load(testPath, false, "").success());
    ASSERT_FALSE(m_currentProject->hasUnsavedChanges());

    //! [WHEN] A recording is ongoing
    ON_CALL(*m_globalContext, isRecording()).WillByDefault(::testing::Return(true));

    //! [THEN] The project has unsaved changes
    EXPECT_TRUE(m_currentProject->hasUnsavedChanges());

    //! [WHEN] The recording stops without the history having been changed (e.g. it was undone)
    ON_CALL(*m_globalContext, isRecording()).WillByDefault(::testing::Return(false));

    //! [THEN] The project is back to saved
    EXPECT_FALSE(m_currentProject->hasUnsavedChanges());

    m_currentProject->close();
}

TEST_F(Project_Audacity4ProjectTests, Load_FileDoesNotExist_ReturnsProjectFileNotFound)
{
    const muse::io::path_t testPath = "/nonexistent/project.aup4";

    // Ensure the path truly doesn't exist
    ASSERT_FALSE(muse::io::FileInfo::exists(testPath));

    const muse::Ret ret = m_currentProject->load(testPath, false, "");

    EXPECT_FALSE(ret.success());
    EXPECT_EQ(ret.code(), static_cast<int>(Err::ProjectFileNotFound));

    const auto title = ret.data<std::string>("title", std::string(""));
    const auto body  = ret.data<std::string>("body", std::string(""));

    ASSERT_TRUE(!title.empty());
    ASSERT_TRUE(!body.empty());
    EXPECT_THAT(title, ::testing::HasSubstr("Cannot read file"));
    //can't close m_currentProject->close();
}

TEST_F(Project_Audacity4ProjectTests, Load_FileCannotBeOpened_ReturnsCantOpen)
{
    const std::string srcPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty.aup4").toStdString();
    const std::string dstPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty_read_protected.aup4").toStdString();

    const ScopedTestFile tempFile{ srcPath, dstPath, AccessMode::ReadProtected };

    const muse::Ret ret = m_currentProject->load(muse::io::path_t(tempFile.getPath()), false, "");

    EXPECT_FALSE(ret.success());
    EXPECT_EQ(ret.code(), SQLITE_CANTOPEN);
    EXPECT_TRUE(!ret.data<std::string>("body", std::string("")).empty());
    //can't close m_currentProject->close();
}

TEST_F(Project_Audacity4ProjectTests, Load_EmptyFileIsWriteProtected_ReturnsReadOnly)
{
    const std::string srcPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty.aup4").toStdString();
    const std::string dstPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty_write_protected.aup4").toStdString();

    const ScopedTestFile tempFile{ srcPath, dstPath, AccessMode::WriteProtected };

    const muse::Ret ret = m_currentProject->load(muse::io::path_t(tempFile.getPath()), false, "");

    EXPECT_FALSE(ret.success());
    EXPECT_EQ(ret.code(), SQLITE_READONLY);
    EXPECT_TRUE(!ret.data<std::string>("body", std::string("")).empty());
    m_currentProject->close();
}

TEST_F(Project_Audacity4ProjectTests, Load_NonEmptyFileIsWriteProtected_ReturnsReadOnly)
{
    const std::string srcPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/test.aup4").toStdString();
    const std::string dstPath = (muse::String::fromUtf8(au_project_tests_DATA_ROOT) + "/data/test_write_protected.aup4").toStdString();

    const ScopedTestFile tempFile{ srcPath, dstPath, AccessMode::WriteProtected };

    const muse::Ret ret = m_currentProject->load(muse::io::path_t(tempFile.getPath()), false, "");

    EXPECT_FALSE(ret.success());
    EXPECT_EQ(ret.code(), SQLITE_READONLY);
    EXPECT_TRUE(!ret.data<std::string>("body", std::string("")).empty());
    m_currentProject->close();
}
} // namespace au::project
