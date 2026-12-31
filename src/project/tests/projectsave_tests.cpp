/*
* Audacity: A Digital Audio Editor
*/

#include <gtest/gtest.h>

#include <QFile>
#include <QTemporaryDir>
#include <sqlite3.h>

#include <string_view>
#include <vector>

#include "au3-project/Project.h"
#include "au3-project-file-io/DBConnection.h"
#include "au3-project-file-io/ProjectFileIO.h"
#include "au3wrap/internal/au3project.h"
#include "testing/testcontext.h"

namespace au::project {
class ProjectSaveTests : public ::testing::Test
{
protected:
    QTemporaryDir m_directory;
    const QString m_source = m_directory.filePath("source.aup4");
    const QString m_destination = m_directory.filePath("destination.aup4");
    au3::Au3ProjectAccessor m_project { testutils::makeTestContext() };

    ProjectFileIO& fileIO()
    {
        return ProjectFileIO::Get(*reinterpret_cast<AudacityProject*>(m_project.au3ProjectPtr()));
    }

    void SetUp() override
    {
        ASSERT_TRUE(m_directory.isValid());
        ASSERT_TRUE(QFile::copy(QString::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty.aup4", m_source));
        ASSERT_TRUE(m_project.load(m_source, false));
        ASSERT_TRUE(fileIO().AutoSave());
    }

    void TearDown() override
    {
        m_project.close();
    }
};

TEST_F(ProjectSaveTests, FullDatabaseKeepsSavedDocumentAndUnsavedChanges)
{
    std::vector<uint8_t> dict, original, current;
    ASSERT_TRUE(fileIO().ReadDoc("project", dict, original));

    // this test doesn't really test out of disk space error.
    // Limit the database to its current size and force the document to grow.
    auto db = fileIO().GetConnection().DB();
    ASSERT_EQ(sqlite3_exec(db, "PRAGMA max_page_count = 1;", nullptr, nullptr, nullptr), SQLITE_OK);
    m_project.saveThumbnail(std::vector<uint8_t>(1024 * 1024, 1));

    ASSERT_FALSE(m_project.save(m_source));
    EXPECT_EQ(fileIO().GetLastErrorCode(), SQLITE_FULL);
    EXPECT_TRUE(fileIO().IsModified());
    ASSERT_TRUE(fileIO().ReadDoc("project", dict, current));
    EXPECT_EQ(current, original);
    EXPECT_TRUE(fileIO().ReadDoc("autosave", dict, current));
    ASSERT_TRUE(m_project.save(m_destination));
    m_project.close();
    ASSERT_TRUE(m_project.load(m_destination, false));
    EXPECT_FALSE(m_project.isRecovered());
}

TEST_F(ProjectSaveTests, FailedAutosaveDeletionKeepsPreviousDocument)
{
    std::vector<uint8_t> dict, original, current;
    ASSERT_TRUE(fileIO().ReadDoc("project", dict, original));
    auto db = fileIO().GetConnection().DB();
    ASSERT_EQ(sqlite3_exec(db, "CREATE TEMP TRIGGER fail_delete BEFORE DELETE ON autosave"
                               " BEGIN SELECT RAISE(ABORT, 'Delete failed'); END;", nullptr, nullptr, nullptr), SQLITE_OK);
    m_project.saveThumbnail({ 1, 2, 3 });

    ASSERT_FALSE(m_project.save(m_source));
    EXPECT_TRUE(fileIO().IsModified());
    ASSERT_TRUE(fileIO().ReadDoc("project", dict, current));
    EXPECT_EQ(current, original);
    EXPECT_TRUE(fileIO().ReadDoc("autosave", dict, current));

    // Save As must still work if the original database cannot delete the autosave.
    ASSERT_TRUE(m_project.save(m_destination));
    m_project.close();
    ASSERT_TRUE(m_project.load(m_destination, false));
    EXPECT_FALSE(m_project.isRecovered());
    ASSERT_TRUE(fileIO().ReadDoc("project", dict, current));
    EXPECT_NE(current, original);
}

TEST_F(ProjectSaveTests, FailedCopyCommitRestoresDestinationAndAllowsRetry)
{
    QFile destination(m_destination);
    ASSERT_TRUE(destination.open(QIODevice::WriteOnly));
    ASSERT_EQ(destination.write("original"), 8);
    destination.close();

    // Reject only the commit that contains the copied project document.
    auto db = fileIO().GetConnection().DB();
    bool copied = false;
    sqlite3_update_hook(db, [](void* data, int, const char* schema, const char* table, sqlite3_int64) {
        if (std::string_view(schema) == "outbound" && std::string_view(table) == "project") {
            *static_cast<bool*>(data) = true;
        }
    }, &copied);
    sqlite3_commit_hook(db, [](void* data) { return int(*static_cast<bool*>(data)); }, &copied);

    const bool saved = m_project.save(m_destination);
    db = fileIO().GetConnection().DB();
    sqlite3_commit_hook(db, nullptr, nullptr);
    sqlite3_update_hook(db, nullptr, nullptr);
    ASSERT_FALSE(saved);
    ASSERT_EQ(m_project.getFileName(), muse::io::path_t(m_source));
    EXPECT_TRUE(copied);
    EXPECT_TRUE(fileIO().IsModified());
    ASSERT_TRUE(destination.open(QIODevice::ReadOnly));
    EXPECT_EQ(destination.readAll(), QByteArray("original"));
    destination.close();

    ASSERT_TRUE(m_project.save(m_destination));
    EXPECT_EQ(m_project.getFileName(), muse::io::path_t(m_destination));
    EXPECT_FALSE(fileIO().IsModified());
}
}
