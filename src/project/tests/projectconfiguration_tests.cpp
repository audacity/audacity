/*
* Audacity: A Digital Audio Editor
*/
#include <gmock/gmock.h>
#include <gtest/gtest.h>

#include <QDir>
#include <QTemporaryDir>

#include "framework/global/io/path.h"

#include "project/internal/projectconfiguration.h"
#include "project/tests/mocks/audacityprojectmock.h"

using namespace ::testing;

namespace au::project {
class ProjectConfigurationTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        ASSERT_TRUE(m_dir.isValid());
        ASSERT_TRUE(QDir(m_dir.path()).mkdir("projects"));
        ASSERT_TRUE(QDir(m_dir.path()).mkdir("last"));

        m_previousProjectsPath = m_configuration.userProjectsPath();
        m_previousLastSavedPath = m_configuration.lastSavedProjectsPath();
        m_configuration.setUserProjectsPath(folder("projects"));
        m_configuration.setLastSavedProjectsPath(folder("last"));

        m_project = std::make_shared<NiceMock<AudacityProjectMock> >();
        ON_CALL(*m_project, isNewlyCreated()).WillByDefault(Return(true));
    }

    void TearDown() override
    {
        m_configuration.setUserProjectsPath(m_previousProjectsPath);
        m_configuration.setLastSavedProjectsPath(m_previousLastSavedPath);
    }

    std::string folder(const QString& name) const
    {
        return m_dir.filePath(name).toStdString();
    }

    std::string savingFolder() const
    {
        return muse::io::dirpath(m_configuration.defaultSavingFilePath(m_project)).toStdString();
    }

    QTemporaryDir m_dir;
    ProjectConfiguration m_configuration;
    muse::io::path_t m_previousProjectsPath;
    muse::io::path_t m_previousLastSavedPath;
    std::shared_ptr<NiceMock<AudacityProjectMock> > m_project;
};

TEST_F(ProjectConfigurationTests, NewProject_IsSavedToTheLastUsedFolder)
{
    EXPECT_EQ(savingFolder(), folder("last"));
}

TEST_F(ProjectConfigurationTests, NewProject_IsSavedToTheProjectsFolder_WhenTheLastUsedOneIsMissing)
{
    //! [GIVEN] The last used folder is not there, like one on an unplugged drive
    ASSERT_TRUE(QDir(m_dir.path()).rmdir("last"));

    //! [THEN] The projects folder is suggested
    EXPECT_EQ(savingFolder(), folder("projects"));

    //! [WHEN] The last used folder is back
    ASSERT_TRUE(QDir(m_dir.path()).mkdir("last"));

    //! [THEN] It is suggested again
    EXPECT_EQ(savingFolder(), folder("last"));
}
} // namespace au::project
