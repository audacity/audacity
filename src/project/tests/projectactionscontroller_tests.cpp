/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "../internal/projectactionscontroller.h"

#include "context/tests/mocks/globalcontextmock.h"
#include "global/tests/mocks/filesystemmock.h"
#include "interactive/tests/mocks/interactivemock.h"
#include "record/tests/mocks/recordmock.h"
#include "toast/tests/mocks/toastservicemock.h"
#include "trackedit/tests/mocks/trackeditinteractionmock.h"

#include "mocks/audacityprojectmock.h"
#include "mocks/au3audiocomservicemock.h"
#include "mocks/cloudprojectsprovidermock.h"
#include "mocks/recentfilescontrollermock.h"

using ::testing::_;
using ::testing::A;
using ::testing::InSequence;
using ::testing::NiceMock;
using ::testing::Return;

using Button = muse::IInteractive::Button;

namespace au::project {
//! Closing a project, or quitting, while it has unsaved changes: the prompt, and what it does
//! with a recording that is still running. And what the user is told when an import fails
class ProjectActionsControllerTests : public ::testing::Test
{
public:
    void SetUp() override
    {
        m_controller = std::make_shared<ProjectActionsController>();

        m_project = std::make_shared<NiceMock<AudacityProjectMock> >();
        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_interactive = std::make_shared<NiceMock<muse::InteractiveMock> >();
        m_record = std::make_shared<NiceMock<record::RecordMock> >();
        m_recentFiles = std::make_shared<NiceMock<RecentFilesControllerMock> >();
        m_cloudProjects = std::make_shared<NiceMock<au3cloud::CloudProjectsProviderMock> >();
        m_toastService = std::make_shared<NiceMock<muse::toast::ToastServiceMock> >();

        m_controller->globalContext.set(m_globalContext);
        m_controller->interactive.set(m_interactive);
        m_controller->record.set(m_record);
        m_controller->recentFilesController.set(m_recentFiles);
        m_controller->cloudProjectsProvider.set(m_cloudProjects);
        m_controller->toastService.set(m_toastService);
        m_controller->fileSystem.set(std::make_shared<NiceMock<muse::io::FileSystemMock> >());
        m_controller->audioComService.set(std::make_shared<NiceMock<au3cloud::Au3AudioComServiceMock> >());
        m_controller->trackeditInteraction.set(std::make_shared<NiceMock<trackedit::TrackeditInteractionMock> >());

        //! A saved, local project with unsaved changes, while recording
        ON_CALL(*m_globalContext, currentProject()).WillByDefault(Return(m_project));
        ON_CALL(*m_project, hasUnsavedChanges()).WillByDefault(Return(true));
        ON_CALL(*m_project, isNewlyCreated()).WillByDefault(Return(false));
        ON_CALL(*m_project, isCloudProject()).WillByDefault(Return(false));
        ON_CALL(*m_project, save(_, _)).WillByDefault(Return(muse::make_ok()));
        ON_CALL(*m_globalContext, isRecording()).WillByDefault(Return(true));
        ON_CALL(*m_record, stop()).WillByDefault(Return(muse::make_ok()));

        //! Asking with standard buttons goes through it
        ON_CALL(*m_interactive, buttonData(_)).WillByDefault([](Button b) {
            return muse::IInteractive::ButtonData(int(b), "");
        });
        //! Closing without quitting goes to the home page, which needs no opening
        ON_CALL(*m_interactive, isOpened(::testing::A<const muse::Uri&>()))
        .WillByDefault(Return(muse::RetVal<bool>::make_ok(true)));
    }

    //! The answers to the warnings, in the order they are asked
    template<typename ... Buttons>
    void answer(Buttons... buttons)
    {
        auto& expectation = EXPECT_CALL(*m_interactive, warningSync(_, _, _, _, _, _))
                            .Times(sizeof...(buttons));
        (expectation.WillOnce(Return(muse::IInteractive::Result(int(buttons)))), ...);
    }

    //! The import command, given one file
    muse::Ret importFile(const muse::io::path_t& file)
    {
        return m_controller->importFiles({ { PROJECT_FILES_PARAM, muse::Val(muse::ValList { muse::Val(file) }) } });
    }

    std::shared_ptr<ProjectActionsController> m_controller;
    std::shared_ptr<AudacityProjectMock> m_project;
    std::shared_ptr<context::GlobalContextMock> m_globalContext;
    std::shared_ptr<muse::InteractiveMock> m_interactive;
    std::shared_ptr<record::RecordMock> m_record;
    std::shared_ptr<RecentFilesControllerMock> m_recentFiles;
    std::shared_ptr<au3cloud::CloudProjectsProviderMock> m_cloudProjects;
    std::shared_ptr<muse::toast::ToastServiceMock> m_toastService;
};

TEST_F(ProjectActionsControllerTests, QuitWhileRecording_AsksAboutSaving)
{
    //! [THEN] The user is asked whether to save, and cancelling keeps everything as it was
    //! (no stop recording, no save, no close)
    answer(Button::Cancel);
    EXPECT_CALL(*m_record, stop()).Times(0);
    EXPECT_CALL(*m_project, save(_, _)).Times(0);
    EXPECT_CALL(*m_project, close()).Times(0);

    //! [WHEN] Quitting
    EXPECT_FALSE(m_controller->closeOpenedProject(true /*quitApp*/));
}

TEST_F(ProjectActionsControllerTests, SaveWhileRecording_StopsRecordingBeforeSaving)
{
    answer(Button::Save);

    //! [THEN] The recording is stopped first, or what is being recorded would not be saved
    {
        InSequence seq;
        EXPECT_CALL(*m_record, stop()).Times(1);
        EXPECT_CALL(*m_project, save(_, _)).Times(1);
        EXPECT_CALL(*m_project, close()).Times(1);
    }

    //! [WHEN] Quitting and choosing to save
    EXPECT_TRUE(m_controller->closeOpenedProject(true /*quitApp*/));
}

TEST_F(ProjectActionsControllerTests, DontSaveWhileRecording_ClosesWithoutSaving)
{
    answer(Button::DontSave);

    //! [THEN] Nothing is saved; the recording is stopped, then the project is closed
    EXPECT_CALL(*m_project, save(_, _)).Times(0);
    {
        InSequence seq;
        EXPECT_CALL(*m_record, stop()).Times(1);
        EXPECT_CALL(*m_project, close()).Times(1);
    }

    //! [WHEN] Closing and choosing not to save
    EXPECT_TRUE(m_controller->closeOpenedProject());
}

TEST_F(ProjectActionsControllerTests, DontSaveWhenRecordingCannotBeStopped_KeepsProjectOpen)
{
    //! [GIVEN] The recording cannot be stopped
    ON_CALL(*m_record, stop()).WillByDefault(Return(muse::make_ret(muse::Ret::Code::UnknownError)));

    //! [THEN] The project is not closed under the recording
    answer(Button::DontSave);
    EXPECT_CALL(*m_project, close()).Times(0);

    //! [WHEN] Closing and choosing not to save
    EXPECT_FALSE(m_controller->closeOpenedProject());
}

TEST_F(ProjectActionsControllerTests, SaveWhenRecordingCannotBeStopped_KeepsProjectOpen)
{
    //! [GIVEN] The recording cannot be stopped
    ON_CALL(*m_record, stop()).WillByDefault(Return(muse::make_ret(muse::Ret::Code::UnknownError)));

    //! [THEN] Nothing is saved without the recording, and the project stays open, so the recording goes on
    answer(Button::Save);
    EXPECT_CALL(*m_project, save(_, _)).Times(0);
    EXPECT_CALL(*m_project, close()).Times(0);

    //! [WHEN] Closing and choosing to save
    EXPECT_FALSE(m_controller->closeOpenedProject());
}

TEST_F(ProjectActionsControllerTests, SaveWhenNotRecording_DoesNotStopRecording)
{
    //! [GIVEN] Nothing is being recorded in this project (another window may be playing or recording)
    ON_CALL(*m_globalContext, isRecording()).WillByDefault(Return(false));

    //! [THEN] Stopping is not attempted, as it would fail; the project is saved and closed
    answer(Button::Save);
    EXPECT_CALL(*m_record, stop()).Times(0);
    EXPECT_CALL(*m_project, save(_, _)).Times(1);
    EXPECT_CALL(*m_project, close()).Times(1);

    //! [WHEN] Closing and choosing to save
    EXPECT_TRUE(m_controller->closeOpenedProject());
}

TEST_F(ProjectActionsControllerTests, SaveFails_KeepsProjectOpen)
{
    //! [GIVEN] Saving fails
    ON_CALL(*m_project, save(_, _)).WillByDefault(Return(muse::make_ret(muse::Ret::Code::UnknownError)));
    answer(Button::Save);

    //! [THEN] The project stays open, so nothing is lost
    EXPECT_CALL(*m_project, close()).Times(0);

    //! [WHEN] Closing and choosing to save
    EXPECT_FALSE(m_controller->closeOpenedProject());
}

TEST_F(ProjectActionsControllerTests, NoUnsavedChanges_ClosesWithoutAsking)
{
    //! [GIVEN] Everything is saved
    ON_CALL(*m_project, hasUnsavedChanges()).WillByDefault(Return(false));

    //! [THEN] No question, the project is closed
    answer();
    EXPECT_CALL(*m_project, close()).Times(1);

    //! [WHEN] Closing
    EXPECT_TRUE(m_controller->closeOpenedProject());
}

TEST_F(ProjectActionsControllerTests, ImportFails_TellsTheUserWhy)
{
    //! [GIVEN] The file cannot be imported, and the importer says why
    ON_CALL(*m_project, import(A<const muse::io::paths_t&>(), _))
    .WillByDefault(Return(muse::make_ret(muse::Ret::Code::InternalError, "not an audio file")));

    //! [THEN] The user is told why
    EXPECT_CALL(*m_toastService, showError(_, "not an audio file")).Times(1);

    //! [WHEN] Importing the file
    EXPECT_FALSE(importFile("text.wav"));
}

TEST_F(ProjectActionsControllerTests, ImportCancelled_TellsNothing)
{
    //! [GIVEN] The user cancels the import
    ON_CALL(*m_project, import(A<const muse::io::paths_t&>(), _))
    .WillByDefault(Return(muse::make_ret(muse::Ret::Code::Cancel)));

    //! [THEN] No error is shown for the user's own choice
    EXPECT_CALL(*m_toastService, showError(_, _)).Times(0);

    //! [WHEN] Importing the file
    EXPECT_FALSE(importFile("some.wav"));
}
}
