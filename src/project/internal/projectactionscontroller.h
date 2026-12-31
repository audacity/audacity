#ifndef AU_PROJECT_PROJECTACTIONSCONTROLLER_H
#define AU_PROJECT_PROJECTACTIONSCONTROLLER_H

#include "framework/global/async/asyncable.h"
#include "framework/global/async/notification.h"
#include "framework/global/modularity/ioc.h"
#include "framework/global/io/ifilesystem.h"
#include "framework/global/iapplication.h"

#include "framework/rcommand/commandable.h"
#include "framework/rcommand/icommanddispatcher.h"
#include "framework/interactive/iinteractive.h"
#include "framework/interactive/iplatforminteractive.h"
#include "framework/ui/imainwindow.h"

#include "context/iglobalcontext.h"
#include "project/irecentfilescontroller.h"
#include "iopensaveprojectscenario.h"
#include "framework/toast/itoastservice.h"
#include "trackedit/iprojecthistory.h"
#include "trackedit/itrackeditinteraction.h"
#include "importexport/export/internal/exportconfiguration.h"
#include "importexport/import/iimporter.h"
#include "video/ivideoservice.h"
#include "au3cloud/iau3audiocomservice.h"
#include "au3cloud/iauthorization.h"
#include "au3cloud/icloudprojectsprovider.h"
#include "effects/effects_base/imissingeffectchecker.h"
#include "record/irecord.h"

#include "project/iprojectconfiguration.h"
#include "project/iprojectfilescontroller.h"
#include "project/iaudacityproject.h"
#include "project/projectcommands.h"
#include "multiwindows/imultiwindowsprovider.h"

namespace au::project {
class ProjectActionsController : public IProjectFilesController, public muse::rcommand::Commandable, public muse::async::Asyncable,
    public muse::Contextable
{
    muse::GlobalInject<muse::IApplication> application;
    muse::GlobalInject<IProjectConfiguration> configuration;
    muse::GlobalInject<muse::io::IFileSystem> fileSystem;
    muse::GlobalInject<importexport::ExportConfiguration> exportConfiguration;
    muse::GlobalInject<muse::IPlatformInteractive> platformInteractive;
    muse::GlobalInject<IRecentFilesController> recentFilesController;
    muse::GlobalInject<muse::mi::IMultiWindowsProvider> multiwindowsProvider;
    muse::GlobalInject<muse::toast::IToastService> toastService;
    muse::GlobalInject<au3cloud::IAuthorization> authorization;
    muse::GlobalInject<au3cloud::ICloudProjectsProvider> cloudProjectsProvider;

    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher { this };
    muse::ContextInject<muse::ui::IMainWindow> mainWindow { this };
    muse::ContextInject<au::context::IGlobalContext> globalContext { this };
    muse::ContextInject<muse::IInteractive> interactive { this };
    muse::ContextInject<IOpenSaveProjectScenario> openSaveProjectScenario { this };
    muse::ContextInject<trackedit::IProjectHistory> projectHistory { this };
    muse::ContextInject<trackedit::ITrackeditInteraction> trackeditInteraction { this };
    muse::ContextInject<importexport::IImporter> importer { this };

    //! Optional: the video module can be compiled out, so this is always
    //! null-checked before use.
    muse::ContextInject<video::IVideoService> videoService { this };
    muse::ContextInject<au3cloud::IAu3AudioComService> audioComService { this };
    muse::ContextInject<effects::IMissingEffectChecker> missingEffectChecker { this };
    muse::ContextInject<record::IRecord> record { this };

    friend class ProjectActionsControllerTests;

public:
    ProjectActionsController(muse::modularity::ContextPtr ctx = nullptr);

    void init();

    [[nodiscard]] muse::Ret openProject(const ProjectFile& file) override;
    bool isUrlSupported(const QUrl& url) const override;
    bool isFileSupported(const muse::io::path_t& path) const override;
    bool closeOpenedProject(bool quitApp = false) override;
    bool quitDiscardingUnsavedChanges() override;
    bool saveProject(const muse::io::path_t& path = muse::io::path_t()) override;
    bool saveProjectLocally(const muse::io::path_t& filePath = muse::io::path_t(), SaveMode saveMode = SaveMode::Save) override;
    muse::Ret saveProjectToCloud(const CloudProjectInfo& cloudInfo, CloudSaveMode cloudSaveMode = CloudSaveMode::NormalUpdate,
                                 std::function<void()> onSuccess = nullptr) override;

    const ProjectBeingDownloaded& projectBeingDownloaded() const override;
    muse::async::Notification projectBeingDownloadedChanged() const override;

    bool isProjectOpened(const muse::io::path_t& projectPath) const;

private:
    project::IAudacityProjectPtr currentProject() const;

    muse::Ret newProject();
    muse::Ret open(const muse::rcommand::Params& params);
    muse::Ret openFile(const OpenFileCommand& command);
    muse::Ret openCloudProject(const muse::rcommand::Params& params);
    muse::Ret openCloudProject(const QString& cloudProjectId, const QString& snapshotId);
    muse::Ret importFiles(const muse::rcommand::Params& params);
    muse::Ret importFile(const ImportFileCommand& command);

    muse::Ret importStartupMedia(const muse::rcommand::Params& params);

    //! Attaches the picture of a video the user just imported, when exactly
    //! one was imported and nothing is attached yet.
    void attachImportedVideo(const muse::io::paths_t& filePaths);
    muse::Ret processMediaFiles(const muse::io::paths_t& paths, bool attachVideo = true);
    muse::Ret closeProject();

    muse::Ret openProject(const muse::io::path_t& path,
                          const muse::String& displayNameOverride = muse::String(), const muse::String& projectId = muse::String());
    muse::Ret loadWithFallback(const IAudacityProjectPtr& project, const muse::io::path_t& loadPath, const std::string& format);
    muse::Ret doOpenProject(const muse::io::path_t& filePath);
    void resumeCloudSyncOfCurrentProject();
    IAudacityProjectPtr createProjectInCurrentWindow();
    muse::RetVal<muse::io::path_t> askFallbackTemporaryDir() const;
    void showTemporaryDirError() const;
    muse::Ret openCloudProject(const muse::io::path_t& localPath, const std::optional<std::string>& projectId,
                               const std::optional<std::string>& snapshotId = std::nullopt, bool forceOverwrite = false);
    //! TODO AU4
    // muse::Ret openAudacityUrl(const QUrl& url);
    muse::RetVal<IAudacityProjectPtr> loadProject(const muse::io::path_t& filePath);
    muse::io::paths_t selectOpeningFiles();
    muse::io::paths_t selectImportFiles();

    bool shouldRetryLoadAfterError(const muse::Ret& ret, const muse::io::path_t& filepath);
    void warnProjectCannotBeOpened(const muse::Ret& ret, const muse::io::path_t& filepath) const;

    muse::IInteractive::Button askAboutSavingProject(IAudacityProjectPtr project);
    bool confirmCloseWithUnsavedChanges(const IAudacityProjectPtr& project);
    bool stopOngoingRecording();
    bool doCloseOpenedProject(bool quitApp);

    muse::Ret canSaveProject() const;
    bool saveProject(SaveMode saveMode, SaveLocationType saveLocationType = SaveLocationType::Undefined, bool force = false);
    bool saveProjectAt(const SaveLocation& saveLocation, SaveMode saveMode = SaveMode::Save, bool force = false);
    bool doSaveProjectLocally(const muse::io::path_t& filePath, SaveMode saveMode);

    RecentFile makeRecentFile(IAudacityProjectPtr project);
    muse::Ret clearRecentProjects();

    muse::Ret exportAudio();
    muse::Ret exportLabels(const muse::rcommand::Params& params);
    muse::Ret exportMIDI();

    void undo();
    void redo();

    bool askAboutStoppingCloudSync();
    muse::Ret openPageIfNeed(muse::Uri pageUri);

    void handleCloudOpenError(const muse::Ret& error, const muse::io::path_t& localPath, const std::string& cloudProjectId = {});
    void handleCloudAudioOpenError(const muse::Ret& error);
    void handleCloudSaveError(const muse::Ret& error);

    muse::Ret shareAudio();
    muse::Ret openCloudAudioFile(const muse::rcommand::Params& params);

    muse::Ret updateCloudAudioPreview(const muse::rcommand::Params& params);
    void doUpdateCloudAudioPreview(const IAudacityProjectPtr& project, const std::function<void()>& onFinished = nullptr);
    void downloadCloudProject(const std::string& projectId, const muse::io::path_t& localPath,
                              std::function<void(IAudacityProjectPtr)> onSuccess);
    bool dispatchAudioPreviewToWindowWithProject(const muse::io::path_t& projectPath, const std::string& projectId);

    muse::Ret openCustomFFmpegOptions();
    muse::Ret openMetadataDialog();
    muse::Ret openCustomMapping();

    muse::Ret ensureAuthorization();

    bool m_isProjectSaving = false;
    bool m_isProjectClosing = false;
    bool m_isProjectProcessing = false;

    ProjectBeingDownloaded m_projectBeingDownloaded;
    muse::async::Notification m_projectBeingDownloadedChanged;
};
}

#endif // AU_PROJECT_PROJECTACTIONSCONTROLLER_H
