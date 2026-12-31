#include "projectactionscontroller.h"

#include <QFileDialog>
#include <QWindow>

#include <cctype>
#include <variant>

#include "framework/global/async/async.h"
#include "framework/global/defer.h"
#include "framework/global/translation.h"
#include "framework/global/io/path.h"
#include "framework/global/progress.h"
#include "framework/global/log.h"
#include "framework/global/types/ret.h"
#include "framework/ui/view/iconcodes.h"
#include "framework/interactive/iinteractive.h"

#include "appshell/appshellcommands.h"
#include "au3cloud/au3clouderrors.h"
#include "au3cloud/cloudcommands.h"

#include "audacityproject.h"
#include "projecterrors.h"
#include "project/projectcommands.h"
#include "project/types/projecttypes.h"

using namespace muse;
using namespace muse::rcommand;
using namespace au::project;

static const muse::Uri PROJECT_PAGE_URI("audacity://project");
static const muse::Uri HOME_PAGE_URI("audacity://home");

static const muse::Uri SAVE_TO_CLOUD_URI("audacity://project/savetocloud");
static const muse::Uri EXPORT_URI("audacity://project/export");
static const muse::Uri ASK_LOCATION_TYPE_URI("audacity://project/asklocationtype");
static const muse::Uri CUSTOM_FFMPEG_OPTIONS("audacity://project/export/ffmpeg");
static const muse::Uri METADATA_DIALOG_URI("audacity://project/export/metadata");
static const muse::Uri EXPORT_LABELS_URI("audacity://project/export/labels");
static const muse::Uri CUSTOM_MAPPING("audacity://project/export/mapping");
static const muse::Uri PROJECT_RECOVERY_URI("audacity://project/recovery");

static const QString AUDACITY_URL_SCHEME("audacity");
static const QString OPEN_PROJECT_URL_HOSTNAME("open-project");

namespace {
constexpr std::chrono::seconds UPLOAD_CANCELLED_TOAST_TIMEOUT(5);

QString cloudProjectOpenUrl(const muse::String& projectId, const muse::String& snapshotId)
{
    muse::UriQuery cloudUri(AUDACITY_URL_SCHEME.toStdString() + "://open");
    cloudUri.addParam("projectId", muse::Val(projectId.toStdString()));
    if (!snapshotId.isEmpty()) {
        cloudUri.addParam("snapshotId", muse::Val(snapshotId.toStdString()));
    }

    return QString::fromStdString(cloudUri.toString());
}

au::au3cloud::UploadMode toUploadMode(CloudSaveMode mode)
{
    switch (mode) {
    case CloudSaveMode::CreateNew:
        return au::au3cloud::UploadMode::CreateNew;
    case CloudSaveMode::ForceOverwrite:
        return au::au3cloud::UploadMode::ForceOverwrite;
    case CloudSaveMode::NormalUpdate:
        return au::au3cloud::UploadMode::NormalUpdate;
    }

    return au::au3cloud::UploadMode::NormalUpdate;
}

std::string extensionPatterns(const std::vector<std::string>& extensions)
{
    std::string patterns;
    for (const std::string& ext : extensions) {
        if (ext.empty()) {
            continue;
        }

        if (!patterns.empty()) {
            patterns += " ";
        }

        patterns += "*." + ext;
    }

    return patterns;
}
}

ProjectActionsController::ProjectActionsController(muse::modularity::ContextPtr ctx)
    : muse::Contextable(ctx)
{
}

void ProjectActionsController::init()
{
    auto cd = commandDispatcher();

    cd->onRequest(this, PROJECT_NEW_COMMAND, [this]() { return newProject(); });
    cd->onRequest(this, PROJECT_OPEN_COMMAND, [this](const Params& params) { return open(params); });
    cd->onRequest<OpenFileCommand>(this, [this](const OpenFileCommand& command) { return openFile(command); });
    cd->onRequest(this, PROJECT_OPEN_CLOUD_COMMAND, [this](const Params& params) { return openCloudProject(params); });
    cd->onRequest(this, PROJECT_CLEAR_RECENT_COMMAND, [this]() { return clearRecentProjects(); });
    cd->onRequest(this, PROJECT_IMPORT_COMMAND, [this](const Params& params) { return importFiles(params); });
    cd->onRequest<ImportFileCommand>(this, [this](const ImportFileCommand& command) { return importFile(command); });
    cd->onRequest(this, PROJECT_IMPORT_STARTUP_MEDIA_COMMAND, [this](const Params& params) { return importStartupMedia(params); });

    cd->onRequest(this, PROJECT_SAVE_COMMAND, [this]() { return Ret(saveProject(SaveMode::Save)); });
    cd->onRequest(this, PROJECT_SAVE_TO_CLOUD_COMMAND, [this]() { return Ret(saveProject(SaveMode::Save, SaveLocationType::Cloud)); });
    //! TODO AU4: decide whether to implement these functions from scratch in AU4 or
    //! to install our own implementation of the UI (BasicUI API)
    //! right now there's only BasicUI stub which means there's no progress dialog shown on saving
    cd->onRequest(this, PROJECT_SAVE_AS_COMMAND, [this]() { return Ret(saveProject(SaveMode::SaveAs)); });
    cd->onRequest(this, PROJECT_CLOSE_COMMAND, [this]() { return closeProject(); });

    cd->onRequest(this, PROJECT_SHARE_AUDIO_COMMAND, [this]() { return shareAudio(); });
    cd->onRequest(this, PROJECT_OPEN_CLOUD_AUDIO_FILE_COMMAND, [this](const Params& params) { return openCloudAudioFile(params); });
    cd->onRequest(this, PROJECT_UPDATE_CLOUD_AUDIO_PREVIEW_COMMAND, [this](const Params& params) {
        return updateCloudAudioPreview(params);
    });
    cd->onRequest(this, PROJECT_UPDATE_CLOUD_AUDIO_PREVIEW_FOR_PROJECT_COMMAND, [this](const Params& params) {
        return updateCloudAudioPreview(params);
    });

    cd->onRequest(this, PROJECT_EXPORT_AUDIO_COMMAND, [this]() { return exportAudio(); });
    cd->onRequest(this, PROJECT_EXPORT_LABELS_COMMAND, [this](const Params& params) { return exportLabels(params); });
    cd->onRequest(this, PROJECT_EXPORT_MIDI_COMMAND, [this](const Params& params) { return exportMIDI(params); });
    cd->onRequest(this, PROJECT_IMPORT_MIDI_COMMAND, [this](const Params& params) { return importMIDI(params); });

    cd->onRequest(this, PROJECT_OPEN_METADATA_DIALOG_COMMAND, [this]() { return openMetadataDialog(); });
    cd->onRequest(this, PROJECT_OPEN_CUSTOM_FFMPEG_OPTIONS_COMMAND, [this]() { return openCustomFFmpegOptions(); });
    cd->onRequest(this, PROJECT_OPEN_CUSTOM_MAPPING_COMMAND, [this]() { return openCustomMapping(); });
}

IAudacityProjectPtr ProjectActionsController::currentProject() const
{
    return globalContext()->currentProject();
}

Ret ProjectActionsController::openProject(const ProjectFile& file)
{
    LOGI() << "Try open project: url = " << file.url.toString() << ", displayNameOverride = " << file.displayNameOverride;

    if (file.isNull() || file.url.isLocalFile()) {
        muse::io::paths_t filenames = file.isNull() ? selectOpeningFiles() : muse::io::paths_t { file.path() };
        muse::io::path_t filename = filenames.empty() ? muse::io::path_t() : filenames.front();

        if (filename.empty()) {
            return make_ret(Ret::Code::Cancel);
        }

        if (au::project::isAudacity3File(filename)) {
            auto resolved = openSaveProjectScenario()->resolveLegacyProjectFormat(filename);
            if (!resolved.ret) {
                return resolved.ret;
            }
            filename = resolved.val;
        }

        return openProject(filename, file.displayNameOverride);
    }

    if (file.url.scheme() == AUDACITY_URL_SCHEME) {
        muse::UriQuery query(file.url.toString().toStdString());
        const std::string projectId = query.param("projectId").toString();
        if (!projectId.empty()) {
            const std::string snapshotId = query.param("snapshotId").toString();
            return openCloudProject(QString::fromStdString(projectId), QString::fromStdString(snapshotId));
        }
    }

    return make_ret(Err::UnsupportedUrl);
}

muse::Ret ProjectActionsController::newProject()
{
    //! NOTE This method is synchronous,
    //! but inside `multiwindowsProvider` there can be an event loop
    //! to wait for the responses from other instances, accordingly,
    //! the events (like user click) can be executed and this method can be called several times,
    //! before the end of the current call.
    //! So we ignore all subsequent calls until the current one completes.
    if (m_isProjectProcessing) {
        return make_ret(Ret::Code::Busy);
    }
    m_isProjectProcessing = true;

    DEFER {
        m_isProjectProcessing = false;
    };

    if (globalContext()->currentProject()) {
        //! Check, if any project is already open in the current window
        //! and there is already a created instance without a project, then activate it
        if (multiwindowsProvider()->isHasWindowWithoutProject()) {
            multiwindowsProvider()->activateWindowWithoutProject();
            return make_ok();
        }

        //! Otherwise, we will create a new instance
        QStringList args;
        args << "--session-type" << "start-with-new";
        multiwindowsProvider()->openNewWindow(args);
        return make_ok();
    }

    auto project = createProjectInCurrentWindow();
    if (!project) {
        LOGE() << "Failed to create new project in current window";
    }

    muse::async::Async::call(this, [this, ok = !!project]() {
        openPageIfNeed(ok ? PROJECT_PAGE_URI : HOME_PAGE_URI);
    });

    return project ? make_ok() : make_ret(Ret::Code::InternalError);
}

muse::Ret ProjectActionsController::open(const Params& params)
{
    const QUrl url = params.contains(PROJECT_URL_PARAM) ? QUrl(params.at(PROJECT_URL_PARAM).toQString()) : QUrl();
    if (params.contains(PROJECT_URL_PARAM) && (!url.isValid() || url.isEmpty())) {
        return make_ret(Ret::Code::BadArgs);
    }

    const QString displayNameOverride = params.at(PROJECT_DISPLAY_NAME_PARAM).toQString();

    Ret ret = make_ret(Ret::Code::Cancel);

    if (!url.isEmpty() && !url.isLocalFile()) {
        ret = openProject(ProjectFile(url, displayNameOverride));
        if (!ret) {
            openPageIfNeed(HOME_PAGE_URI);
        }
        return ret;
    }

    const muse::io::paths_t filePaths = url.isLocalFile() ? muse::io::paths_t { muse::io::path_t(url) } : selectOpeningFiles();

    if (filePaths.empty()) {
        return make_ret(Ret::Code::Cancel);
    }

    if (filePaths.size() > 1) {
        auto projectIt = std::find_if(filePaths.cbegin(), filePaths.cend(), [](const auto& filePath) {
            return au::project::isAudacityFile(filePath);
        });

        if (projectIt != filePaths.cend()) {
            ret = openProject(ProjectFile(QUrl::fromLocalFile(projectIt->toQString()), displayNameOverride));
        } else {
            muse::io::paths_t supportedFilePaths;
            supportedFilePaths.reserve(filePaths.size());
            for (const auto& filePath : filePaths) {
                if (isFileSupported(filePath)) {
                    supportedFilePaths.emplace_back(filePath);
                }
            }

            if (supportedFilePaths.empty()) {
                ret = make_ret(Err::UnsupportedUrl);
            } else {
                ret = processMediaFiles(supportedFilePaths);
            }
        }
    } else if (!isFileSupported(filePaths.front())) {
        interactive()->error(muse::trc("project", "Error opening file"),
                             muse::mtrc("project", "Could not open file: %1").arg(filePaths.front().toString()).toStdString());
        ret = make_ret(Err::UnsupportedUrl);
    } else if (au::project::isAudacityFile(filePaths.front())) {
        ret = openProject(ProjectFile(QUrl::fromLocalFile(filePaths.front().toQString()), displayNameOverride));
    } else {
        ret = processMediaFiles({ filePaths.front() });
    }

    if (!ret) {
        openPageIfNeed(HOME_PAGE_URI);
    }

    return ret;
}

muse::Ret ProjectActionsController::openFile(const OpenFileCommand& command)
{
    return open({ { PROJECT_URL_PARAM, Val(QUrl::fromLocalFile(QString::fromStdString(command.file)).toString()) } });
}

muse::Ret ProjectActionsController::openCloudProject(const Params& params)
{
    const QString cloudProjectId = params.at(PROJECT_ID_PARAM).toQString();
    if (cloudProjectId.isEmpty()) {
        return make_ret(Ret::Code::BadArgs);
    }

    return openCloudProject(cloudProjectId, params.at(PROJECT_SNAPSHOT_ID_PARAM).toQString());
}

muse::Ret ProjectActionsController::openCloudProject(const QString& cloudProjectId, const QString& snapshotId)
{
    if (m_isProjectProcessing) {
        return make_ret(Ret::Code::Busy);
    }
    m_isProjectProcessing = true;

    DEFER {
        m_isProjectProcessing = false;
    };

    std::optional<io::path_t> localPath;
    if (const auto record = cloudProjectsProvider()->projectRecordForId(cloudProjectId.toStdString());
        record&& !record->localPath.empty()) {
        localPath = record->localPath;
    }

    if (localPath && snapshotId.isEmpty()) {
        if (isProjectOpened(localPath.value())) {
            return openPageIfNeed(PROJECT_PAGE_URI);
        }

        if (multiwindowsProvider()->isProjectAlreadyOpened(localPath.value())) {
            multiwindowsProvider()->activateWindowWithProject(localPath.value());
            return make_ok();
        }
    }

    if (globalContext()->currentProject()) {
        QStringList newWindowArgs;
        newWindowArgs << cloudProjectOpenUrl(cloudProjectId, snapshotId);
        multiwindowsProvider()->openNewWindow(newWindowArgs);
        return make_ok();
    }

    const std::optional<std::string> requestedSnapshotId
        = snapshotId.isEmpty() ? std::nullopt : std::optional<std::string>(snapshotId.toStdString());

    Ret ret = openCloudProject(localPath.value_or(io::path_t {}), cloudProjectId.toStdString(), requestedSnapshotId);
    if (!ret) {
        openPageIfNeed(HOME_PAGE_URI);
    }

    return ret;
}

muse::Ret ProjectActionsController::importFiles(const Params& params)
{
    const IAudacityProjectPtr project = globalContext()->currentProject();
    if (!project) {
        return make_ret(Ret::Code::NotSupported);
    }

    muse::io::paths_t filePaths;
    if (params.contains(PROJECT_FILES_PARAM)) {
        for (const Val& file : params.at(PROJECT_FILES_PARAM).toList()) {
            const io::path_t path = file.toPath();
            if (path.empty()) {
                continue;
            }

            const io::path_t actualPath = fileSystem()->absoluteFilePath(path);
            filePaths.emplace_back(actualPath.empty() ? path : actualPath);
        }

        if (filePaths.empty()) {
            return make_ret(Ret::Code::BadArgs);
        }
    } else {
        filePaths = selectImportFiles();

        if (filePaths.empty()) {
            return make_ret(Ret::Code::Cancel);
        }
    }

    return project->import(filePaths);
}

muse::Ret ProjectActionsController::importFile(const ImportFileCommand& command)
{
    return importFiles({ { PROJECT_FILES_PARAM, Val(ValList { Val(command.file) }) } });
}

muse::Ret ProjectActionsController::importStartupMedia(const Params& params)
{
    muse::io::paths_t filePaths;
    for (const Val& file : params.at(PROJECT_FILES_PARAM).toList()) {
        if (const io::path_t path = file.toPath(); !path.empty()) {
            filePaths.emplace_back(path);
        }
    }

    if (filePaths.empty()) {
        return make_ret(Ret::Code::BadArgs);
    }

    const bool removeAfterImport = params.at(PROJECT_REMOVE_AFTER_IMPORT_PARAM, Val(false)).toBool();

    Ret ret = processMediaFiles(filePaths);
    if (removeAfterImport) {
        for (const auto& filePath : filePaths) {
            fileSystem()->remove(filePath);
        }
    }

    if (!ret) {
        openPageIfNeed(HOME_PAGE_URI);
    }

    return ret;
}

muse::Ret ProjectActionsController::processMediaFiles(const muse::io::paths_t& paths)
{
    if (paths.empty()) {
        return make_ret(Ret::Code::Cancel);
    }

    muse::io::paths_t actualPaths;
    actualPaths.reserve(paths.size());
    for (const auto& givenPath : paths) {
        io::path_t actualPath = fileSystem()->absoluteFilePath(givenPath);
        if (actualPath.empty()) {
            return make_ret(Ret::Code::UnknownError);
        }

        actualPaths.emplace_back(actualPath);
    }

    if (globalContext()->currentProject()) {
        QStringList args;
        args << "--session-type" << "start-with-new";
        for (const auto& actualPath : actualPaths) {
            args << "--import-media-file" << actualPath.toQString();
        }

        multiwindowsProvider()->openNewWindow(args);
        return make_ret(Ret::Code::Ok);
    }

    IAudacityProjectPtr project = createProjectInCurrentWindow();
    if (!project) {
        return make_ret(Ret::Code::InternalError);
    }

    Ret ret = openPageIfNeed(PROJECT_PAGE_URI);
    if (!ret) {
        return ret;
    }

    return project->import(actualPaths);
}

bool ProjectActionsController::isUrlSupported(const QUrl& url) const
{
    if (url.isLocalFile()) {
        return isFileSupported(muse::io::path_t(url));
    }

    if (url.scheme() == AUDACITY_URL_SCHEME) {
        if (url.host() == OPEN_PROJECT_URL_HOSTNAME) {
            return true;
        }
    }

    return false;
}

bool ProjectActionsController::isFileSupported(const muse::io::path_t& path) const
{
    if (au::project::isAudacityFile(path)) {
        return true;
    }

    const std::string ext = io::suffix(path);
    if (ext.empty()) {
        return false;
    }

    const auto supportedExtensions = importer()->supportedExtensions();
    return std::find(supportedExtensions.cbegin(), supportedExtensions.cend(), ext) != supportedExtensions.cend();
}

muse::Ret ProjectActionsController::closeProject()
{
    // reset preferred export sample rate
    exportConfiguration()->setExportSampleRate(-1);

    if (multiwindowsProvider()->windowCount() > 1) {
        mainWindow()->qWindow()->close();
        return make_ok();
    }

    return Ret(closeOpenedProject(false));
}

bool ProjectActionsController::closeOpenedProject(const bool quitApp)
{
    if (m_isProjectSaving) {
        return false;
    }

    const IAudacityProjectPtr project = globalContext()->currentProject();
    if (!project) {
        return true;
    }

    // In case the user pressed Ctrl+W while dragging something ...
    trackeditInteraction()->notifyAboutCancelDragEdit();

    if (!confirmCloseWithUnsavedChanges(project)) {
        return false;
    }

    return doCloseOpenedProject(quitApp);
}

bool ProjectActionsController::quitDiscardingUnsavedChanges()
{
    if (!doCloseOpenedProject(false)) {
        return false;
    }

    commandDispatcher()->dispatch(appshell::APP_QUIT_COMMAND);
    return true;
}

bool ProjectActionsController::confirmCloseWithUnsavedChanges(const IAudacityProjectPtr& project)
{
    if (!project->hasUnsavedChanges()) {
        return true;
    }

    const IInteractive::Button btn = askAboutSavingProject(project);

    if (btn == IInteractive::Button::Cancel) {
        return false;
    }

    if (!stopOngoingRecording()) {
        return false;
    }

    if (btn == IInteractive::Button::Save && !saveProject()) {
        return false;
    }

    return true;
}

//! NOTE Before saving, or the recording is not saved; before closing anyway, or the project is closed under it
bool ProjectActionsController::stopOngoingRecording()
{
    if (globalContext()->isRecording() && !record()->stop()) {
        LOGE() << "Couldn't stop an ongoing recording. Aborting project close.";
        return false;
    }
    return true;
}

bool ProjectActionsController::doCloseOpenedProject(const bool quitApp)
{
    if (m_isProjectClosing || m_isProjectSaving) {
        return false;
    }

    m_isProjectClosing = true;
    DEFER {
        m_isProjectClosing = false;
    };

    const IAudacityProjectPtr project = globalContext()->currentProject();
    if (!project) {
        return true;
    }

    // In case the user pressed Ctrl+W while dragging something ...
    trackeditInteraction()->notifyAboutCancelDragEdit();

    if (project->isCloudProject() && !askAboutStoppingCloudSync()) {
        return false;
    }

    interactive()->closeAllDialogsSync();

    project->close();

    globalContext()->setCurrentProject(nullptr);

    if (quitApp) {
        //! NOTE: we need to call `quit` in the next event loop due to controlling the lifecycle of this method
        muse::async::Async::call(this, [this](){
            commandDispatcher()->dispatch(appshell::APP_QUIT_COMMAND);
        });
    } else {
        Ret ret = openPageIfNeed(HOME_PAGE_URI);
        if (!ret) {
            LOGE() << ret.toString();
        }
    }

    return true;
}

bool ProjectActionsController::askAboutStoppingCloudSync()
{
    if (!audioComService()->syncingInProgressChanged().val) {
        return true;
    }

    static const Uri CLOUD_PROJECT_SYNC_URI("audacity://project/cloudprojectsyncing");

    RetVal<Val> rv = interactive()->openSync(UriQuery(CLOUD_PROJECT_SYNC_URI));
    std::string status = rv.val.toString();
    return status == "stopped" || status == "synced";
}

bool ProjectActionsController::saveProject(const muse::io::path_t& path)
{
    if (!path.empty()) {
        return saveProjectLocally(path);
    }

    return saveProject(SaveMode::Save);
}

muse::Ret ProjectActionsController::saveProjectToCloud(const CloudProjectInfo& cloudInfo, CloudSaveMode cloudSaveMode,
                                                       std::function<void()> onSuccess)
{
    if (!audioComService()->enabled()) {
        return make_ret(Ret::Code::NotSupported, std::string { "Cloud support is not available" });
    }

    if (const Ret ret = ensureAuthorization(); !ret) {
        return ret;
    }

    io::path_t cloudProjectsPath = configuration()->cloudProjectsPath();
    if (cloudProjectsPath.empty()) {
        return make_ret(Ret::Code::UnknownError, std::string { "Cloud projects path is not set" });
    }

    IAudacityProjectPtr project = currentProject();
    if (!project) {
        return make_ret(Ret::Code::UnknownError, std::string { "No project opened" });
    }

    io::path_t projectFilePath;
    if (cloudSaveMode != CloudSaveMode::CreateNew && project->isCloudProject()) {
        projectFilePath = project->path();
    } else {
        projectFilePath = cloudProjectsProvider()->makeSafeFilePath(cloudProjectsPath, cloudInfo.name.toStdString(),
                                                                    au::project::AUP4);
    }

    const bool localChanged = project->needSave().val || project->path() != projectFilePath;
    if (localChanged && !doSaveProjectLocally(projectFilePath, SaveMode::Save)) {
        const Ret ret = au3cloud::make_ret(au3cloud::Err::ProjectNotSaved);
        handleCloudSaveError(ret);
        return ret;
    }

    auto [uploadRet, progress] = audioComService()->uploadProject(project, cloudInfo.name.toStdString(),
                                                                  localChanged ? au3cloud::LocalState::AheadOfCloud
                                                                  : au3cloud::LocalState::Unchanged,
                                                                  toUploadMode(cloudSaveMode));

    const bool nothingToUpload = uploadRet.code() == static_cast<int>(au3cloud::Err::ProjectUpToDate)
                                 || uploadRet.code() == static_cast<int>(au3cloud::Err::SyncAlreadyInProgress);
    if (nothingToUpload) {
        if (onSuccess) {
            onSuccess();
        }
        return make_ok();
    }

    if (!uploadRet) {
        handleCloudSaveError(uploadRet);
        return uploadRet;
    }

    progress->finished().onReceive(this, [this, projectFilePath, onSuccess](const ProgressResult& result) {
        if (!result.ret.success()) {
            handleCloudSaveError(result.ret);
            return;
        }

        const bool dismissable = false;
        toastService()->show(trc("global", "Success"),
                             trc("project",
                                 "All saved changes will now update to the cloud.\nYou can manage this file from your updated projects page on audio.com"),
                             muse::ui::IconCode::Code::TICK,
                             dismissable,
        {
            //: Label of the button that dismisses a notification
            { trc("project", "Dismiss"), muse::toast::ToastActionCode::Dismiss },
            { trc("cloud", "View on audio.com"), muse::toast::ToastActionCode::Custom }
        }
                             ).onResolve(this, [this, url = result.val.toQString()](const muse::toast::ToastResult& toastResult) {
            if (toastResult.isCode(muse::toast::ToastActionCode::Custom)) {
                platformInteractive()->openUrl(url);
            }
        });

        if (onSuccess) {
            onSuccess();
        }
    });

    const bool dismissible = false;
    const bool showProgressInfo = true;
    toastService()->showWithProgress(
        trc("project", "Upload project to audio.com…"),
        {},
        progress,
        muse::ui::IconCode::Code::CLOUD,
        dismissible,
    {
        { trc("project", "Dismiss"), muse::toast::ToastActionCode::Dismiss },
        //: Label of the button that cancels an upload to audio.com
        { trc("cloud", "Cancel upload"), muse::toast::ToastActionCode::Custom }
    },
        showProgressInfo
        ).onResolve(this, [this, progress = progress](const muse::toast::ToastResult& toastResult) {
        if (toastResult.isCode(muse::toast::ToastActionCode::Custom)) {
            audioComService()->stopProjectSync();
            progress->cancel();
            //: Notification shown after the user cancelled an upload to audio.com
            toastService()->showWithTimeout(trc("cloud", "Upload cancelled"), {}, UPLOAD_CANCELLED_TOAST_TIMEOUT,
                                            muse::ui::IconCode::Code::CLOUD);
        }
    });

    return make_ok();
}

bool ProjectActionsController::saveProjectLocally(const muse::io::path_t& filePath, SaveMode saveMode)
{
    IAudacityProjectPtr project = currentProject();
    if (!project) {
        return false;
    }

    if (cloudProjectsProvider()->projectRecordForPath(filePath).has_value()) {
        LOGI() << "unregistering the cloud project at the local save destination: " << filePath;

        const Ret deleteRet = audioComService()->deleteCloudProject(filePath);
        if (!deleteRet) {
            LOGW() << deleteRet.toString();
        }
    }

    return doSaveProjectLocally(filePath, saveMode);
}

bool ProjectActionsController::doSaveProjectLocally(const muse::io::path_t& filePath, SaveMode saveMode)
{
    IAudacityProjectPtr project = currentProject();
    if (!project) {
        return false;
    }

    // If filename changes, it means that the project was saved to a new file
    // stop the sync in that case
    if (project->path() != filePath) {
        audioComService()->stopProjectSync();
    }

    Ret ret = project->save(filePath, saveMode);
    if (!ret) {
        LOGE() << ret.toString();
        return false;
    }

    recentFilesController()->prependRecentFile(makeRecentFile(project));
    return true;
}

const ProjectBeingDownloaded& ProjectActionsController::projectBeingDownloaded() const
{
    return m_projectBeingDownloaded;
}

async::Notification ProjectActionsController::projectBeingDownloadedChanged() const
{
    return m_projectBeingDownloadedChanged;
}

muse::io::paths_t ProjectActionsController::selectOpeningFiles()
{
    const std::string mediaExt = extensionPatterns(importer()->supportedExtensions());

    const std::string projectExt = "*.aup3 *.aup4";
    const std::string allExt = mediaExt.empty() ? projectExt : projectExt + " " + mediaExt;

    std::vector<std::string> filter {
        trc("project", "All supported files") + " (*.aup4,*.mp3, ...) (" + allExt + ")",
        trc("project", "Audacity project files") + " (*.aup3,*.aup4, ...) (" + projectExt + ")",
        trc("project", "Audacity 3 files") + " (*.aup3, ...) (*.aup3)",
        trc("project", "Audacity 4 files") + " (*.aup4, ...) (*.aup4)",
        trc("project", "Importable audio and media files") + " (*.mp3,*.aac, ...) (" + mediaExt + ")",
    };

    io::path_t defaultDir = configuration()->lastOpenedProjectsPath();

    if (defaultDir.empty()) {
        defaultDir = configuration()->userProjectsPath();
    }

    if (defaultDir.empty()) {
        defaultDir = configuration()->defaultUserProjectsPath();
    }

    //: Title of a file picker dialog
    io::paths_t filePaths = interactive()->selectOpeningFilesSync(muse::trc("project",
                                                                            "Open"), defaultDir, filter,
                                                                  QFileDialog::HideNameFilterDetails);

    if (!filePaths.empty()) {
        configuration()->setLastOpenedProjectsPath(io::dirpath(filePaths.front()));
    }

    return filePaths;
}

muse::io::paths_t ProjectActionsController::selectImportFiles()
{
    std::string audioFileExt
        = "*.aac *.ac3 *.mp2 *.mp3 *.m4a *.m4b *.m4r *.wma *.wav *.flac *.ogg *.mogg *.opus *.aif *.aiff *.amr *.ape *.au "
          "*.dts *.dtshd *.mpc *.tta *.wv *.shn *.voc *.mmf *.dsf *.dsd *.dff";
    std::string videoFileExt
        = "*.avi *.mp4 *.mkv *.mov *.flv *.wmv *.asf *.webm *.mpg *.mpeg *.m4v *.ts *.m2t *.m2ts *.mts "
          "*.gxf *.mxf *.nut *.dv *.3gp *.3g2 *.mj2";
    std::string gameMediaFileExt
        =
            "*.roq *.bethsoftvid *.c93 *.dsicin *.dxa *.ea *.cdata *.film_cpk *.idcin *.ipmovie *.psxstr *.rl2 *.siff *.smk *.thp *.tiertexseq *.vmd *.wc3movie *.wsaud *.wsvqa *.txd";
    std::string streamingFileExt = "*.rtsp *.sdp *.nsv *.pva *.msnwctcp *.lmlm4 *.redir";
    std::string animationAndImageFileExt = "*.gif *.flic *.swf *.image2 *.image2pipe";
    std::string rawFileExt
        =
            "*.al *.ul *.s16be *.u16be *.s8 *.u8 *.ub *.uw *.4xm *.MTV *.afc *.aifc *.apc *.apl *.mac *.avs *.302 *.daud *.ffm *.cgi *.mm *.mpegtsraw *.mpegvideo *.nuv *.sw *.sb *.son *.sol *.vfwcap";

    const std::string allExt = extensionPatterns(importer()->supportedExtensions());

    std::vector<std::string> filter {
        trc("project", "All supported files") + " (*.mp3,*.aac, ...) (" + allExt + ")",
        trc("project", "Audio files") + " (*.mp3,*.aac, ...) (" + audioFileExt + ")",
        trc("project", "Video files") + " (*.mp4,*.avi, ...) (" + videoFileExt + ")",
        trc("project", "Game media files") + " (*.roq,*.ea, ...) (" + gameMediaFileExt + ")",
        trc("project", "Streaming files") + " (*.rtsp,*.sdp, ...) (" + streamingFileExt + ")",
        trc("project", "Animation and image files") + " (*.gif, ...) (" + animationAndImageFileExt + ")",
        trc("project", "Raw files") + " (*.al,*.ul, ...) (" + rawFileExt + ")",
        trc("global", "All files") + " (*)"
    };

    io::path_t defaultDir = configuration()->lastOpenedProjectsPath();

    if (defaultDir.empty()) {
        defaultDir = configuration()->userProjectsPath();
    }

    if (defaultDir.empty()) {
        defaultDir = configuration()->defaultUserProjectsPath();
    }

    io::paths_t filePaths = interactive()->selectOpeningFilesSync(muse::trc("project",
                                                                            "Open"), defaultDir, filter,
                                                                  QFileDialog::HideNameFilterDetails);

    if (!filePaths.empty()) {
        configuration()->setLastOpenedProjectsPath(io::dirpath(filePaths.front()));
    }

    return filePaths;
}

IInteractive::Button ProjectActionsController::askAboutSavingProject(IAudacityProjectPtr project)
{
    std::string title;

    if (project->isNewlyCreated()) {
        title = muse::qtrc("project", "Do you want to save changes to the project before closing?").toStdString();
    } else {
        title = muse::qtrc("project", "Do you want to save changes to the project “%1” before closing?")
                .arg(project->displayName()).toStdString();
    }

    std::string body = muse::trc("project", "Your changes will be lost if you don’t save them.");

    IInteractive::Result result = interactive()->warningSync(title, body, interactive()->buttonDataList({
        IInteractive::Button::DontSave,
        IInteractive::Button::Cancel,
        IInteractive::Button::Save
    }), int(IInteractive::Button::Save), { IInteractive::Option::WithIcon },
                                                             muse::trc("project", "Unsaved changes"));

    return result.standardButton();
}

Ret ProjectActionsController::canSaveProject() const
{
    auto project = currentProject();
    if (!project) {
        LOGW() << "no current project";
        return make_ret(Err::NoProjectError);
    }

    return project->canSave();
}

bool ProjectActionsController::saveProject(SaveMode saveMode, SaveLocationType saveLocationType, bool force)
{
    if (m_isProjectSaving) {
        return false;
    }

    m_isProjectSaving = true;
    DEFER {
        m_isProjectSaving = false;
    };

    IAudacityProjectPtr project = currentProject();
    if (!project) {
        return false;
    }

    if (saveMode == SaveMode::Save && !project->isNewlyCreated() && saveLocationType == SaveLocationType::Undefined) {
        if (project->isCloudProject()) {
            return saveProjectAt(SaveLocation(SaveLocationType::Cloud, CloudProjectInfo { project->displayName() }));
        }

        return saveProjectAt(SaveLocation(SaveLocationType::Local));
    }

    //! TODO AU4
    RetVal<SaveLocation> response = openSaveProjectScenario()->askSaveLocation(project, saveMode, saveLocationType);
    if (!response.ret) {
        LOGE() << response.ret.toString();
        return false;
    }

    return saveProjectAt(response.val, saveMode, force);
}

bool ProjectActionsController::saveProjectAt(const SaveLocation& location, SaveMode saveMode, bool force)
{
    //! TODO AU4
    // if (!force) {
    //     Ret ret = canSaveProject();
    //     if (!ret) {
    //         ret = askIfUserAgreesToSaveProjectWithErrors(ret, location);
    //         if (!ret) {
    //             return ret;
    //         }
    //     }
    // }

    if (location.isLocal()) {
        return saveProjectLocally(location.localPath(), saveMode);
    }

    if (location.isCloud()) {
        const Ret ret = saveProjectToCloud(location.cloudInfo());
        if (!ret) {
            LOGE() << ret.toString();
        }
        return ret;
    }

    return false;
}

muse::Ret ProjectActionsController::openProject(const muse::io::path_t& path, const String& displayNameOverride,
                                                const String& projectId)
{
    //! NOTE This method is synchronous,
    //! but inside `multiwindowsProvider` there can be an event loop
    //! to wait for the responses from other instances, accordingly,
    //! the events (like user click) can be executed and this method can be called several times,
    //! before the end of the current call.
    //! So we ignore all subsequent calls until the current one completes.
    if (m_isProjectProcessing) {
        return make_ret(Ret::Code::InternalError);
    }
    m_isProjectProcessing = true;

    DEFER {
        m_isProjectProcessing = false;
    };

    //! Step 1. Take absolute path
    io::path_t actualPath = fileSystem()->absoluteFilePath(path);
    if (actualPath.empty()) {
        // We assume that a valid path has been specified to this method
        return make_ret(Ret::Code::UnknownError);
    }

    //! Step 2. If the project is already open in the current window, then just switch to showing the project
    if (isProjectOpened(actualPath)) {
        return openPageIfNeed(PROJECT_PAGE_URI);
    }

    //! Step 3. Check, if the project already opened in another window, then activate the window with the project
    if (multiwindowsProvider()->isProjectAlreadyOpened(actualPath)) {
        multiwindowsProvider()->activateWindowWithProject(actualPath);
        return make_ret(Ret::Code::Ok);
    }

    //! Step 4. Check, if a any project is already open in the current window,
    //! then create a new instance
    if (globalContext()->currentProject()) {
        QStringList args;
        args << actualPath.toQString();

        if (!displayNameOverride.isEmpty()) {
            args << "--project-display-name-override" << displayNameOverride;
        }
        multiwindowsProvider()->openNewWindow(args);
        return make_ret(Ret::Code::Ok);
    }

    //! Step 5. Check, if the project is a known cloud project, then open it through the cloud flow
    if (const auto record = cloudProjectsProvider()->projectRecordForPath(actualPath)) {
        return openCloudProject(actualPath, record->projectId);
    }

    //! Step 6. Open project in the current window
    return doOpenProject(actualPath);
}

IAudacityProjectPtr ProjectActionsController::createProjectInCurrentWindow()
{
    IAudacityProjectPtr project = std::make_shared<Audacity4Project>(iocContext());
    Ret ret = project->createNew();
    if (!ret) {
        LOGE() << ret.toString();
        const RetVal<io::path_t> fallbackTempDir = askFallbackTemporaryDir();
        if (!fallbackTempDir.ret) {
            return nullptr;
        }

        configuration()->setTemporaryDir(fallbackTempDir.val);
        project = std::make_shared<Audacity4Project>(iocContext());
        ret = project->createNew();
        if (!ret) {
            LOGE() << ret.toString();
            showTemporaryDirError();
            return nullptr;
        }
    }

    globalContext()->setCurrentProject(project);
    projectHistory()->init();

    return project;
}

RetVal<io::path_t> ProjectActionsController::askFallbackTemporaryDir() const
{
    const io::path_t defaultTempDir = configuration()->defaultTemporaryDir();
    if (configuration()->temporaryDir() == defaultTempDir) {
        showTemporaryDirError();
        return make_ret(Ret::Code::Cancel);
    }

    constexpr int useDefaultButton = int(IInteractive::Button::CustomButton) + 1;
    const IInteractive::ButtonDatas buttons {
        IInteractive::ButtonData(IInteractive::Button::Cancel, muse::trc("global", "Cancel")),
        IInteractive::ButtonData(useDefaultButton, muse::trc("project", "Use default location"), true)
    };

    const std::string title = muse::trc("project", "Could not create a new project");
    const std::string text = muse::mtrc("project", "The temporary files location is not accessible: %1\n\n"
                                                   "Use the default location instead? It can be changed later in Preferences.")
                             .arg(io::toNativeSeparators(configuration()->temporaryDir()).toString()).toStdString();
    const IInteractive::Result result = interactive()->warningSync(title, text, buttons, useDefaultButton,
                                                                   { IInteractive::Option::WithIcon }, title);
    if (!result.isButton(useDefaultButton)) {
        return make_ret(Ret::Code::Cancel);
    }

    return RetVal<io::path_t>::make_ok(defaultTempDir);
}

void ProjectActionsController::showTemporaryDirError() const
{
    interactive()->error(muse::trc("project", "Could not create a new project"),
                         muse::mtrc("project", "Make sure the temporary files location is accessible: %1")
                         .arg(io::toNativeSeparators(configuration()->temporaryDir()).toString()).toStdString());
}

Ret ProjectActionsController::openCloudProject(const io::path_t& localPath, const std::optional<std::string>& projectId,
                                               const std::optional<std::string>& snapshotId, bool forceOverwrite)
{
    if (!audioComService()->enabled()) {
        LOGE() << "Cloud support is not available";
        return make_ret(Ret::Code::NotSupported);
    }

    const std::string cloudProjectIdStr = projectId.value_or("");
    const std::string snapshotIdStr = snapshotId.value_or("");

    if (std::holds_alternative<au::au3cloud::Authorizing>(authorization()->authState().val)) {
        commandDispatcher()->dispatch(au3cloud::CLOUD_OPEN_URL_COMMAND, {
            { au3cloud::CLOUD_OPEN_URL_URL_PARAM,
              Val(cloudProjectOpenUrl(String::fromStdString(cloudProjectIdStr), String::fromStdString(snapshotIdStr))) },
        });
        return muse::make_ok();
    }

    if (!ensureAuthorization()) {
        return make_ret(Ret::Code::Cancel);
    }

    auto [openRet, progress] = audioComService()->openCloudProject(localPath, cloudProjectIdStr, snapshotIdStr, forceOverwrite);
    if (!openRet) {
        handleCloudOpenError(openRet, localPath, cloudProjectIdStr);
        return openRet;
    }

    if (!progress) {
        return make_ret(Ret::Code::UnknownError);
    }

    progress->finished().onReceive(this, [this, localPath, cloudProjectIdStr](const ProgressResult& result) {
        if (!result.ret) {
            handleCloudOpenError(result.ret, localPath, cloudProjectIdStr);
            return;
        }

        const io::path_t projectPath = !result.val.isNull() ? result.val.toPath() : localPath;
        doOpenProject(projectPath);

        resumeCloudSyncOfCurrentProject();
    });

    interactive()->showProgress(trc("project", "Syncing project from cloud…"), *progress);

    return make_ret(Ret::Code::Ok);
}

void ProjectActionsController::resumeCloudSyncOfCurrentProject()
{
    auto project = globalContext()->currentProject();
    if (!project) {
        return;
    }

    if (!ensureAuthorization()) {
        return;
    }

    auto [syncRet, syncProgress] = audioComService()->resumeProjectSync(project);
    if (!syncRet || !syncProgress || syncProgress->isCanceled()) {
        return;
    }

    syncProgress->finished().onReceive(this, [this](const ProgressResult& result) {
        if (!result.ret.success()) {
            handleCloudSaveError(result.ret);
            return;
        }

        const bool dismissable = false;
        toastService()->show(trc("global", "Success"),
                             trc("project",
                                 "All saved changes will now update to the cloud.\nYou can manage this file from your updated projects page on audio.com"),
                             muse::ui::IconCode::Code::TICK,
                             dismissable,
        {
            { trc("project", "Dismiss"), muse::toast::ToastActionCode::Dismiss },
            { trc("cloud", "View on audio.com"), muse::toast::ToastActionCode::Custom }
        }
                             ).onResolve(this, [this, url = result.val.toQString()](const muse::toast::ToastResult& toastResult) {
            if (toastResult.isCode(muse::toast::ToastActionCode::Custom)) {
                platformInteractive()->openUrl(url);
            }
        });
    });

    const bool dismissible = false;
    const bool showProgressInfo = true;
    toastService()->showWithProgress(
        trc("project", "Resuming sync to audio.com…"),
        {},
        syncProgress,
        muse::ui::IconCode::Code::CLOUD,
        dismissible,
    {
        { trc("project", "Dismiss"), muse::toast::ToastActionCode::Dismiss },
        //: Label of the button that cancels an upload to audio.com
        { trc("cloud", "Cancel upload"), muse::toast::ToastActionCode::Custom }
    },
        showProgressInfo
        ).onResolve(this, [this, progress = syncProgress](const muse::toast::ToastResult& toastResult) {
        if (toastResult.isCode(muse::toast::ToastActionCode::Custom)) {
            audioComService()->stopProjectSync();
            progress->cancel();
            //: Notification shown after the user cancelled an upload to audio.com
            toastService()->showWithTimeout(trc("cloud", "Upload cancelled"), {}, UPLOAD_CANCELLED_TOAST_TIMEOUT,
                                            muse::ui::IconCode::Code::CLOUD);
        }
    });
}

Ret ProjectActionsController::doOpenProject(const io::path_t& filePath)
{
    TRACEFUNC;

    RetVal<IAudacityProjectPtr> rv = loadProject(filePath);
    if (!rv.ret) {
        return rv.ret;
    }

    IAudacityProjectPtr project = rv.val;

    // Check if this is an autosave of a newly created project
    if (!project->isNewlyCreated() && !au::project::isAudacityUnsavedFile(project->path())) {
        recentFilesController()->prependRecentFile(makeRecentFile(project));
    }

    globalContext()->setCurrentProject(project);

#ifndef AU_LOAD_TIMETRACK
    const auto trackeditProject = project->trackeditProject();
    if (trackeditProject && trackeditProject->timeTrackFound()) {
        interactive()->infoSync(muse::trc("project/open", "Time Track not supported"),
                                muse::trc("project/open",
                                          "The project contains a time track, which is not yet supported in Audacity 4, and will need to be removed. This does not affect your original Audacity 3 project."),
        {
            muse::IInteractive::ButtonData(
                muse::IInteractive::Button::Ok, muse::trc("project/open", "OK"), false)
        });

        // When saving we do a full project rewrite
        // We need to save the project immediately to remove the time track from the project file and avoid showing this message repeatedly
        saveProject(SaveMode::Save);
    }
#endif

    projectHistory()->init();

    const Ret ret = openPageIfNeed(PROJECT_PAGE_URI);
    if (ret) {
        missingEffectChecker()->warnIfEffectsMissing();
    }

    return ret;
}

//! TODO AU4
// Ret ProjectActionsController::openAudacityUrl(const QUrl& url)
// {
//
//     if (url.host() == OPEN_PROJECT_URL_HOSTNAME) {
//         return openScoreFromMuseScoreCom(url);
//     }

//     return make_ret(Err::UnsupportedUrl);
// }

RetVal<IAudacityProjectPtr> ProjectActionsController::loadProject(const io::path_t& filePath)
{
    TRACEFUNC;

    //! TODO AU4
    // auto project = projectCreator()->newProject();
    // IF_ASSERT_FAILED(project) {
    //     return make_ret(Ret::Code::InternalError);
    // }
    IAudacityProjectPtr project = std::make_shared<Audacity4Project>(iocContext());

    //! TODO AU4
    // bool hasUnsavedChanges = project->hasUnsavedChanges();
    // io::path_t loadPath = hasUnsavedChanges ? project->autoSavePath(filePath) : filePath;

    const io::path_t loadPath = filePath;
    const std::string format = io::suffix(filePath);

    if (Ret result = loadWithFallback(project, loadPath, format); !result) {
        return result;
    }

    //! TODO AU4
    // if (hasUnsavedChanges) {
    //     //! NOTE: redirect the project to the original file path
    //     project->setPath(filePath);

    //     project->markAsUnsaved();
    // }

    // Mark project as newly created if it's an autosave of a new project
    if (project->isNewlyCreated()) {
        // Mark as newly created (this will be implemented if needed)
        // project->markAsNewlyCreated();
    }

    return RetVal<IAudacityProjectPtr>::make_ok(project);
}

Ret ProjectActionsController::loadWithFallback(const IAudacityProjectPtr& project,
                                               const muse::io::path_t& loadPath,
                                               const std::string& format)
{
    bool forceLoad = false;
    Ret result = project->load(loadPath, forceLoad, format);

    if (result || result.code() == static_cast<int>(Ret::Code::Cancel)) {
        return result;
    }

    forceLoad = shouldRetryLoadAfterError(result, loadPath);
    if (forceLoad) {
        result = project->load(loadPath, forceLoad, format);
    }

    return result;
}

bool ProjectActionsController::isProjectOpened(const muse::io::path_t& projectPath) const
{
    auto project = globalContext()->currentProject();
    if (!project) {
        return false;
    }

    LOGD() << "project->path: " << project->path() << ", check path: " << projectPath;
    if (project->path() == projectPath) {
        return true;
    }

    return false;
}

RecentFile ProjectActionsController::makeRecentFile(IAudacityProjectPtr project)
{
    RecentFile file;
    file.path = project->path();
    file.cloudRecord = project->cloudRecord();

    return file;
}

muse::Ret ProjectActionsController::clearRecentProjects()
{
    recentFilesController()->clearRecentFiles();
    return make_ok();
}

bool ProjectActionsController::shouldRetryLoadAfterError(const Ret& ret, const muse::io::path_t& filepath)
{
    if (ret) {
        return true;
    }
    warnProjectCannotBeOpened(ret, filepath);
    return false;
}

void ProjectActionsController::warnProjectCannotBeOpened(const Ret& ret, const muse::io::path_t& filepath) const
{
    const std::string title
        = ret.data<std::string>("title",
                                muse::mtrc("project", "Cannot read file %1")
                                .arg(io::toNativeSeparators(filepath).toString())
                                .toStdString());

    const std::string body
        = ret.data<std::string>("body", !ret.text().empty() ? ret.text() : muse::trc("project",
                                                                                     "An error occurred while reading this file."));

    // AudacityExceptionError during loading, usually means the project is corrupted, suggest running the recovery tool instead
    if (static_cast<Err>(ret.code()) != Err::AudacityExceptionError) {
        interactive()->error(title, body);
        return;
    }

    const int recoverBtn = static_cast<int>(IInteractive::Button::CustomButton);
    const IInteractive::ButtonDatas buttons {
        IInteractive::ButtonData(IInteractive::Button::Close, muse::trc("global", "Close")),
        IInteractive::ButtonData(recoverBtn, muse::trc("project", "Recover…"), true, false, IInteractive::ButtonRole::ApplyRole),
    };
    const std::string text = body + "\n\n"
                             + muse::trc("project",
                                         "Open the project recovery tool");
    const IInteractive::Result result = interactive()->errorSync(title, text, buttons, recoverBtn);
    if (result.isButton(recoverBtn)) {
        UriQuery query(PROJECT_RECOVERY_URI);
        query.addParam("projectPath", Val(filepath.toStdString()));
        interactive()->open(query);
    }
}

muse::Ret ProjectActionsController::shareAudio()
{
    if (!audioComService()->enabled()) {
        LOGE() << "Cloud support is not available";
        return make_ret(Ret::Code::NotSupported);
    }

    muse::UriQuery query(SAVE_TO_CLOUD_URI);
    query.addParam("formTitle", Val(trc("cloud", "Track title")));
    query.addParam("title", Val(trc("cloud", "Share audio")));
    query.addParam("actionText", Val(trc("cloud", "Share")));

    RetVal<Val> rv = interactive()->openSync(query);
    if (!rv.ret) {
        return rv.ret;
    }

    std::string title = rv.val.toQString().toStdString();
    if (title.empty()) {
        return make_ret(Ret::Code::Cancel);
    }

    auto [shareRet, progress] = audioComService()->shareAudio(title);
    if (!shareRet) {
        return shareRet;
    }

    if (!progress) {
        return make_ok();
    }

    const std::weak_ptr<muse::Progress> weakProgress = progress;
    progress->finished().onReceive(this, [this, weakProgress](const ProgressResult& result) {
        const muse::ProgressPtr sharing = weakProgress.lock();
        if (sharing && sharing->isCanceled()) {
            return;
        }

        if (result.ret.success()) {
            const bool dismissable = false;
            toastService()->show(trc("global", "Success"),
                                 trc("cloud", "Audio shared to audio.com"),
                                 muse::ui::IconCode::Code::TICK,
                                 dismissable,
            {
                { trc("global", "Dismiss"), muse::toast::ToastActionCode::Dismiss },
                { trc("cloud", "View on audio.com"), muse::toast::ToastActionCode::Custom }
            }
                                 ).onResolve(this, [this, url = result.val.toQString()](const muse::toast::ToastResult& toastResult) {
                if (toastResult.isCode(muse::toast::ToastActionCode::Custom)) {
                    platformInteractive()->openUrl(url);
                }
            });
        } else {
            handleCloudSaveError(result.ret);
        }
    });

    const bool dismissable = false;
    const bool showProgressInfo = true;
    toastService()->showWithProgress(
        trc("cloud", "Sharing audio to audio.com…"),
        {},
        progress,
        muse::ui::IconCode::Code::SHARE_AUDIO,
        dismissable,
    {
        { trc("global", "Dismiss"), muse::toast::ToastActionCode::Dismiss },
        //: Label of the button that cancels an upload to audio.com
        { trc("cloud", "Cancel upload"), muse::toast::ToastActionCode::Custom }
    },
        showProgressInfo
        ).onResolve(this, [this, progress = progress](const muse::toast::ToastResult& toastResult) {
        if (toastResult.isCode(muse::toast::ToastActionCode::Custom)) {
            progress->cancel();
            //: Notification shown after the user cancelled an upload to audio.com
            toastService()->showWithTimeout(trc("cloud", "Upload cancelled"), {}, UPLOAD_CANCELLED_TOAST_TIMEOUT,
                                            muse::ui::IconCode::Code::SHARE_AUDIO);
        }
    });

    return make_ok();
}

muse::Ret ProjectActionsController::openCloudAudioFile(const Params& params)
{
    const std::string audioId = params.at(PROJECT_AUDIO_ID_PARAM).toString();
    if (audioId.empty()) {
        return make_ret(Ret::Code::BadArgs);
    }

    auto [downloadRet, progress] = audioComService()->downloadAudioFile(audioId);
    if (!downloadRet) {
        handleCloudAudioOpenError(downloadRet);
        return downloadRet;
    }

    if (!progress) {
        return make_ok();
    }

    progress->finished().onReceive(this, [this](const ProgressResult& result) {
        if (!result.ret) {
            handleCloudAudioOpenError(result.ret);
            return;
        }

        const auto localPath = result.val.toQString();
        const auto project = globalContext()->currentProject();
        if (project) {
            QStringList args;
            args << "--session-type" << "start-with-new";
            args << "--import-media-file" << localPath;
            args << "--remove-media-after-import";
            multiwindowsProvider()->openNewWindow(args);
            return;
        }

        auto newproject = createProjectInCurrentWindow();
        if (!newproject) {
            return;
        }

        const auto importRet = newproject->import(muse::io::paths_t { localPath });
        fileSystem()->remove(localPath);
        if (!importRet) {
            LOGE() << importRet.toString();
            return;
        }

        openPageIfNeed(PROJECT_PAGE_URI);
    });

    interactive()->showProgress(muse::trc("cloud", "Downloading audio from cloud…"), *progress);

    return make_ok();
}

muse::Ret ProjectActionsController::updateCloudAudioPreview(const Params& params)
{
    const std::string projectId = params.at(PROJECT_ID_PARAM).toString();

    auto project = currentProject();

    bool isCurrentProject = false;
    if (project) {
        isCurrentProject = projectId.empty()
                           ? project->isCloudProject()
                           : project->cloudRecord() && project->cloudRecord()->projectId == projectId;
    }

    if (!isCurrentProject) {
        if (projectId.empty()) {
            return make_ret(Ret::Code::BadArgs);
        }

        std::optional<muse::io::path_t> localPath;
        if (const auto record = cloudProjectsProvider()->projectRecordForId(projectId); record&& !record->localPath.empty()) {
            localPath = record->localPath;
        }

        if (localPath && dispatchAudioPreviewToWindowWithProject(*localPath, projectId)) {
            return make_ok();
        }

        downloadCloudProject(projectId, localPath.value_or(muse::io::path_t {}), [this](IAudacityProjectPtr downloaded) {
            doUpdateCloudAudioPreview(downloaded, [downloaded]() { downloaded->close(); });
        });
        return make_ok();
    }

    if (project->hasUnsavedChanges()) {
        const IInteractive::Result result = interactive()->warningSync(
            trc("cloud", "The project must be saved before updating the audio preview"),
            trc("cloud", "Save your changes to continue, or cancel the update."),
            interactive()->buttonDataList({ IInteractive::Button::Cancel, IInteractive::Button::Save }),
            int(IInteractive::Button::Save),
            { IInteractive::Option::WithIcon },
            trc("cloud", "Unsaved changes"));

        if (result.standardButton() != IInteractive::Button::Save) {
            return make_ret(Ret::Code::Cancel);
        }
    }

    return saveProjectToCloud(CloudProjectInfo { project->displayName() }, CloudSaveMode::NormalUpdate, [this, project]() {
        doUpdateCloudAudioPreview(project);
    });
}

void ProjectActionsController::doUpdateCloudAudioPreview(const IAudacityProjectPtr& project, const std::function<void()>& onFinished)
{
    auto [ret, progress] = audioComService()->updateAudioPreview(project);
    if (!ret) {
        if (onFinished) {
            onFinished();
        }

        //: Title of an error dialog shown when generating the audio preview fails
        interactive()->error(trc("cloud", "Generate audio preview"), ret.text());
        return;
    }

    if (!progress) {
        if (onFinished) {
            onFinished();
        }

        return;
    }

    progress->finished().onReceive(this, [this, onFinished](const ProgressResult& result) {
        async::Async::call(this, [this, onFinished, result]() {
            if (onFinished) {
                onFinished();
            }

            if (result.ret.success()) {
                const std::string url = result.val.toString();
                if (url.empty()) {
                    LOGE() << "Cannot open cloud project page: empty URL";
                    return;
                }

                platformInteractive()->openUrl(url);
                return;
            }

            if (result.ret.code() == static_cast<int>(au::au3cloud::Err::AudioPreviewUpToDate)) {
                interactive()->info(trc("cloud", "Audio preview is up to date"),
                                    trc("cloud", "The audio preview already matches the latest saved version of this project."));
                return;
            }

            if (result.ret.code() != static_cast<int>(Ret::Code::Cancel)) {
                interactive()->error(trc("cloud", "Generate audio preview"), result.ret.text());
            }
        });
    });

    interactive()->showProgress(trc("cloud", "Updating cloud audio preview…"), *progress);
}

void ProjectActionsController::downloadCloudProject(const std::string& projectId, const muse::io::path_t& localPath,
                                                    std::function<void(IAudacityProjectPtr)> onSuccess)
{
    auto [ret, progress] = audioComService()->openCloudProject(localPath, projectId);
    if (!ret) {
        interactive()->error(trc("cloud", "Generate audio preview"), ret.text());
        return;
    }

    if (!progress) {
        return;
    }

    progress->finished().onReceive(this, [this, localPath, onSuccess](const ProgressResult& result) {
        async::Async::call(this, [this, localPath, onSuccess, result]() {
            if (!result.ret) {
                if (result.ret.code() != static_cast<int>(Ret::Code::Cancel)
                    && result.ret.code() != static_cast<int>(au::au3cloud::Err::OpenProjectCancelled)) {
                    interactive()->error(trc("cloud", "Generate audio preview"), result.ret.text());
                }
                return;
            }

            const muse::io::path_t projectPath = !result.val.isNull() ? result.val.toPath() : localPath;
            if (projectPath.empty()) {
                interactive()->error(trc("cloud", "Generate audio preview"),
                                     trc("cloud", "Could not determine the local path of the downloaded project"));
                return;
            }

            const RetVal<IAudacityProjectPtr> loaded = loadProject(projectPath);
            if (!loaded.ret) {
                interactive()->error(trc("cloud", "Generate audio preview"), loaded.ret.text());
                return;
            }

            if (onSuccess) {
                onSuccess(loaded.val);
            }
        });
    });

    interactive()->showProgress(trc("project", "Syncing project from cloud…"), *progress);
}

bool ProjectActionsController::dispatchAudioPreviewToWindowWithProject(const muse::io::path_t& projectPath, const std::string& projectId)
{
    for (const auto& ctx : application()->contexts()) {
        if (ctx == iocContext()) {
            continue;
        }

        auto ctxGlobalContext = muse::modularity::ioc(ctx)->resolve<au::context::IGlobalContext>("project");
        if (!ctxGlobalContext) {
            continue;
        }

        auto project = ctxGlobalContext->currentProject();
        if (!project || project->path() != projectPath) {
            continue;
        }

        auto ctxDispatcher = muse::modularity::ioc(ctx)->resolve<muse::rcommand::ICommandDispatcher>("project");
        IF_ASSERT_FAILED(ctxDispatcher) {
            return false;
        }

        if (auto window = muse::modularity::ioc(ctx)->resolve<muse::ui::IMainWindow>("project")) {
            window->requestShowOnFront();
        }

        ctxDispatcher->dispatch(PROJECT_UPDATE_CLOUD_AUDIO_PREVIEW_FOR_PROJECT_COMMAND, { { PROJECT_ID_PARAM, Val(projectId) } });

        return true;
    }

    return false;
}

muse::Ret ProjectActionsController::exportAudio()
{
    if (audioComService()->enabled() && exportConfiguration()->askExportLocationType()) {
        muse::UriQuery query(ASK_LOCATION_TYPE_URI);
        query.addParam("purpose", Val(std::string("export")));
        query.addParam("askAgain", Val(true));

        RetVal<Val> rv = interactive()->openSync(query);
        if (!rv.ret) {
            return rv.ret;
        }

        QVariantMap vals = rv.val.toQVariant().toMap();
        exportConfiguration()->setAskExportLocationType(vals["askAgain"].toBool());

        if (static_cast<SaveLocationType>(vals["locationType"].toInt()) == SaveLocationType::Cloud) {
            return shareAudio();
        }
    }

    interactive()->open(EXPORT_URI);
    return make_ok();
}

muse::Ret ProjectActionsController::exportLabels(const Params& params)
{
    muse::UriQuery query(EXPORT_LABELS_URI);

    const trackedit::TrackId trackId = params.at(PROJECT_TRACK_ID_PARAM, Val(static_cast<int64_t>(-1))).toInt64();
    query.addParam("trackId", Val(trackId));

    interactive()->open(query);
    return make_ok();
}

au::trackedit::TrackId ProjectActionsController::findTargetMidiTrack(const Params& params) const
{
    const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return trackedit::INVALID_TRACK;
    }

    const auto isMidiTrack = [&prj](trackedit::TrackId id) {
        if (id == trackedit::INVALID_TRACK) {
            return false;
        }
        const auto track = prj->track(id);
        return track && track->type == trackedit::TrackType::Midi;
    };

    const trackedit::TrackId paramTrackId = params.at(PROJECT_TRACK_ID_PARAM, Val(static_cast<int64_t>(-1))).toInt64();
    if (isMidiTrack(paramTrackId)) {
        return paramTrackId;
    }

    for (const trackedit::TrackId id : selectionController()->selectedTracks()) {
        if (isMidiTrack(id)) {
            return id;
        }
    }

    for (const trackedit::Track& track : prj->trackList()) {
        if (track.type == trackedit::TrackType::Midi) {
            return track.id;
        }
    }

    return trackedit::INVALID_TRACK;
}

muse::Ret ProjectActionsController::exportMIDI(const Params& params)
{
    const trackedit::TrackId trackId = findTargetMidiTrack(params);
    if (trackId == trackedit::INVALID_TRACK) {
        interactive()->error(muse::trc("project", "Export MIDI"), muse::trc("project", "There are no MIDI tracks to export."));
        return make_ok();
    }

    const auto prj = globalContext()->currentTrackeditProject();
    const auto track = prj ? prj->track(trackId) : std::nullopt;
    std::string baseName = track ? track->title.toStdString() : "midi";
    for (char& c : baseName) {
        if (c == '/' || c == '\\') {
            c = '_';
        }
    }

    muse::io::path_t defaultDir = configuration()->lastOpenedProjectsPath();
    if (defaultDir.empty()) {
        defaultDir = configuration()->userProjectsPath();
    }
    const muse::io::path_t defaultPath = defaultDir.empty()
                                         ? muse::io::path_t(baseName + ".mid")
                                         : muse::io::path_t(defaultDir.toStdString() + "/" + baseName + ".mid");

    std::vector<std::string> filter {
        muse::trc("project", "MIDI files") + " (*.mid *.midi)",
        muse::trc("project", "All files") + " (*)"
    };

    auto promise = interactive()->selectSavingFile(muse::trc("project", "Export MIDI"), defaultPath, filter);
    promise.onResolve(this, [this, trackId](const muse::io::path_t& path) {
        if (path.empty()) {
            return;
        }
        std::string filePath = path.toStdString();
        auto endsWithIgnoreCase = [](const std::string& str, const std::string& suffix) {
            if (str.size() < suffix.size()) {
                return false;
            }
            for (size_t i = 0; i < suffix.size(); ++i) {
                const char a = str[str.size() - suffix.size() + i];
                const char b = suffix[i];
                if (std::tolower(static_cast<unsigned char>(a)) != std::tolower(static_cast<unsigned char>(b))) {
                    return false;
                }
            }
            return true;
        };
        if (!endsWithIgnoreCase(filePath, ".mid") && !endsWithIgnoreCase(filePath, ".midi")) {
            filePath += ".mid";
        }

        const muse::Ret ret = trackeditInteraction()->exportMidiTrack(trackId, filePath);
        if (!ret.success()) {
            interactive()->error(muse::trc("project", "Export MIDI"),
                                 ret.text().empty() ? muse::trc("project", "Could not export the MIDI file.") : ret.text());
        }
    }).onReject(this, [](int, const std::string&) {
        // Dialog cancelled
    });

    return make_ok();
}

muse::Ret ProjectActionsController::importMIDI(const Params& params)
{
    if (!globalContext()->currentProject()) {
        return make_ret(Ret::Code::NotSupported);
    }

    if (params.contains(PROJECT_FILES_PARAM)) {
        muse::io::paths_t filePaths;
        for (const Val& file : params.at(PROJECT_FILES_PARAM).toList()) {
            const io::path_t path = file.toPath();
            if (!path.empty()) {
                filePaths.push_back(fileSystem()->absoluteFilePath(path).empty() ? path : fileSystem()->absoluteFilePath(path));
            }
        }
        importMidiFilePaths(filePaths);
        return make_ok();
    }

    muse::io::path_t defaultDir = configuration()->lastOpenedProjectsPath();
    if (defaultDir.empty()) {
        defaultDir = configuration()->userProjectsPath();
    }

    std::vector<std::string> filter {
        muse::trc("project", "MIDI files") + " (*.mid *.midi)",
        muse::trc("project", "All files") + " (*)"
    };

    auto promise = interactive()->selectOpeningFiles(muse::trc("project", "Import MIDI"), defaultDir, filter);
    promise.onResolve(this, [this](const muse::io::paths_t& paths) {
        importMidiFilePaths(paths);
    }).onReject(this, [](int, const std::string&) {
        // Dialog cancelled
    });

    return make_ok();
}

void ProjectActionsController::importMidiFilePaths(const muse::io::paths_t& filePaths)
{
    for (const muse::io::path_t& path : filePaths) {
        if (path.empty()) {
            continue;
        }
        const muse::RetVal<trackedit::TrackId> result = trackeditInteraction()->importMidiTrack(path.toStdString());
        if (!result.ret.success()) {
            interactive()->error(muse::trc("project", "Import MIDI"),
                                 muse::mtrc("project", "Could not open MIDI file: %1").arg(path.toString()).toStdString());
        } else {
            configuration()->setLastOpenedProjectsPath(muse::io::dirpath(path));
        }
    }
}

void ProjectActionsController::undo()
{
    NOT_IMPLEMENTED;
}

void ProjectActionsController::redo()
{
    NOT_IMPLEMENTED;
}

muse::Ret ProjectActionsController::openPageIfNeed(muse::Uri pageUri)
{
    if (interactive()->isOpened(pageUri).val) {
        return muse::make_ret(muse::Ret::Code::Ok);
    }

    interactive()->open(pageUri);
    return muse::make_ok();
}

muse::Ret ProjectActionsController::openCustomFFmpegOptions()
{
    interactive()->open(CUSTOM_FFMPEG_OPTIONS);
    return make_ok();
}

muse::Ret ProjectActionsController::openMetadataDialog()
{
    interactive()->open(METADATA_DIALOG_URI);
    return make_ok();
}

muse::Ret ProjectActionsController::openCustomMapping()
{
    interactive()->open(CUSTOM_MAPPING);
    return make_ok();
}

muse::Ret ProjectActionsController::ensureAuthorization()
{
    return authorization()->ensureAuthorized(iocContext());
}

void ProjectActionsController::handleCloudOpenError(const muse::Ret& error, const io::path_t& localPath,
                                                    const std::string& cloudProjectId)
{
    const auto ret = openSaveProjectScenario()->showCloudOpenError(error, localPath);

    std::optional<muse::Ret> retryRet;

    switch (ret.code()) {
    case IOpenSaveProjectScenario::RET_CODE_OPEN_LOCAL:
        doOpenProject(localPath);
        break;
    case IOpenSaveProjectScenario::RET_CODE_SAVE_LOCALLY_AND_REMOVE_CACHE: {
        const auto openRet = doOpenProject(localPath);
        if (!openRet) {
            LOGE() << openRet.toString();
            break;
        }

        IAudacityProjectPtr project = currentProject();
        if (!project) {
            break;
        }

        const auto askRet = openSaveProjectScenario()->askLocalPath(project, SaveMode::Save);
        if (!askRet.ret || askRet.val.empty()) {
            break;
        }

        const auto deleteRet = audioComService()->deleteCloudProject(localPath);
        if (!deleteRet) {
            LOGW() << deleteRet.toString();
        }

        const auto newPath = askRet.val;
        if (!saveProjectLocally(newPath, SaveMode::Save)) {
            break;
        }

        if (newPath != localPath) {
            const auto removeRet = fileSystem()->remove(localPath);
            if (!removeRet) {
                LOGW() << removeRet.toString();
            }
        }
        break;
    }
    case IOpenSaveProjectScenario::RET_CODE_SAVE_TO_CLOUD: {
        const auto openRet = doOpenProject(localPath);
        if (!openRet) {
            LOGE() << openRet.toString();
            break;
        }

        IAudacityProjectPtr project = currentProject();
        if (!project) {
            break;
        }

        const auto deleteRet = audioComService()->deleteCloudProject(localPath);
        if (!deleteRet) {
            LOGW() << deleteRet.toString();
        }
        const auto saveRet = saveProjectToCloud(CloudProjectInfo { project->displayName() }, CloudSaveMode::CreateNew);
        if (!saveRet) {
            LOGE() << saveRet.toString();
        }
        break;
    }
    case IOpenSaveProjectScenario::RET_CODE_OPEN_CLOUD_FORCE:
        retryRet = openCloudProject(localPath, {}, {}, true);
        break;
    case IOpenSaveProjectScenario::RET_CODE_LOAD_LATEST_SYNCED:
        retryRet = openCloudProject(localPath, cloudProjectId, {}, true);
        break;
    case IOpenSaveProjectScenario::RET_CODE_OPEN_ON_AUDIOCOM:
        if (!cloudProjectId.empty()) {
            platformInteractive()->openUrl(audioComService()->getCloudProjectPage(cloudProjectId));
        }
        break;
    default:
        break;
    }

    if (retryRet.has_value() && retryRet.value().success()) {
        return;
    }

    if (globalContext()->currentProject()) {
        return;
    }

    //! NOTE No project ended up open.
    //! Close the window if multiple opened or go to home page
    if (multiwindowsProvider()->windowCount() > 1) {
        mainWindow()->qWindow()->close();
        return;
    }

    openPageIfNeed(HOME_PAGE_URI);
}

void ProjectActionsController::handleCloudSaveError(const muse::Ret& error)
{
    IAudacityProjectPtr project = currentProject();
    if (!project) {
        return;
    }

    const auto ret = openSaveProjectScenario()->showCloudSaveError(error);

    switch (ret.code()) {
    case IOpenSaveProjectScenario::RET_CODE_SAVE_LOCALLY: {
        const auto askRet = openSaveProjectScenario()->askLocalPath(project, SaveMode::Save);
        if (!askRet.ret || askRet.val.empty()) {
            break;
        }
        saveProjectLocally(askRet.val, SaveMode::Save);
        break;
    }
    case IOpenSaveProjectScenario::RET_CODE_SAVE_LOCALLY_AND_REMOVE_CACHE: {
        const auto oldPath = project->path();
        const auto askRet = openSaveProjectScenario()->askLocalPath(project, SaveMode::Save);
        if (!askRet.ret || askRet.val.empty()) {
            break;
        }

        const auto deleteRet = audioComService()->deleteCloudProject(oldPath);
        if (!deleteRet) {
            LOGW() << deleteRet.toString();
        }

        const auto newPath = askRet.val;
        if (!saveProjectLocally(newPath, SaveMode::Save)) {
            break;
        }

        if (newPath != oldPath) {
            const auto removeRet = fileSystem()->remove(oldPath);
            if (!removeRet) {
                LOGW() << removeRet.toString();
            }
        }
        break;
    }
    case IOpenSaveProjectScenario::RET_CODE_SAVE_TO_CLOUD: {
        const auto deleteRet = audioComService()->deleteCloudProject(project->path());
        if (!deleteRet) {
            LOGW() << deleteRet.toString();
        }
        const auto saveRet = saveProjectToCloud(CloudProjectInfo { project->displayName() }, CloudSaveMode::CreateNew);
        if (!saveRet) {
            LOGE() << saveRet.toString();
        }
    }
    break;
    case IOpenSaveProjectScenario::RET_CODE_SAVE_TO_CLOUD_FORCE: {
        const auto saveRet = saveProjectToCloud(CloudProjectInfo { project->displayName() }, CloudSaveMode::ForceOverwrite);
        if (!saveRet) {
            LOGE() << saveRet.toString();
        }
        break;
    }
    case IOpenSaveProjectScenario::RET_CODE_CLOSE_AND_OPEN_CLOUD_FORCE: {
        const io::path_t localPath = project->path();
        if (doCloseOpenedProject(false)) {
            openCloudProject(localPath, {}, {}, true);
        }
        break;
    }
    default:
        break;
    }
}

void ProjectActionsController::handleCloudAudioOpenError(const muse::Ret& error)
{
    openSaveProjectScenario()->showCloudAudioOpenError(error);
}
