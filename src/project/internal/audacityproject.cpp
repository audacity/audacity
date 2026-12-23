#include "audacityproject.h"

#include "framework/global/defer.h"
#include "framework/global/log.h"
#include "framework/global/io/fileinfo.h"
#include "framework/global/io/ioretcodes.h"
#include "framework/global/io/path.h"
#include "framework/global/stringutils.h"

#include "project/projecterrors.h"

using namespace muse;
using namespace au::project;
using namespace au::trackedit;
using namespace au::projectscene;

static QString projectDefaultTitle()
{
    return muse::qtrc("project", "Untitled project");
}

Ret Audacity4Project::createNew()
{
    m_au3Project = au3ProjectCreator()->create(iocContext());
    if (!m_au3Project->open()) {
        return muse::make_ret(static_cast<Ret::Code>(au::project::Err::NoProjectError));
    }
    setPath(m_au3Project->getFileName());
    m_trackeditProject = trackeditProjectCreator()->create(m_au3Project);
    m_isNewlyCreated = true;
    m_viewState = viewStateCreator()->createViewState(m_au3Project);
    setupProjectNotifications();

    return muse::make_ret(Ret::Code::Ok);
}

muse::Ret Audacity4Project::load(const muse::io::path_t& path, const bool forceMode, const std::string& format_)
{
    TRACEFUNC;

    const std::string format = format_.empty() ? io::suffix(path) : format_;

    LOGD() << "try load: " << path << ", format: " << format;

    //setupProject();
    setPath(path);

    //! TODO AU4
    // if (!isAudacityFile(format)) {
    //     Ret ret = doImport(path, forceMode);
    //     if (ret) {
    //         listenIfNeedSaveChanges();
    //     }

    //     return ret;
    // }

    Ret ret = doLoad(path, forceMode, format);
    if (!ret) {
        LOGE() << "failed load, err: " << ret.toString();
        return ret;
    }

    //! TODO AU4
    // listenIfNeedSaveChanges();

    return ret;
}

Ret Audacity4Project::importIntoTrack(const muse::io::path_t& filePath,
                                      trackedit::TrackId dstTrackId,
                                      muse::secs_t startTime)
{
    const std::string importInfo = muse::qtrc("project", "Imported file “%1”?")
                                   .arg(filePath.toString()).toStdString();
    Ret ok = doImportIntoTrack(filePath, dstTrackId, startTime);

    if (ok) {
        //: Name of the undo history entry created by importing files
        projectHistory()->pushHistoryState(importInfo, muse::trc("project", "Import"));
    }

    return ok;
}

Ret Audacity4Project::importIntoTracks(const std::vector<muse::io::path_t>& filePaths,
                                       const std::vector<trackedit::TrackId>& dstTrackIds,
                                       muse::secs_t startTime)
{
    IF_ASSERT_FAILED(filePaths.size() == dstTrackIds.size()) {
        return muse::make_ret(Ret::Code::InternalError);
    }

    muse::Ret ret = muse::make_ret(Ret::Code::Ok);
    bool anyImported = false;
    for (size_t i = 0; i < filePaths.size(); ++i) {
        Ret ok = doImportIntoTrack(filePaths.at(i), dstTrackIds.at(i), startTime);
        if (ok) {
            anyImported = true;
        } else {
            ret = muse::make_ret(Ret::Code::InternalError);
        }
    }

    if (anyImported) {
        projectHistory()->pushHistoryState(muse::trc("project", "Imported multiple files"), muse::trc("project", "Import"));
    }

    return ret;
}

Ret Audacity4Project::import(const muse::io::path_t& path, const bool forceMode)
{
    const std::string importInfo = muse::qtrc("project", "Imported file “%1”?")
                                   .arg(path.toString()).toStdString();

    Ret ok = doImport(path, forceMode);
    if (ok) {
        projectHistory()->pushHistoryState(importInfo, muse::trc("project", "Import"));
    }

    return ok;
}

Ret Audacity4Project::import(const std::vector<muse::io::path_t>& paths, bool forceMode)
{
    std::vector<muse::io::path_t> failedPaths;
    std::string failureText;
    bool cancelled = false;
    bool anyImported = false;
    for (const auto& path: paths) {
        const Ret ret = doImport(path, forceMode);
        if (ret) {
            anyImported = true;
        } else if (ret.code() == static_cast<int>(Ret::Code::Cancel)) {
            cancelled = true;
        } else {
            failedPaths.push_back(path);
            failureText = ret.text().empty() ? path.toStdString() : ret.text();
        }
    }

    if (anyImported) {
        projectHistory()->pushHistoryState(muse::trc("project", "Imported multiple files"), muse::trc("project", "Import"));
    }

    if (failedPaths.size() > 1) {
        std::vector<std::string> names;
        for (const auto& path : failedPaths) {
            names.push_back(io::filename(path).toStdString());
        }
        failureText = muse::strings::join(names, "\n");
    }

    if (!failedPaths.empty()) {
        return muse::make_ret(Ret::Code::InternalError, failureText);
    }

    return cancelled ? muse::make_ret(Ret::Code::Cancel) : muse::make_ret(Ret::Code::Ok);
}

muse::Ret Audacity4Project::doLoad(const io::path_t& path, const bool forceMode, const std::string& format)
{
    muse::Ret ret = muse::make_ret(Ret::Code::Ok);
    TRACEFUNC;

    UNUSED(forceMode);
    UNUSED(format);

    if (!io::FileInfo::exists(path)) {
        LOGE() << "file does not exist at path: \"" << path << "\"";
        return make_ret(Err::ProjectFileNotFound, path);
    }

    m_au3Project = au3ProjectCreator()->create(iocContext());
    ret = m_au3Project->load(path);
    if (!ret) {
        LOGE() << "Failed load:" << path;
        return ret;
    }

    LOGI() << "success loaded au3 project: " << m_au3Project->title();

    m_trackeditProject = trackeditProjectCreator()->create(m_au3Project);

    m_viewState = viewStateCreator()->createViewState(m_au3Project);
    setupProjectNotifications();

    // For restored never-saved projects, ensure proper initialization
    // by calling reload() to trigger tracksChanged notifications.
    // This fixes issues with recording in restored projects.
    if (m_au3Project->isRecovered()) {
        m_trackeditProject->reload();

        if (m_au3Project->isTemporary()) {
            m_isNewlyCreated = true;
            LOGD() << "[project] Restored never-saved project, marked as newly created";
        }
    }

    return ret;
}

void Audacity4Project::setupProjectNotifications()
{
    m_au3Project->projectChanged().onNotify(this, [this]() {
        m_displayNameChanged.notify();
        setNeedSave(true);
    }, muse::async::Asyncable::Mode::SetReplace);

    globalContext()->isRecordingChanged().onNotify(this, [this]() {
        m_needSaveNotification.notify();
    }, muse::async::Asyncable::Mode::SetReplace);
}

Ret Audacity4Project::doImport(const muse::io::path_t& path, const bool forceMode) const
{
    TRACEFUNC;

    UNUSED(forceMode);

    if (!m_au3Project) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    const Ret ret = importer()->import(path);
    m_trackeditProject->reload();

    return ret;
}

Ret Audacity4Project::doImportIntoTrack(const muse::io::path_t& path, trackedit::TrackId dstTrackId, muse::secs_t startTime)
{
    TRACEFUNC;

    if (!m_au3Project) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    const bool ok = importer()->importIntoTrack(path, dstTrackId, startTime);
    m_trackeditProject->reload();

    return ok ? muse::make_ret(Ret::Code::Ok) : muse::make_ret(Ret::Code::InternalError);
}

void Audacity4Project::close()
{
    m_isSavingOrClosing = true;

    m_aboutCloseBegin.notify();
    clipboard()->clearTrackData();
    m_au3Project->close();
    m_aboutCloseEnd.notify();
}

muse::async::Notification Audacity4Project::aboutCloseBegin() const
{
    return m_aboutCloseBegin;
}

muse::async::Notification Audacity4Project::aboutCloseEnd() const
{
    return m_aboutCloseEnd;
}

QString Audacity4Project::displayName() const
{
    if (isNewlyCreated()) {
        if (m_path.empty()) {
            QString workTitle = QString::fromStdString(m_au3Project->title());
            if (workTitle.isEmpty()) {
                return projectDefaultTitle();
            }
            return workTitle;
        }
        return io::filename(m_path).toQString();
    }

    //! TODO AU4
    // if (isCloudProject()) {
    //     return m_cloudRecord.name;
    // }

    return io::filename(m_path, false /*isSuffixInteresting*/).toQString();
}

muse::async::Notification Audacity4Project::displayNameChanged() const
{
    return m_displayNameChanged;
}

void Audacity4Project::setPath(const io::path_t& path)
{
    if (m_path == path) {
        return;
    }

    m_path = path;
    m_pathChanged.notify();

    const bool isCloud = isCloudProject();
    if (m_isCloudProject != isCloud) {
        m_isCloudProject = isCloud;
        m_isCloudProjectChanged.notify();
    }
}

bool Audacity4Project::isNewlyCreated() const
{
    return m_isNewlyCreated;
}

bool Audacity4Project::isImported() const
{
    return m_isImported;
}

bool Audacity4Project::isCloudProject() const
{
    return cloudProjectsProvider()->projectRecordForPath(m_path).has_value();
}

muse::async::Notification Audacity4Project::isCloudProjectChanged() const
{
    return m_isCloudProjectChanged;
}

const std::optional<CloudProjectRecord> Audacity4Project::cloudRecord() const
{
    return cloudProjectsProvider()->projectRecordForPath(m_path);
}

String Audacity4Project::title() const
{
    return String::fromStdString(m_au3Project->title());
}

ValNt<bool> Audacity4Project::needSave() const
{
    ValNt<bool> needSave;

    if (m_au3Project) {
        needSave.val = m_au3Project->hasUnsavedChanges();

        if (m_isNewlyCreated) {
            needSave.val = true;
        }

        if (globalContext()->isRecording()) {
            needSave.val = true;
        }
    } else {
        needSave.val = false;
    }

    needSave.notification = m_needSaveNotification;
    return needSave;
}

Ret Audacity4Project::canSave() const
{
    //! TODO AU4
    // if (!m_masterNotation->hasParts()) {
    //     return make_ret(Err::NoPartsError);
    // }

    // Ret ret = m_engravingProject->checkCorrupted();
    // if (!ret) {
    //     Err errorCode = m_engravingProject->isCorruptedUponLoading() ? Err::CorruptionUponOpeningError : Err::CorruptionError;
    //     ret.setCode(static_cast<int>(errorCode));
    // }

    // return ret;
    return true;
}

bool Audacity4Project::needAutoSave() const
{
    return m_needAutoSave;
}

void Audacity4Project::setNeedAutoSave(bool val)
{
    LOGD() << "[project] setNeedAutoSave: " << val;
    m_needAutoSave = val;
}

bool Audacity4Project::hasUnsavedChanges()
{
    return needSave().val;
}

Ret Audacity4Project::save(const muse::io::path_t& path, SaveMode saveMode)
{
    TRACEFUNC;

    if (m_isSavingOrClosing) {
        return make_ret(Ret::Code::Busy);
    }

    m_isSavingOrClosing = true;
    DEFER {
        m_isSavingOrClosing = false;
    };

    switch (saveMode) {
    case SaveMode::Save:
    case SaveMode::SaveAs:
    case SaveMode::SaveCopy: {
        muse::io::path_t savePath = path;
        if (savePath.empty()) {
            IF_ASSERT_FAILED(!m_path.empty()) {
                return false;
            }

            savePath = m_path;
        }

        Ret ret = saveProject(savePath);
        if (ret) {
            if (saveMode != SaveMode::SaveCopy) {
                markAsSaved(savePath);
            }
        }

        return ret;
    }
    case SaveMode::SaveSelection:
        return make_ret(Err::UnknownError);
    }

    return make_ret(Err::UnknownError);
}

Ret Audacity4Project::autoSave()
{
    TRACEFUNC;

    if (!m_au3Project) {
        return make_ret(Ret::Code::UnknownError);
    }

    return m_au3Project->autoSave();
}

Ret Audacity4Project::saveProject(const muse::io::path_t& path, bool generateBackup, bool createThumbnail)
{
    return doSave(path, generateBackup, createThumbnail);
}

Ret Audacity4Project::doSave(const muse::io::path_t& savePath, bool generateBackup, bool createThumbnail)
{
    TRACEFUNC;

    UNUSED(generateBackup);

    if ((fileSystem()->exists(savePath) && !fileSystem()->isWritable(savePath))) {
        LOGE() << "failed save, not writable path: " << savePath;
        return make_ret(io::Err::FSWriteError);
    }

    if (savePath.empty()) {
        LOGE() << "failed save, path is empty";
        return make_ret(io::Err::FSNotExist);
    }

    if (createThumbnail) {
        std::optional<std::vector<uint8_t> > pngData = thumbnailCreator()->createThumbnail();
        if (!pngData.has_value()) {
            LOGE() << "Failed to create thumbnail for: " << savePath;
        } else {
            m_au3Project->saveThumbnail(std::move(pngData).value());
        }
    }

    auto ret = m_au3Project->save(savePath);
    if (!ret) {
        return make_ret(Ret::Code::UnknownError);
    }

    return muse::make_ok();

    //! TODO AU4
    // QString targetContainerPath = engraving::containerPath(path).toQString();
    // muse::io::path_t targetMainFilePath = engraving::mainFilePath(path);
    // muse::io::path_t targetMainFileName = engraving::mainFileName(path);
    // QString savePath = targetContainerPath + "_saving";

    // // Step 1: check writable
    // {
    //     if ((fileSystem()->exists(savePath) && !fileSystem()->isWritable(savePath))
    //         || (fileSystem()->exists(targetContainerPath) && !fileSystem()->isWritable(targetContainerPath))) {
    //         LOGE() << "failed save, not writable path: " << targetContainerPath;
    //         return make_ret(io::Err::FSWriteError);
    //     }

    //     if (ioMode == engraving::MscIoMode::Dir) {
    //         // Dir needs to be created, otherwise we can't move to it
    //         if (!QDir(targetContainerPath).mkpath(".")) {
    //             LOGE() << "Couldn't create container directory: " << targetContainerPath;
    //             return make_ret(io::Err::FSMakingError);
    //         }
    //     }
    // }

    // // Step 2: write project
    // {
    //     MscWriter::Params params;
    //     params.filePath = savePath;
    //     params.mainFileName = targetMainFileName.toQString();
    //     params.mode = ioMode;
    //     IF_ASSERT_FAILED(params.mode != MscIoMode::Unknown) {
    //         return make_ret(Ret::Code::InternalError);
    //     }

    //     MscWriter msczWriter(params);
    //     Ret ret = writeProject(msczWriter, false /*onlySelection*/, createThumbnail);
    //     msczWriter.close();

    //     if (!ret) {
    //         LOGE() << "failed write project to buffer: " << ret.toString();
    //         return ret;
    //     }

    //     if (msczWriter.hasError()) {
    //         LOGE() << "MscWriter has error after writing project";
    //         return make_ret(Ret::Code::UnknownError);
    //     }
    // }

    // // Step 3: create backup if need
    // {
    //     if (generateBackup) {
    //         makeCurrentFileAsBackup();
    //     }
    // }

    // // Step 4: replace to saved file
    // {
    //     if (ioMode == MscIoMode::Dir) {
    //         RetVal<io::paths_t> filesToBeMoved = fileSystem()->scanFiles(savePath, { "*" }, io::ScanMode::FilesAndFoldersInCurrentDir);
    //         if (!filesToBeMoved.ret) {
    //             return filesToBeMoved.ret;
    //         }

    //         Ret ret = muse::make_ok();

    //         for (const muse::io::path_t& fileToBeMoved : filesToBeMoved.val) {
    //             muse::io::path_t destinationFile
    //                 = muse::io::path_t(targetContainerPath).appendingComponent(io::filename(fileToBeMoved));
    //             LOGD() << fileToBeMoved << " to " << destinationFile;
    //             ret = fileSystem()->move(fileToBeMoved, destinationFile, true);
    //             if (!ret) {
    //                 return ret;
    //             }
    //         }

    //         // Try to remove the temp save folder (not problematic if fails)
    //         ret = fileSystem()->remove(savePath, true);
    //         if (!ret) {
    //             LOGW() << ret.toString();
    //         }
    //     } else {
    //         Ret ret = fileSystem()->move(savePath, targetContainerPath, true);
    //         if (!ret) {
    //             return ret;
    //         }
    //     }
    // }

    // // make file readable by all
    // {
    //     QFile::setPermissions(targetMainFilePath.toQString(),
    //                           QFile::ReadOwner | QFile::WriteOwner | QFile::ReadUser | QFile::ReadGroup | QFile::ReadOther);
    // }

    // LOGI() << "success save file: " << targetContainerPath;
    // return make_ret(Ret::Code::Ok);
}

void Audacity4Project::markAsSaved(const muse::io::path_t& path)
{
    TRACEFUNC;

    //! NOTE: order is important
    m_isNewlyCreated = false;

    setNeedSave(false);

    setPath(path);

    // Mark the AU3 project as saved
    if (m_au3Project) {
        m_au3Project->markAsSaved();
    }
}

void Audacity4Project::setNeedSave(bool needSave)
{
    LOGD() << "[project] setNeedSave: " << needSave;

    // Set autosave flag when project needs saving
    setNeedAutoSave(needSave);

    // Trigger save notification
    m_needSaveNotification.notify();
}

const ITrackeditProjectPtr Audacity4Project::trackeditProject() const
{
    return m_trackeditProject;
}

IProjectViewStatePtr Audacity4Project::viewState() const
{
    return m_viewState;
}

uintptr_t Audacity4Project::au3ProjectPtr() const
{
    return m_au3Project->au3ProjectPtr();
}
