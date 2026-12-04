/*  SPDX-License-Identifier: GPL-2.0-or-later */
/*!********************************************************************

  Audacity: A Digital Audio Editor

  ProjectCloudExtension.h

  Dmitry Vedenko

**********************************************************************/

#include "ProjectCloudExtension.h"

#include <algorithm>
#include <atomic>
#include <cstring>
#include <vector>

#include "CloudLibrarySettings.h"
#include "CloudSyncDTO.h"
#include "SnapshotUploadQueue.h"
#include "ServiceConfig.h"

#include "au3-string-utils/CodeConversions.h"

#include "au3-project/Project.h"

#include "au3-project-file-io/ProjectFileIO.h"

#include "au3-basic-ui/BasicUI.h"
#include "au3-import-export/ExportUtils.h"

#include "au3-utility/MemoryX.h"

#include "CloudProjectsDatabase.h"
#include "OAuthService.h"
#include "UserService.h"

#include "au3-track/Track.h"

namespace audacity::cloud::audiocom::sync {
namespace {
const AttachedProjectObjects::RegisteredFactory key {
    [](AudacityProject& project)
    { return std::make_shared<ProjectCloudExtension>(project); }
};
} // namespace

struct ProjectCloudExtension::CloudStatusChangedNotifier final : private Observer::Publisher<CloudStatusChangedMessage>
{
    void Enqueue(CloudStatusChangedMessage message, bool canMerge)
    {
        auto lock = std::lock_guard { QueueMutex };

        if (Queue.empty() || !canMerge) {
            Queue.push_back({ message, canMerge });
        } else if (Queue.back().second) {
            Queue.back().first = message;
        } else {
            Queue.push_back({ message, canMerge });
        }
    }

    void PublishSafe()
    {
        QueueType queue;
        {
            auto lock = std::lock_guard { QueueMutex };
            std::swap(queue, Queue);
        }

        auto lock = std::lock_guard { ObserverMutex };

        for (const auto& [message, _] : queue) {
            Publish(message);
        }
    }

    Observer::Subscription
    SubscribeSafe(std::function<void(const CloudStatusChangedMessage&)> callback)
    {
        auto lock = std::lock_guard { ObserverMutex };
        return Subscribe(std::move(callback));
    }

    using QueueType = std::vector<std::pair<CloudStatusChangedMessage, bool> >;

    std::mutex QueueMutex;
    QueueType Queue;
    std::recursive_mutex ObserverMutex;
    std::atomic<bool> NotificationPending { false };
};

ProjectCloudExtension::ProjectCloudExtension(AudacityProject& project)
    : mProject{project}
    , mProjectPathChangedSubscription{ProjectFileIO::Get(project).Subscribe(
                                          [this](auto message)
    {
        if (message == ProjectFileIOMessage::ProjectFilePathChange)
            OnProjectPathChanged();
    })},
    mQueue { std::make_shared<SnapshotUploadQueue>(*this) },
mAsyncStateNotifier { std::make_unique<CloudStatusChangedNotifier>() },
mUIStateNotifier { std::make_shared<CloudStatusChangedNotifier>() }
{
    if (!ProjectFileIO::Get(project).IsTemporary()) {
        UpdateIdFromDatabase();
    }
}

ProjectCloudExtension::~ProjectCloudExtension() = default;

ProjectCloudExtension& ProjectCloudExtension::Get(AudacityProject& project)
{
    return project.AttachedObjects::Get<ProjectCloudExtension&>(key);
}

const ProjectCloudExtension&
ProjectCloudExtension::Get(const AudacityProject& project)
{
    return Get(const_cast<AudacityProject&>(project));
}

bool ProjectCloudExtension::IsCloudProject() const
{
    auto lock = std::lock_guard { mIdentifiersMutex };
    return !mProjectId.empty();
}

void ProjectCloudExtension::OnLoad()
{
    UpdateIdFromDatabase();
}

bool ProjectCloudExtension::EnqueueSnapshot(const std::string& name, UploadMode mode)
{
    return mQueue->Enqueue(name, mode);
}

bool ProjectCloudExtension::ResumeSync(const std::string& name)
{
    if (mQueue->IsEmpty() && !mQueue->RestorePending() && IsLocalAheadOfCloud()) {
        mQueue->Enqueue(name, UploadMode::Normal);
    }

    if (mQueue->IsEmpty()) {
        return false;
    }

    mQueue->Run();

    return true;
}

void ProjectCloudExtension::CancelSync()
{
    if (mQueue->IsEmpty()) {
        return;
    }

    mQueue->DropAll({ CloudSyncError::Cancelled });
}

bool ProjectCloudExtension::IsSyncing() const
{
    auto lock = std::lock_guard { mStatusMutex };

    return mLastStatus.Status == ProjectSyncStatus::Syncing;
}

bool ProjectCloudExtension::IsLocalAheadOfCloud() const
{
    auto& cloudDatabase = CloudProjectsDatabase::Get();

    const auto projectFilePath
        =audacity::ToUTF8(ProjectFileIO::Get(mProject).GetFileName());

    if (cloudDatabase.GetPendingCloudProjectName(projectFilePath).has_value()) {
        return true;
    }

    const auto dbData = cloudDatabase.GetProjectDataForPath(projectFilePath);

    return dbData
           && (dbData->SyncStatus == DBProjectData::SyncStatusPendingSnapshot
               || dbData->SyncStatus == DBProjectData::SyncStatusUploading);
}

void ProjectCloudExtension::RecordSnapshotRequested()
{
    auto& cloudDatabase = CloudProjectsDatabase::Get();

    if (auto dbData = cloudDatabase.GetProjectData(GetCloudProjectId())) {
        dbData->LocalPath  = audacity::ToUTF8(ProjectFileIO::Get(mProject).GetFileName());
        dbData->SyncStatus = DBProjectData::SyncStatusPendingSnapshot;
        cloudDatabase.UpdateProjectData(*dbData);
    }
}

void ProjectCloudExtension::RecordSnapshotCreated(const ProjectInfo& project, const SnapshotInfo& snapshot)
{
    auto& cloudDatabase = CloudProjectsDatabase::Get();

    const auto projectFilePath
        =audacity::ToUTF8(ProjectFileIO::Get(mProject).GetFileName());

    auto previousDbData = cloudDatabase.GetProjectDataForPath(projectFilePath);

    DBProjectData dbData;

    if (previousDbData) {
        dbData = *previousDbData;
    }

    dbData.ProjectId    = project.Id;
    dbData.SnapshotId   = snapshot.Id;
    dbData.LocalPath    = projectFilePath;
    dbData.LastModified = wxDateTime::Now().GetTicks();
    dbData.LastRead     = dbData.LastModified;
    dbData.SyncStatus   = DBProjectData::SyncStatusUploading;
    dbData.SavesCount++;

    cloudDatabase.UpdateProjectData(dbData);
    cloudDatabase.RemovePendingCloudProject(projectFilePath);
    cloudDatabase.SetProjectUserSlug(project.Id, project.Username);

    auto lock = std::lock_guard { mIdentifiersMutex };

    mProjectId  = project.Id;
    mSnapshotId = snapshot.Id;
}

std::string ProjectCloudExtension::GetCloudProjectId() const
{
    auto lock = std::lock_guard { mIdentifiersMutex };

    return mProjectId;
}

std::string ProjectCloudExtension::GetSnapshotId() const
{
    auto lock = std::lock_guard { mIdentifiersMutex };

    return mSnapshotId;
}

std::weak_ptr<AudacityProject> ProjectCloudExtension::GetProject() const
{
    return mProject.weak_from_this();
}

int64_t ProjectCloudExtension::GetSavesCount() const
{
    auto lock = std::lock_guard { mIdentifiersMutex };

    if (mProjectId.empty()) {
        return 0;
    }

    auto& cloudDatabase = CloudProjectsDatabase::Get();
    auto dbData         = cloudDatabase.GetProjectData(mProjectId);

    if (!dbData) {
        return 0;
    }

    return dbData->SavesCount;
}

Observer::Subscription ProjectCloudExtension::SubscribeStatusChanged(
    std::function<void(const CloudStatusChangedMessage&)> callback,
    bool onUIThread)
{
    return onUIThread ? mUIStateNotifier->SubscribeSafe(std::move(callback))
           : mAsyncStateNotifier->SubscribeSafe(std::move(callback));
}

void ProjectCloudExtension::UpdateIdFromDatabase()
{
    auto& projectFileIO = ProjectFileIO::Get(mProject);
    auto& cloudDatabase = CloudProjectsDatabase::Get();

    auto projectData = cloudDatabase.GetProjectDataForPath(
        audacity::ToUTF8(projectFileIO.GetFileName()));

    if (!projectData) {
        return;
    }

    {
        auto lock = std::lock_guard { mIdentifiersMutex };

        mProjectId  = projectData->ProjectId;
        mSnapshotId = projectData->SnapshotId;
    }

    if (!mQueue->IsEmpty()) {
        return;
    }

    const auto status = projectData->SyncStatus == DBProjectData::SyncStatusType::SyncStatusSynced
                        ? ProjectSyncStatus::Synced
                        : ProjectSyncStatus::Unsynced;

    if (GetCurrentSyncStatus() == status) {
        return;
    }

    Publish({ AudiocomTrace::ignore, status }, false);
}

void ProjectCloudExtension::Publish(
    CloudStatusChangedMessage cloudStatus, bool canMerge)
{
    {
        auto lock   = std::lock_guard { mStatusMutex };
        mLastStatus = cloudStatus;
    }

    mAsyncStateNotifier->Enqueue(cloudStatus, canMerge);
    mUIStateNotifier->Enqueue(cloudStatus, canMerge);

    mAsyncStateNotifier->PublishSafe();

    if (BasicUI::IsUiThread()) {
        mUIStateNotifier->NotificationPending.store(false);
        mUIStateNotifier->PublishSafe();
    } else if (!mUIStateNotifier->NotificationPending.exchange(true)) {
        BasicUI::CallAfter(
            [weakNotifier = std::weak_ptr<CloudStatusChangedNotifier>(mUIStateNotifier)]
        {
            auto notifier = weakNotifier.lock();

            if (!notifier) {
                return;
            }

            if (notifier->NotificationPending.exchange(false)) {
                notifier->PublishSafe();
            }
        });
    }
}

void ProjectCloudExtension::MarkProjectSynced(DBProjectData::SyncStatusType syncStatus)
{
    auto& cloudDatabase = CloudProjectsDatabase::Get();

    const auto projectFilePath
        =audacity::ToUTF8(ProjectFileIO::Get(mProject).GetFileName());

    auto dbData = cloudDatabase.GetProjectDataForPath(projectFilePath);

    if (!dbData) {
        return;
    }

    dbData->LastModified = wxDateTime::Now().GetTicks();
    dbData->LastRead     = dbData->LastModified;
    dbData->SyncStatus   = syncStatus;

    cloudDatabase.UpdateProjectData(*dbData);
}

void ProjectCloudExtension::OnProjectPathChanged()
{
    bool wasCloudProject = false;

    {
        auto lock = std::lock_guard { mIdentifiersMutex };

        wasCloudProject = !mProjectId.empty();

        mProjectId.clear();
        mSnapshotId.clear();
    }

    // This will set the status to cloud if the project is a cloud project
    UpdateIdFromDatabase();

    if (mProjectId.empty() && wasCloudProject) {
        Publish({ AudiocomTrace::ignore, ProjectSyncStatus::Local }, false);
    }
}

std::string
ProjectCloudExtension::GetCloudProjectPage(AudiocomTrace trace) const
{
    auto& oauthService = GetOAuthService();
    auto& serviceConfig = GetServiceConfig();

    auto userId = audacity::ToUTF8(GetUserService().GetUserId());

    const auto projectId
        =ProjectCloudExtension::Get(mProject).GetCloudProjectId();

    const auto userSlug
        =CloudProjectsDatabase::Get().GetProjectUserSlug(projectId);

    auto projectPage = serviceConfig.GetProjectPagePath(userSlug, projectId, trace);
    auto url = oauthService.MakeAudioComAuthorizeURL(userId, projectPage);
    return url;
}

bool ProjectCloudExtension::IsBlockLocked(int64_t blockID) const
{
    // Try load the project info first based on the
    // file path
    const_cast<ProjectCloudExtension*>(this)->OnLoad();

    const auto projectId = GetCloudProjectId();

    if (projectId.empty()) {
        return false;
    }

    return CloudProjectsDatabase::Get().IsProjectBlockLocked(projectId, blockID);
}

ProjectSyncStatus ProjectCloudExtension::GetCurrentSyncStatus() const
{
    auto lock = std::lock_guard {
        const_cast<ProjectCloudExtension*>(this)->mStatusMutex
    };

    return mLastStatus.Status;
}

bool ProjectCloudExtension::IsFirstSyncDialogShown() const
{
    auto lock = std::lock_guard { mIdentifiersMutex };

    if (mProjectId.empty()) {
        return false;
    }

    return CloudProjectsDatabase::Get().IsFirstSyncDialogShown(mProjectId);
}

void ProjectCloudExtension::SetFirstSyncDialogShown(bool shown)
{
    auto lock = std::lock_guard { mIdentifiersMutex };

    if (mProjectId.empty()) {
        return;
    }

    CloudProjectsDatabase::Get().SetFirstSyncDialogShown(mProjectId, shown);
}

bool CloudStatusChangedMessage::IsSyncing() const noexcept
{
    return Status == ProjectSyncStatus::Syncing;
}
} // namespace audacity::cloud::audiocom::sync
