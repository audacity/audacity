/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include "modularity/ioc.h"
#include "context/iglobalcontext.h"
#include "importexport/import/iimporter.h"
#include "playback/iplaybackcontroller.h"
#include "record/irecordcontroller.h"
#include "trackedit/itracksinteraction.h"

namespace au::projectscene {
class DropController : public QObject, public muse::Contextable
{
    Q_OBJECT

    muse::ContextInject<au::context::IGlobalContext> globalContext{ this };
    muse::ContextInject<importexport::IImporter> importer{ this };
    muse::ContextInject<trackedit::ITracksInteraction> tracksInteraction{ this };
    muse::ContextInject<playback::IPlaybackController> playbackController{ this };
    muse::ContextInject<record::IRecordController> recordController{ this };

public:
    explicit DropController(QObject* parent = nullptr);

    //! Whether files can be dragged into the project now: not while it records
    Q_INVOKABLE bool canImport() const;

    Q_INVOKABLE void probeAudioFiles(const QStringList& fileUrls);
    Q_INVOKABLE QVariantList lastProbedDurations() const;
    Q_INVOKABLE QVariantList lastProbedFileNames() const;
    Q_INVOKABLE void startImportSession();
    Q_INVOKABLE void endImportSession();
    Q_INVOKABLE int requiredTracksCount() const;
    Q_INVOKABLE void prepareConditionalTracks(int currentTrackId, int draggedFileCount);
    Q_INVOKABLE QVariantList draggedTracksIds(int currentTrackId, int draggedFilesCount);
    Q_INVOKABLE void removeDragAddedTracks(int currentTrackId, int draggedFilesCount);
    Q_INVOKABLE void handleDroppedFiles(const std::vector<trackedit::TrackId>& trackIds, double startTime);

private:
    std::vector<au::importexport::FileInfo> m_lastDraggedFilesInfo;
    QStringList m_lastDraggedUrls;
    int m_trackCountBeforeImport = -1;
};
}
