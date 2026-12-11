/**********************************************************************

 Audacity: A Digital Audio Editor

 @file UndoTracks.cpp

 Paul Licameli

 **********************************************************************/
#include "UndoTracks.h"
#include "PendingTracks.h"
#include "Track.h"
#include "au3-project-history/UndoManager.h"

// Undo/redo handling of selection changes
namespace {
struct TrackListRestorer final : UndoStateExtension {
    TrackListRestorer(AudacityProject& project)
        : mpTracks{TrackList::Get(project).Duplicate()}
    {
    }

    void RestoreUndoRedoState(AudacityProject& project) override
    {
        auto& dstTracks = TrackList::Get(project);
        const auto& pendingTracks = PendingTracks::Get(project);
        // Only a rollback can happen while recording. What the recording added is in no undo state, and the tracks
        // recorded into stay the objects it records into.
        std::vector<std::shared_ptr<Track> > addedForRecording;
        std::vector<std::shared_ptr<Track> > recordedInto;
        for (const auto pTrack : dstTracks) {
            if (pendingTracks.IsAddedForRecording(*pTrack)) {
                addedForRecording.push_back(pTrack->SharedPointer());
            } else if (pendingTracks.IsRecordedInto(*pTrack)) {
                recordedInto.push_back(pTrack->SharedPointer());
            }
        }
        constexpr auto synchrony = TrackList::EventPublicationSynchrony::Asynchronous;
        dstTracks.BeginUndoRedo(synchrony);
        constexpr auto sendEvent = true;
        dstTracks.Clear(sendEvent);
        for (auto pTrack : *mpTracks) {
            const auto live = std::find_if(recordedInto.begin(), recordedInto.end(), [&](const auto& pLive) {
                return pLive->GetId() == pTrack->GetId();
            });
            if (live == recordedInto.end()) {
                dstTracks.Add(pTrack->Duplicate(Track::DuplicateOptions {}.Backup()), TrackList::DoAssignId::No, synchrony);
            } else {
                (*live)->RestoreFromHistory(*pTrack);
                dstTracks.Add(*live, TrackList::DoAssignId::No, synchrony);
                recordedInto.erase(live);
            }
        }
        for (auto& pTrack : recordedInto) {
            dstTracks.Add(std::move(pTrack), TrackList::DoAssignId::No, synchrony);
        }
        for (auto& pTrack : addedForRecording) {
            dstTracks.Add(std::move(pTrack), TrackList::DoAssignId::No, synchrony);
        }
        dstTracks.EndUndoRedo(synchrony);
    }

    bool CanUndoOrRedo(const AudacityProject& project) override
    {
        return !PendingTracks::Get(project).HasPendingTracks();
    }

    const std::shared_ptr<TrackList> mpTracks;
};

UndoRedoExtensionRegistry::Entry<TrackListRestorer> sEntry { [] (AudacityProject& project)->std::shared_ptr<UndoStateExtension> {
        return std::make_shared<TrackListRestorer>(project);
    }
};
}

TrackList* UndoTracks::Find(const UndoStackElem& state)
{
    auto& exts = state.state.extensions;
    auto end = exts.end(),
         iter = std::find_if(exts.begin(), end, [](const std::pair<const std::type_index, std::shared_ptr<UndoStateExtension> >& entry){
        return dynamic_cast<TrackListRestorer*>(entry.second.get());
    });
    if (iter != end) {
        return static_cast<TrackListRestorer*>(iter->second.get())->mpTracks.get();
    }
    return nullptr;
}
