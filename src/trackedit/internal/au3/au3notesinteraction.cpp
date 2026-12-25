#include <cmath>
/*
 * Audacity: A Digital Audio Editor
 */
#include "au3notesinteraction.h"

#include <map>

#include "au3-midi-track/MidiTrack.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/internal/domconverter.h"

#include "trackediterrors.h"

using namespace au::trackedit;
using namespace au::au3;

Au3NotesInteraction::Au3NotesInteraction(const muse::modularity::ContextPtr& ctx)
    : muse::Contextable(ctx)
{
}

au::au3::Au3Project& Au3NotesInteraction::projectRef() const
{
    return *reinterpret_cast<Au3Project*>(globalContext()->currentProject()->au3ProjectPtr());
}

namespace {
au::trackedit::Clips readMidiClipsVec(const au::trackedit::ITrackeditProjectPtr& prj, au::trackedit::TrackId trackId)
{
    au::trackedit::Clips out;
    if (prj) {
        const auto l = prj->clipList(trackId);
        out.assign(l.begin(), l.end());
    }
    return out;
}

void notifyMidiClipsDiff(const au::trackedit::ITrackeditProjectPtr& prj, const au::trackedit::Clips& before, const au::trackedit::Clips& after)
{
    if (!prj) {
        return;
    }
    for (const auto& c : after) {
        bool found = false;
        for (const auto& b : before) {
            if (b.key.itemId == c.key.itemId) {
                found = true;
                if (std::abs(b.startTime - c.startTime) > 1e-9 || std::abs(b.endTime - c.endTime) > 1e-9 || b.clipVersion != c.clipVersion) {
                    prj->notifyAboutClipChanged(c);
                }
                break;
            }
        }
        if (!found) {
            prj->notifyAboutClipAdded(c);
        }
    }
    for (const auto& b : before) {
        bool found = false;
        for (const auto& c : after) {
            if (c.key.itemId == b.key.itemId) {
                found = true;
                break;
            }
        }
        if (!found) {
            prj->notifyAboutClipRemoved(b);
        }
    }
}
} // namespace

muse::RetVal<NoteKeyList> Au3NotesInteraction::addNotes(TrackId toTrackId, const Notes& notes)
{
    Au3MidiTrack* track = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(toTrackId));
    if (!track) {
        return muse::RetVal<NoteKeyList>::make_ret(trackedit::make_ret(Err::TrackNotFound));
    }
    const au::trackedit::Clips beforeAddClips = readMidiClipsVec(globalContext()->currentTrackeditProject(), toTrackId);

    std::vector<MidiNote> toAdd;
    toAdd.reserve(notes.size());
    for (const Note& note : notes) {
        MidiNote n;
        n.pitch = note.pitch;
        n.velocity = note.velocity;
        n.startTime = note.startTime;
        n.duration = note.duration;
        n.channel = note.channel;
        toAdd.push_back(n);
    }

    const std::vector<int64_t> addedIds = track->AddNotes(toAdd);
    notifyMidiClipsDiff(globalContext()->currentTrackeditProject(), beforeAddClips,
                        readMidiClipsVec(globalContext()->currentTrackeditProject(), toTrackId));

    NoteKeyList keys;
    keys.reserve(addedIds.size());
    const auto prj = globalContext()->currentTrackeditProject();
    for (const int64_t id : addedIds) {
        const MidiNote* added = track->FindNote(id);
        if (!added) {
            continue;
        }
        keys.push_back(NoteKey { track->GetId(), id });
        if (prj) {
            prj->notifyAboutNoteAdded(DomConverter::note(track, added));
        }
    }

    return muse::RetVal<NoteKeyList>::make_ok(keys);
}

bool Au3NotesInteraction::setNotes(const Notes& notes)
{
    if (notes.empty()) {
        return false;
    }

    Au3Project& au3Prj = projectRef();
    const auto prj = globalContext()->currentTrackeditProject();

    std::map<TrackId, Notes> notesByTrack;
    for (const Note& note : notes) {
        notesByTrack[note.key.trackId].push_back(note);
    }

    bool anyChanged = false;
    for (const auto& [trackId, trackNotes] : notesByTrack) {
        Au3MidiTrack* track = DomAccessor::findMidiTrack(au3Prj, Au3TrackId(trackId));
        if (!track) {
            continue;
        }

        std::vector<MidiNote> updates;
        updates.reserve(trackNotes.size());
        for (const Note& note : trackNotes) {
            MidiNote n;
            n.id = note.key.itemId;
            n.pitch = note.pitch;
            n.velocity = note.velocity;
            n.startTime = note.startTime;
            n.duration = note.duration;
            n.channel = note.channel;
            updates.push_back(n);
        }

        const au::trackedit::Clips beforeSetClips = readMidiClipsVec(prj, trackId);
        const std::vector<int64_t> changedIds = track->UpdateNotes(updates);
        if (!changedIds.empty()) {
            anyChanged = true;
            notifyMidiClipsDiff(prj, beforeSetClips, readMidiClipsVec(prj, trackId));
        }
        if (prj) {
            for (const int64_t id : changedIds) {
                const MidiNote* updated = track->FindNote(id);
                if (updated) {
                    prj->notifyAboutNoteChanged(DomConverter::note(track, updated));
                }
            }
        }
    }

    return anyChanged;
}

bool Au3NotesInteraction::removeNotes(const NoteKeyList& noteKeys)
{
    if (noteKeys.empty()) {
        return false;
    }

    Au3Project& au3Prj = projectRef();
    const auto prj = globalContext()->currentTrackeditProject();

    std::map<TrackId, std::vector<int64_t>> idsByTrack;
    for (const NoteKey& key : noteKeys) {
        idsByTrack[key.trackId].push_back(key.itemId);
    }

    bool anyRemoved = false;
    for (const auto& [trackId, ids] : idsByTrack) {
        Au3MidiTrack* track = DomAccessor::findMidiTrack(au3Prj, Au3TrackId(trackId));
        if (!track) {
            continue;
        }

        std::map<int64_t, Note> notesBefore;
        for (const int64_t id : ids) {
            const MidiNote* existing = track->FindNote(id);
            if (existing) {
                notesBefore[id] = DomConverter::note(track, existing);
            }
        }

        const au::trackedit::Clips beforeRemClips = readMidiClipsVec(prj, trackId);
        const std::vector<int64_t> removedIds = track->RemoveNotes(ids);
        if (!removedIds.empty()) {
            anyRemoved = true;
            notifyMidiClipsDiff(prj, beforeRemClips, readMidiClipsVec(prj, trackId));
        }
        if (prj) {
            for (const int64_t id : removedIds) {
                auto it = notesBefore.find(id);
                if (it != notesBefore.end()) {
                    prj->notifyAboutNoteRemoved(it->second);
                }
            }
        }
    }

    return anyRemoved;
}
