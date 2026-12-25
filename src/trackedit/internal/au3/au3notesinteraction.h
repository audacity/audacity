/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "modularity/ioc.h"
#include "context/iglobalcontext.h"
#include "au3wrap/au3types.h"

#include "inotesinteraction.h"

namespace au::trackedit {
class Au3NotesInteraction : public INotesInteraction, public muse::Contextable
{
    muse::ContextInject<context::IGlobalContext> globalContext { this };

public:
    explicit Au3NotesInteraction(const muse::modularity::ContextPtr& ctx);

    muse::RetVal<NoteKeyList> addNotes(TrackId toTrackId, const Notes& notes) override;
    bool setNotes(const Notes& notes) override;
    bool removeNotes(const NoteKeyList& noteKeys) override;

private:
    friend class Au3NotesInteractionTests;

    au3::Au3Project& projectRef() const;
};
}
