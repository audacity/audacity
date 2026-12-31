/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "global/types/ret.h"
#include "global/types/retval.h"
#include "modularity/imoduleinterface.h"

#include "trackedittypes.h"
#include "dom/note.h"

namespace au::trackedit {
//! Low-level note editing on MIDI tracks; history/undo is handled by TrackeditOperationController
class INotesInteraction : MODULE_EXPORT_INTERFACE
{
    INTERFACE_ID(INotesInteraction)

public:
    virtual ~INotesInteraction() = default;

    virtual muse::RetVal<NoteKeyList> addNotes(TrackId toTrackId, const Notes& notes) = 0;
    virtual bool setNotes(const Notes& notes) = 0;
    virtual bool removeNotes(const NoteKeyList& noteKeys) = 0;
};
}
