/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <gmock/gmock.h>

#include "trackedit/inotesinteraction.h"

namespace au::trackedit {
class NotesInteractionMock : public INotesInteraction
{
public:
    MOCK_METHOD(muse::RetVal<NoteKeyList>, addNotes, (TrackId, const Notes&), (override));
    MOCK_METHOD(bool, setNotes, (const Notes&), (override));
    MOCK_METHOD(bool, removeNotes, (const NoteKeyList&), (override));
};
}
