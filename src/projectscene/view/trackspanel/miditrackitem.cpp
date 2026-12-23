/*
 * Audacity: A Digital Audio Editor
 */
#include "miditrackitem.h"

#include "framework/global/types/uri.h"
#include "framework/global/types/val.h"
#include "framework/rcommand/icommanddispatcher.h"

#include "projectscenecommands.h"

using namespace au::projectscene;

MidiTrackItem::MidiTrackItem(QObject* parent)
    : WaveTrackItem(parent)
{
}

void MidiTrackItem::openPianoRoll() const
{
    if (!commandDispatcher() || trackId() < 0) {
        return;
    }
    muse::rcommand::Params params {
        { PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_TRACK_ID_PARAM, muse::Val(static_cast<int64_t>(trackId())) }
    };
    commandDispatcher()->dispatch(PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_COMMAND, params);
}
