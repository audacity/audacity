/*
 * Audacity: A Digital Audio Editor
 */
#include "miditrackitem.h"

#include "framework/global/types/uri.h"
#include "framework/global/types/val.h"
#include "framework/rcommand/icommanddispatcher.h"

#include "projectscenecommands.h"

#include "trackedit/dom/instrument.h"

using namespace au::projectscene;

MidiTrackItem::MidiTrackItem(QObject* parent)
    : WaveTrackItem(parent)
{
}

void MidiTrackItem::init(const trackedit::Track& track)
{
    WaveTrackItem::init(track);
    m_instrumentId = trackedit::clampSoftwareInstrument(track.instrumentId);
    emit instrumentChanged();
}

QString MidiTrackItem::instrumentName() const
{
    return trackedit::softwareInstrument(m_instrumentId).name.translated().toQString();
}

QColor MidiTrackItem::instrumentColor() const
{
    return QColor(QString::fromUtf8(trackedit::softwareInstrument(m_instrumentId).colorHex));
}

void MidiTrackItem::setInstrument(int instrumentId)
{
    const int clamped = trackedit::clampSoftwareInstrument(instrumentId);
    if (m_instrumentId != clamped) {
        m_instrumentId = clamped;
        emit instrumentChanged();
    }
    if (trackeditInteraction()) {
        trackeditInteraction()->setTrackInstrument(m_trackId, clamped);
    }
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
