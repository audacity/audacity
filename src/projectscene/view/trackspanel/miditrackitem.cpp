/*
 * Audacity: A Digital Audio Editor
 */
#include "miditrackitem.h"

#include "framework/global/types/uri.h"
#include "framework/global/types/val.h"
#include "framework/rcommand/icommanddispatcher.h"

#include "projectscenecommands.h"

#include "au3-midi-track/InstrumentCatalog.h"
#include "trackedit/dom/instrument.h"

using namespace au::projectscene;

MidiTrackItem::MidiTrackItem(QObject* parent)
    : WaveTrackItem(parent)
{
}

void MidiTrackItem::init(const trackedit::Track& track)
{
    WaveTrackItem::init(track);
    m_instrumentRef = track.instrument.isEmpty() ? QString::fromStdString(InstrumentCatalog::instance().defaultInstrumentRef()) : track.instrument.toQString();
    emit instrumentChanged();
}

QString MidiTrackItem::instrumentName() const
{
    return QString::fromStdString(InstrumentCatalog::instance().nameForRef(m_instrumentRef.toStdString()));
}

QColor MidiTrackItem::instrumentColor() const
{
    return QColor(QString::fromStdString(InstrumentCatalog::instance().colorForRef(m_instrumentRef.toStdString())));
}

void MidiTrackItem::setInstrumentRef(const QString& instrumentRef)
{
    const std::string refStd = instrumentRef.toStdString();
    if (m_instrumentRef.toStdString() != refStd) {
        m_instrumentRef = instrumentRef;
        emit instrumentChanged();
    }
    if (trackeditInteraction()) {
        trackeditInteraction()->setTrackInstrument(m_trackId, muse::String::fromStdString(refStd));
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
