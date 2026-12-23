/*
 * Audacity: A Digital Audio Editor
 */
#include "pianorollcontextmenumodel.h"

#include "framework/global/translation.h"

using namespace au::projectscene;
using namespace muse::uicomponents;

PianoRollContextMenuModel::PianoRollContextMenuModel(QObject* parent)
    : AbstractMenuModel(parent)
{
}

void PianoRollContextMenuModel::setPianoRoll(PianoRollView* view)
{
    if (m_pianoRoll == view) {
        return;
    }
    m_pianoRoll = view;
    emit pianoRollChanged();
    load();
}

MenuItem* PianoRollContextMenuModel::makeActionItem(const QString& id, const muse::TranslatableString& title, bool enabled)
{
    auto* item = new MenuItem(this);
    item->setId(id);
    item->setTitle(title);
    item->setEnabled(enabled);
    return item;
}

void PianoRollContextMenuModel::load()
{
    AbstractMenuModel::load();

    const bool hasSel = m_pianoRoll && m_pianoRoll->hasSelection();
    const bool hasNotes = m_pianoRoll && m_pianoRoll->noteCount() > 0;

    MenuItemList transposeItems {
        makeActionItem("note-semitone-up", muse::TranslatableString("pianoroll", "Up 1 semitone"), hasSel),
        makeActionItem("note-semitone-down", muse::TranslatableString("pianoroll", "Down 1 semitone"), hasSel),
        makeActionItem("note-octave-up", muse::TranslatableString("pianoroll", "Up 1 octave"), hasSel),
        makeActionItem("note-octave-down", muse::TranslatableString("pianoroll", "Down 1 octave"), hasSel),
    };

    MenuItemList items {
        makeActionItem("piano-open-editor", muse::TranslatableString("pianoroll", "Open piano roll editor…")),
        makeSeparator(),
        makeActionItem("note-paste", muse::TranslatableString("pianoroll", "Paste notes")),
        makeActionItem("note-quantize", muse::TranslatableString("pianoroll", "Quantize selected notes"), hasSel),
        makeMenu(muse::TranslatableString("pianoroll", "Transpose"), transposeItems, "piano-transpose", hasSel),
        makeSeparator(),
        makeActionItem("note-delete", muse::TranslatableString("pianoroll", "Delete selected notes"), hasSel),
        makeActionItem("note-select-all", muse::TranslatableString("pianoroll", "Select all notes"), hasNotes),
        makeActionItem("note-delete-all", muse::TranslatableString("pianoroll", "Delete all notes"), hasNotes),
        makeSeparator(),
        makeActionItem("note-fit", muse::TranslatableString("pianoroll", "Fit notes to view"), hasNotes),
        makeSeparator(),
        makeActionItem("midi-import", muse::TranslatableString("pianoroll", "Import MIDI…")),
        makeActionItem("midi-export", muse::TranslatableString("pianoroll", "Export MIDI…"))
    };

    setItems(items);
}

void PianoRollContextMenuModel::handleMenuItem(const QString& itemId)
{
    if (!m_pianoRoll) {
        return;
    }

    const QByteArray id = itemId.toUtf8();
    if (id == "piano-open-editor") {
        m_pianoRoll->openEditor();
    } else if (id == "note-paste") {
        m_pianoRoll->pasteClipboard();
    } else if (id == "note-quantize") {
        m_pianoRoll->quantizeSelectedNotes();
    } else if (id == "note-delete") {
        m_pianoRoll->deleteSelectedNotes();
    } else if (id == "note-select-all") {
        m_pianoRoll->selectAllNotes();
    } else if (id == "note-delete-all") {
        m_pianoRoll->deleteAllNotes();
    } else if (id == "note-semitone-up") {
        m_pianoRoll->transposeSelectedNotes(1);
    } else if (id == "note-semitone-down") {
        m_pianoRoll->transposeSelectedNotes(-1);
    } else if (id == "note-octave-up") {
        m_pianoRoll->transposeSelectedNotes(12);
    } else if (id == "note-octave-down") {
        m_pianoRoll->transposeSelectedNotes(-12);
    } else if (id == "note-fit") {
        m_pianoRoll->fitToNotes();
    } else if (id == "midi-import") {
        m_pianoRoll->importMidi();
    } else if (id == "midi-export") {
        m_pianoRoll->exportMidi();
    }
}
