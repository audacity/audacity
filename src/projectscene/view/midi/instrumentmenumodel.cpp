/*
 * Audacity: A Digital Audio Editor
 */
#include "instrumentmenumodel.h"

#include "ui/view/iconcodes.h"
#include "au3-midi-track/InstrumentCatalog.h"
#include "projectscenecommands.h"

#include "../trackspanel/miditrackitem.h"

using namespace au::projectscene;
using namespace muse::uicomponents;

InstrumentMenuModel::InstrumentMenuModel(QObject* parent)
    : AbstractMenuModel(parent)
{
    InstrumentCatalog::instance().addListener(this, [this]() {
        if (m_trackItem) {
            load();
        }
    });
}

InstrumentMenuModel::~InstrumentMenuModel()
{
    InstrumentCatalog::instance().removeListener(this);
}

void InstrumentMenuModel::setTrackItem(QObject* item)
{
    if (m_trackItem == item) {
        return;
    }
    m_trackItem = item;
    emit trackItemChanged();
    load();
}

MenuItem* InstrumentMenuModel::presetItem(const std::string& ref, const std::string& name, const std::string& colorHex, const std::string& currentRef)
{
    auto* item = new MenuItem(this);
    item->setId(QStringLiteral("ref:") + QString::fromStdString(ref));
    item->setTitle(muse::TranslatableString::untranslatable(muse::String::fromStdString(name)));
    item->setIcon(muse::ui::IconCode::Code::CIRCLE);
    item->setIconColor(QString::fromStdString(colorHex));
    item->setCheckable(true);
    item->setChecked(ref == currentRef);
    return item;
}

void InstrumentMenuModel::load()
{
    AbstractMenuModel::load();

    auto& cat = InstrumentCatalog::instance();
    cat.initialize();

    const auto* midiItem = qobject_cast<const MidiTrackItem*>(m_trackItem);
    const std::string currentRef = midiItem ? midiItem->instrumentRef().toStdString() : std::string();

    static const char* const FAMILY_NAMES[16] = {
        "Piano", "Chromatic Percussion", "Organ", "Guitar", "Bass", "Strings", "Ensemble", "Brass",
        "Reed", "Pipe", "Synth Lead", "Synth Pad", "Synth Effects", "Ethnic", "Percussive", "Sound Effects"
    };

    MenuItemList topItems;

    for (const std::string& group : cat.groupNamesInOrder()) {
        const auto entries = cat.entriesForGroup(group);
        if (entries.empty()) {
            continue;
        }

        const QString groupTitle = QString::fromStdString(group);
        MenuItemList groupChildren;

        if (entries.size() > 40) {
            // Sub-group large sets into banks/families for compact menus
            if (group.find("General MIDI") != std::string::npos || group == "General MIDI") {
                for (int fam = 0; fam < 16; ++fam) {
                    MenuItemList famItems;
                    for (const auto& e : entries) {
                        if (e.gmProgram / 8 == fam) {
                            famItems.push_back(presetItem(e.ref, e.name, e.colorHex, currentRef));
                        }
                    }
                    if (!famItems.empty()) {
                        groupChildren.push_back(makeMenu(muse::TranslatableString::untranslatable(FAMILY_NAMES[fam]), famItems));
                    }
                }
            } else {
                // Split by bank or chunks of 32
                const size_t chunkSize = 32;
                for (size_t start = 0; start < entries.size(); start += chunkSize) {
                    const size_t end = std::min(entries.size(), start + chunkSize);
                    MenuItemList chunk;
                    for (size_t i = start; i < end; ++i) {
                        chunk.push_back(presetItem(entries[i].ref, entries[i].name, entries[i].colorHex, currentRef));
                    }
                    const QString label = QStringLiteral("%1–%2").arg(entries[start].gmProgram + 1).arg(entries[end - 1].gmProgram + 1);
                    groupChildren.push_back(makeMenu(muse::TranslatableString::untranslatable(label.toUtf8().constData()), chunk));
                }
            }
        } else {
            for (const auto& e : entries) {
                groupChildren.push_back(presetItem(e.ref, e.name, e.colorHex, currentRef));
            }
        }

        if (!groupChildren.empty()) {
            topItems.push_back(makeMenu(muse::TranslatableString::untranslatable(groupTitle.toUtf8().constData()), groupChildren, "group-" + QString::number(topItems.size())));
        }
    }

    topItems.push_back(makeSeparator());

    auto makeAction = [this](const QString& id, const muse::TranslatableString& title) {
        auto* item = new MenuItem(this);
        item->setId(id);
        item->setTitle(title);
        return item;
    };
    topItems.push_back(makeAction("action-import-sf", muse::TranslatableString("instrumentmenu", "Import SoundFont (.sf2)…")));
    topItems.push_back(makeAction("action-custom-tone", muse::TranslatableString("instrumentmenu", "Generate custom tone…")));

    setItems(topItems);
}

void InstrumentMenuModel::handleMenuItem(const QString& itemId)
{
    auto* midiItem = qobject_cast<MidiTrackItem*>(m_trackItem);
    if (!midiItem) {
        return;
    }

    if (itemId.startsWith(QStringLiteral("ref:"))) {
        midiItem->setInstrumentRef(itemId.mid(4));
        load();
        return;
    }

    muse::rcommand::Params params {
        { PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_TRACK_ID_PARAM, muse::Val(static_cast<int64_t>(midiItem->trackId())) }
    };

    if (itemId == QLatin1String("action-import-sf")) {
        commandDispatcher()->dispatch(PROJECTSCENE_IMPORT_SOUNDFONT_COMMAND, params);
    } else if (itemId == QLatin1String("action-custom-tone")) {
        commandDispatcher()->dispatch(PROJECTSCENE_OPEN_CUSTOM_TONE_DIALOG_COMMAND, params);
    }
}
