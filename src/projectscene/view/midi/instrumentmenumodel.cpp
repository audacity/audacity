/*
 * Audacity: A Digital Audio Editor
 */
#include "instrumentmenumodel.h"

#include "ui/view/iconcodes.h"
#include "trackedit/dom/instrument.h"

#include "../trackspanel/miditrackitem.h"

using namespace au::projectscene;
using namespace muse::uicomponents;

InstrumentMenuModel::InstrumentMenuModel(QObject* parent)
    : AbstractMenuModel(parent)
{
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

void InstrumentMenuModel::load()
{
    AbstractMenuModel::load();

    const auto* midiItem = qobject_cast<const MidiTrackItem*>(m_trackItem);
    const int currentInstrument = midiItem ? midiItem->instrumentId() : 0;

    MenuItemList items;
    for (const trackedit::SoftwareInstrument& inst : trackedit::availableSoftwareInstruments()) {
        auto* menuItem = new MenuItem(this);
        menuItem->setId(QString::number(inst.id));
        menuItem->setTitle(inst.name);
        menuItem->setIcon(muse::ui::IconCode::Code::CIRCLE);
        menuItem->setIconColor(QString::fromUtf8(inst.colorHex));
        menuItem->setCheckable(true);
        menuItem->setChecked(inst.id == currentInstrument);
        items.push_back(menuItem);
    }
    setItems(items);
}

void InstrumentMenuModel::handleMenuItem(const QString& itemId)
{
    auto* midiItem = qobject_cast<MidiTrackItem*>(m_trackItem);
    if (!midiItem) {
        return;
    }

    bool ok = false;
    const int id = itemId.toInt(&ok);
    if (ok) {
        midiItem->setInstrument(id);
        load();
    }
}
