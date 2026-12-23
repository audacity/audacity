/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "uicomponents/qml/Muse/UiComponents/abstractmenumodel.h"

#include "pianorollview.h"

namespace au::projectscene {
class PianoRollContextMenuModel : public muse::uicomponents::AbstractMenuModel
{
    Q_OBJECT

    Q_PROPERTY(au::projectscene::PianoRollView* pianoRoll READ pianoRoll WRITE setPianoRoll NOTIFY pianoRollChanged FINAL)

public:
    explicit PianoRollContextMenuModel(QObject* parent = nullptr);

    PianoRollView* pianoRoll() const { return m_pianoRoll; }
    void setPianoRoll(PianoRollView* view);

    Q_INVOKABLE void load() override;
    Q_INVOKABLE void handleMenuItem(const QString& itemId) override;

signals:
    void pianoRollChanged();

private:
    muse::uicomponents::MenuItem* makeActionItem(const QString& id, const muse::TranslatableString& title, bool enabled = true);

    PianoRollView* m_pianoRoll = nullptr;
};
}
