/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <QColor>

#include "wavetrackitem.h"
#include "framework/rcommand/icommanddispatcher.h"

namespace au::projectscene {
class MidiTrackItem : public WaveTrackItem
{
    Q_OBJECT

    Q_PROPERTY(int instrumentId READ instrumentId NOTIFY instrumentChanged FINAL)
    Q_PROPERTY(QString instrumentName READ instrumentName NOTIFY instrumentChanged FINAL)
    Q_PROPERTY(QColor instrumentColor READ instrumentColor NOTIFY instrumentChanged FINAL)

public:
    explicit MidiTrackItem(QObject* parent = nullptr);

    void init(const trackedit::Track& track) override;

    int instrumentId() const { return m_instrumentId; }
    QString instrumentName() const;
    QColor instrumentColor() const;

    Q_INVOKABLE void setInstrument(int instrumentId);
    Q_INVOKABLE void openPianoRoll() const;

signals:
    void instrumentChanged();

private:
    int m_instrumentId = 0;

    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher { this };
    muse::ContextInject<trackedit::ITrackeditInteraction> trackeditInteraction { this };
};
}
