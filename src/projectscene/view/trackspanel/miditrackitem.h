/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "wavetrackitem.h"
#include "framework/rcommand/icommanddispatcher.h"

namespace au::projectscene {
class MidiTrackItem : public WaveTrackItem
{
    Q_OBJECT

public:
    explicit MidiTrackItem(QObject* parent = nullptr);

    Q_INVOKABLE void openPianoRoll() const;

private:
    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher { this };
};
}
