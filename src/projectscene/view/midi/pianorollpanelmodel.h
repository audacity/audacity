/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <QObject>

#include "modularity/ioc.h"
#include "async/asyncable.h"
#include "async/channel.h"
#include "context/iglobalcontext.h"
#include "trackedit/iselectioncontroller.h"
#include "context/iplaybackstate.h"
#include "trackedit/internal/itracknavigationcontroller.h"

namespace au::projectscene {
//! Request to show a specific MIDI track in the bottom piano roll dock panel.
struct PianoRollOpenRequest
{
    qint64 trackId = -1;
    double anchorTime = -1.0;
    bool fitNotes = true;
};

//! Shared state/channel bridging open commands (C++ controllers) with the lazily
//! created dock panel model (created only while the dock panel is open).
PianoRollOpenRequest& lastPianoRollOpenRequest();
muse::async::Channel<PianoRollOpenRequest>& pianoRollOpenRequests();

class PianoRollPanelModel : public QObject, public muse::Contextable, public muse::async::Asyncable
{
    Q_OBJECT

    Q_PROPERTY(qint64 trackId READ trackId NOTIFY trackIdChanged FINAL)
    Q_PROPERTY(QString trackTitle READ trackTitle NOTIFY trackTitleChanged FINAL)
    Q_PROPERTY(qreal playheadTime READ playheadTime NOTIFY playheadTimeChanged FINAL)

public:
    explicit PianoRollPanelModel(QObject* parent = nullptr);

    qint64 trackId() const { return m_trackId; }
    QString trackTitle() const;
    qreal playheadTime() const { return m_playheadTime; }

    Q_INVOKABLE void init();
    Q_INVOKABLE void selectTrack(qint64 trackId);

signals:
    void trackIdChanged();
    void trackTitleChanged();
    void playheadTimeChanged();
    void followPlayheadRequested(qreal time);
    void revealTimeRequested(qreal time);
    void fitNotesRequested();

private:
    bool isMidiTrack(qint64 trackId) const;
    qint64 resolveTargetMidiTrack() const;
    void setTrackInternal(qint64 trackId);
    void refreshFollowTrack(bool emitFitOnChange);
    void applyOpenRequest(const PianoRollOpenRequest& req);
    void subscribeTrackRemoval();

    muse::ContextInject<au::context::IGlobalContext> globalContext { this };
    muse::ContextInject<trackedit::ITrackNavigationController> trackNavigationController { this };
    muse::ContextInject<trackedit::ISelectionController> selectionController { this };

    bool m_initialized = false;
    qint64 m_trackId = -1;
    qreal m_playheadTime = 0.0;
    muse::async::Channel<trackedit::Track> m_trackRemovedChannel;
    muse::async::Channel<muse::secs_t> m_playbackPosChannel;
};
}
