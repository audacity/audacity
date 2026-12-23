/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <QColor>
#include <QQuickPaintedItem>

#include "modularity/ioc.h"
#include "async/asyncable.h"
#include "async/notifylist.h"
#include "context/iglobalcontext.h"
#include "trackedit/itrackeditproject.h"

namespace au::projectscene {
//! Non-interactive MIDI note overview drawn inside a track lane on the timeline.
//! Accepts no mouse buttons so navigation, selection and seeking pass through to the canvas.
class MidiTrackPreview : public QQuickPaintedItem, public muse::Contextable, public muse::async::Asyncable
{
    Q_OBJECT

    Q_PROPERTY(qint64 trackId READ trackId WRITE setTrackId NOTIFY trackIdChanged FINAL)
    Q_PROPERTY(QColor trackColor READ trackColor WRITE setTrackColor NOTIFY trackColorChanged FINAL)
    Q_PROPERTY(qreal startTime READ startTime WRITE setStartTime NOTIFY startTimeChanged FINAL)
    Q_PROPERTY(qreal pixelsPerSecond READ pixelsPerSecond WRITE setPixelsPerSecond NOTIFY pixelsPerSecondChanged FINAL)
    Q_PROPERTY(int noteCount READ noteCount NOTIFY noteCountChanged FINAL)

public:
    explicit MidiTrackPreview(QQuickItem* parent = nullptr);

    qint64 trackId() const { return m_trackId; }
    void setTrackId(qint64 trackId);

    QColor trackColor() const { return m_trackColor; }
    void setTrackColor(const QColor& color);

    qreal startTime() const { return m_startTime; }
    void setStartTime(qreal t);

    qreal pixelsPerSecond() const { return m_pixelsPerSecond; }
    void setPixelsPerSecond(qreal pps);

    int noteCount() const { return static_cast<int>(m_notes.size()); }

    Q_INVOKABLE void init();

    void paint(QPainter* painter) override;

signals:
    void trackIdChanged();
    void trackColorChanged();
    void startTimeChanged();
    void pixelsPerSecondChanged();
    void noteCountChanged();

private:
    void loadNotes();
    void reloadNotesData();

    muse::ContextInject<au::context::IGlobalContext> globalContext { this };

    bool m_initialized = false;
    bool m_hasNoteSubscription = false;
    qint64 m_trackId = -1;
    QColor m_trackColor { 0x5b, 0x8f, 0xf9 };
    qreal m_startTime = 0.0;
    qreal m_pixelsPerSecond = 100.0;
    trackedit::Notes m_notes;
    muse::async::NotifyList<trackedit::Note> m_noteListHolder;
};
}
