/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <chrono>
#include <map>
#include <string>
#include <optional>
#include <set>

#include <QColor>
#include <QPointF>
#include <QQuickPaintedItem>
#include <QVariantList>

#include "modularity/ioc.h"
#include "async/asyncable.h"
#include "context/iglobalcontext.h"
#include "trackedit/itrackeditinteraction.h"
#include "framework/rcommand/icommanddispatcher.h"
#include "global/async/channel.h"

namespace au::projectscene {
class PianoRollView : public QQuickPaintedItem, public muse::Contextable, public muse::async::Asyncable
{
    Q_OBJECT

    Q_PROPERTY(qint64 trackId READ trackId WRITE setTrackId NOTIFY trackIdChanged FINAL)
    Q_PROPERTY(qreal startTime READ startTime WRITE setStartTime NOTIFY startTimeChanged FINAL)
    Q_PROPERTY(qreal pixelsPerSecond READ pixelsPerSecond WRITE setPixelsPerSecond NOTIFY pixelsPerSecondChanged FINAL)
    Q_PROPERTY(qreal rowHeight READ rowHeight WRITE setRowHeight NOTIFY rowHeightChanged FINAL)
    Q_PROPERTY(int bottomPitch READ bottomPitch WRITE setBottomPitch NOTIFY bottomPitchChanged FINAL)
    Q_PROPERTY(qreal velocityLaneHeight READ velocityLaneHeight WRITE setVelocityLaneHeight NOTIFY velocityLaneHeightChanged FINAL)
    Q_PROPERTY(qreal gridHeight READ gridHeight NOTIFY gridHeightChanged FINAL)
    Q_PROPERTY(qreal gridDuration READ gridDuration WRITE setGridDuration NOTIFY gridDurationChanged FINAL)
    Q_PROPERTY(bool snapEnabled READ snapEnabled WRITE setSnapEnabled NOTIFY snapEnabledChanged FINAL)
    Q_PROPERTY(int toolMode READ toolMode WRITE setToolMode NOTIFY toolModeChanged FINAL)
    Q_PROPERTY(int defaultVelocity READ defaultVelocity WRITE setDefaultVelocity NOTIFY defaultVelocityChanged FINAL)
    Q_PROPERTY(qreal defaultNoteDuration READ defaultNoteDuration WRITE setDefaultNoteDuration NOTIFY defaultNoteDurationChanged FINAL)
    Q_PROPERTY(qreal tempo READ tempo NOTIFY tempoChanged FINAL)
    Q_PROPERTY(bool auditionEnabled READ auditionEnabled WRITE setAuditionEnabled NOTIFY auditionEnabledChanged FINAL)
    Q_PROPERTY(qreal playheadTime READ playheadTime WRITE setPlayheadTime NOTIFY playheadTimeChanged FINAL)

    Q_PROPERTY(int selectedCount READ selectedCount NOTIFY selectedCountChanged FINAL)
    Q_PROPERTY(int noteCount READ noteCount NOTIFY noteCountChanged FINAL)
    Q_PROPERTY(bool hasSelection READ hasSelection NOTIFY selectedCountChanged FINAL)
    Q_PROPERTY(QVariantList selectedPitches READ selectedPitches NOTIFY selectedPitchesChanged FINAL)

    Q_PROPERTY(QColor backgroundColor READ backgroundColor WRITE setBackgroundColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor blackKeyRowColor READ blackKeyColor WRITE setBlackKeyColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor gridLineColor READ gridLineColor WRITE setGridColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor barLineColor READ barLineColor WRITE setBarLineColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor noteColor READ noteColor WRITE setNoteColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor selectedNoteColor READ selectedNoteColor WRITE setSelectedNoteColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor velocityLaneBackgroundColor READ velocityLaneBackgroundColor WRITE setVelocityLaneBackgroundColor NOTIFY colorsChanged FINAL)

public:
    explicit PianoRollView(QQuickItem* parent = nullptr);

    static double noteTimeToLocalX(double time, double startTime, double pixelsPerSecond);
    static double localXToNoteTime(double x, double startTime, double pixelsPerSecond);
    static double pitchToY(int pitch, int bottomPitch, qreal rowHeight, qreal gridHeight);
    static int yToPitch(qreal y, int bottomPitch, qreal rowHeight, qreal gridHeight);
    static double snapTimeToGrid(double time, double gridDuration, bool enabled);
    static double clampNoteDuration(double duration);

    qint64 trackId() const { return m_trackId; }
    void setTrackId(qint64 trackId);
    qreal startTime() const { return m_startTime; }
    void setStartTime(qreal t);
    qreal pixelsPerSecond() const { return m_pixelsPerSecond; }
    void setPixelsPerSecond(qreal pps);
    qreal rowHeight() const { return m_rowHeight; }
    void setRowHeight(qreal h);
    int bottomPitch() const { return m_bottomPitch; }
    void setBottomPitch(int pitch);
    qreal velocityLaneHeight() const { return m_velocityLaneHeight; }
    void setVelocityLaneHeight(qreal h);
    qreal gridHeight() const { return std::max(0.0, height() - m_velocityLaneHeight); }
    qreal gridDuration() const { return m_gridDuration; }
    void setGridDuration(qreal d);
    bool snapEnabled() const { return m_snapEnabled; }
    void setSnapEnabled(bool enabled);
    int toolMode() const { return m_toolMode; }
    void setToolMode(int mode);
    int defaultVelocity() const { return m_defaultVelocity; }
    void setDefaultVelocity(int velocity);
    qreal defaultNoteDuration() const { return m_defaultNoteDuration; }
    void setDefaultNoteDuration(qreal d);
    qreal tempo() const { return m_bpm; }
    bool auditionEnabled() const { return m_auditionEnabled; }
    void setAuditionEnabled(bool enabled);
    qreal playheadTime() const { return m_playheadTime; }
    void setPlayheadTime(qreal t);

    int selectedCount() const { return static_cast<int>(m_selectedIds.size()); }
    int noteCount() const { return static_cast<int>(m_noteList.size()); }
    bool hasSelection() const { return !m_selectedIds.empty(); }
    QVariantList selectedPitches() const;

    QColor backgroundColor() const { return m_backgroundColor; }
    void setBackgroundColor(const QColor& c);
    QColor blackKeyColor() const { return m_blackKeyRowColor; }
    void setBlackKeyColor(const QColor& c) { m_blackKeyRowColor = c; emit colorsChanged(); update(); }
    QColor gridLineColor() const { return m_gridLineColor; }
    void setGridColor(const QColor& c) { m_gridLineColor = c; emit colorsChanged(); update(); }
    QColor barLineColor() const { return m_barLineColor; }
    void setBarLineColor(const QColor& c) { m_barLineColor = c; emit colorsChanged(); update(); }
    QColor noteColor() const { return m_noteColor; }
    void setNoteColor(const QColor& c);
    QColor selectedNoteColor() const { return m_selectedNoteColor; }
    void setSelectedNoteColor(const QColor& c);
    QColor velocityLaneBackgroundColor() const { return m_velocityLaneBackgroundColor; }
    void setVelocityLaneBackgroundColor(const QColor& c) { m_velocityLaneBackgroundColor = c; emit colorsChanged(); update(); }

    Q_INVOKABLE void init();
    Q_INVOKABLE void selectAllNotes();
    Q_INVOKABLE void clearSelection();
    Q_INVOKABLE void deleteSelectedNotes();
    Q_INVOKABLE void deleteAllNotes();
    Q_INVOKABLE void transposeSelectedNotes(int semitones);
    Q_INVOKABLE void setSelectedNotesVelocity(int velocity);
    Q_INVOKABLE int selectedVelocity() const;
    Q_INVOKABLE void quantizeSelectedNotes();
    Q_INVOKABLE void fitToNotes();
    Q_INVOKABLE void zoomPitch(qreal factor);
    Q_INVOKABLE void scrollPitch(int semitones);
    Q_INVOKABLE void importMidi();
    Q_INVOKABLE void exportMidi();
    Q_INVOKABLE void pasteClipboard();
    Q_INVOKABLE void previewPitch(int pitch);

    void paint(QPainter* painter) override;

signals:
    void trackIdChanged();
    void startTimeChanged();
    void pixelsPerSecondChanged();
    void rowHeightChanged();
    void bottomPitchChanged();
    void velocityLaneHeightChanged();
    void gridHeightChanged();
    void gridDurationChanged();
    void snapEnabledChanged();
    void toolModeChanged();
    void defaultVelocityChanged();
    void defaultNoteDurationChanged();
    void tempoChanged();
    void auditionEnabledChanged();
    void playheadTimeChanged();
    void selectedCountChanged();
    void noteCountChanged();
    void selectedPitchesChanged();
    void colorsChanged();

    void contextMenuRequested(qreal localX, qreal localY);
    void wheelScrolled(qreal mouseXLocal, qreal pixelDeltaX, qreal pixelDeltaY, qreal angleDeltaY, int modifiers);
    void fitRequested(qreal startTime, qreal endTime);

protected:
    void mousePressEvent(QMouseEvent* event) override;
    void mouseMoveEvent(QMouseEvent* event) override;
    void mouseReleaseEvent(QMouseEvent* event) override;
    void mouseDoubleClickEvent(QMouseEvent* event) override;
    void hoverMoveEvent(QHoverEvent* event) override;
    void hoverLeaveEvent(QHoverEvent* event) override;
    void wheelEvent(QWheelEvent* event) override;
    void keyPressEvent(QKeyEvent* event) override;
    bool event(QEvent* event) override;

private:
    enum class DragKind { None, Move, ResizeLeft, ResizeRight, DrawNote, Marquee, Velocity };
    enum class EdgeZone { None = 0, Left = -1, Right = 1 };

    void loadNotes();
    void subscribeProjectChannels();
    void reloadTempo();
    void reloadNotesData();
    void notifyDataAndSelectionChanged();
    void pruneSelection();
    void auditionNotes(const std::vector<int>& pitches, double durationSec, int velocity = -1, bool force = false);
    void auditionSelectedNotes(double durationSec = 0.32);
    void cancelActiveDrag();
    void commitPreviewChanges();

    double effectiveGridDuration() const;
    double minNoteDuration() const { return trackedit::MIN_NOTE_DURATION; }
    double snapTime(double time, Qt::KeyboardModifiers mods = Qt::NoModifier) const;
    qreal noteHeightPx() const { return std::max(1.5, m_rowHeight - 1.0); }

    trackedit::NoteKey noteKeyAt(qreal lx, qreal ly, EdgeZone* edge = nullptr) const;
    std::vector<trackedit::Note> effectiveNotes() const;
    const trackedit::Note* findDomainNote(int64_t itemId) const;
    bool isSelected(int64_t itemId) const { return m_selectedIds.count(itemId) > 0; }
    void setSelectedInternal(const std::set<int64_t>& ids);
    trackedit::NoteKeyList selectedKeys() const;

    void updateMovePreview(const QPointF& pos, Qt::KeyboardModifiers mods);
    void updateResizePreview(const QPointF& pos, Qt::KeyboardModifiers mods, bool leftEdge);
    void updateDrawPreview(const QPointF& pos, Qt::KeyboardModifiers mods);
    void updateVelocityPreview(const QPointF& pos);
    void applyMarqueeSelection(bool addToExisting);

    bool isGridShortcutEvent(const QKeyEvent* keyEvent) const;

    bool m_initialized = false;
    qint64 m_trackId = -1;
    qreal m_startTime = 0.0;
    qreal m_pixelsPerSecond = 100.0;
    qreal m_rowHeight = 8.0;
    int m_bottomPitch = 48;
    qreal m_velocityLaneHeight = 0.0;
    qreal m_gridDuration = 0.0;
    bool m_snapEnabled = true;
    int m_toolMode = 0;
    int m_defaultVelocity = trackedit::DEFAULT_NOTE_VELOCITY;
    qreal m_defaultNoteDuration = 0.0;

    double m_bpm = 120.0;
    bool m_auditionEnabled = true;
    qreal m_playheadTime = 0.0;
    int m_timeSigUpper = 4;
    int m_timeSigLower = 4;

    QColor m_backgroundColor { 0x2a, 0x2a, 0x2e };
    QColor m_blackKeyRowColor { 0, 0, 0, 40 };
    QColor m_gridLineColor { 255, 255, 255, 18 };
    QColor m_barLineColor { 255, 255, 255, 45 };
    QColor m_noteColor { 0x3d, 0x9b, 0xd6 };
    QColor m_selectedNoteColor { 0x5c, 0xb8, 0xf5 };
    QColor m_velocityLaneBackgroundColor { 0x20, 0x20, 0x23 };

    muse::ContextInject<au::context::IGlobalContext> globalContext { this };
    muse::ContextInject<trackedit::ITrackeditInteraction> trackeditInteraction { this };
    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher { this };

    muse::async::NotifyList<trackedit::Note> m_noteList;
    bool m_hasNoteListSubscription = false;
    muse::async::Channel<trackedit::TimeSignature> m_tempoChannel;
    muse::async::Channel<trackedit::Track> m_trackChangedChannel;
    muse::async::Channel<trackedit::Track> m_trackRemovedChannel;
    std::set<int64_t> m_selectedIds;

    DragKind m_dragKind = DragKind::None;
    QPointF m_pressPos;
    QPointF m_lastPos;
    int64_t m_pressNoteId = -1;
    bool m_movedDuringDrag = false;
    bool m_ignoreNextRelease = false;
    std::map<int64_t, trackedit::Note> m_dragOriginalNotes;
    std::map<int64_t, trackedit::Note> m_previewNotes;
    std::optional<trackedit::Note> m_drawPreviewNote;
    QPointF m_marqueeEnd;
    bool m_marqueeAdditive = false;

    qreal m_hoverX = 0.0;
    qreal m_hoverY = 0.0;
    bool m_hoverValid = false;
    int64_t m_hoverNoteId = -1;
    bool m_lastPressWasEmptyGrid = false;
    bool m_initialPitchFitDone = false;
    std::string m_auditionInstrumentRef;
    int m_lastDragChimePitch = -1;
    std::chrono::steady_clock::time_point m_lastChimeTime {};
};
}
