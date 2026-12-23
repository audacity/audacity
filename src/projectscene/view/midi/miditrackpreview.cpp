/*
 * Audacity: A Digital Audio Editor
 */
#include "miditrackpreview.h"

#include <QPainter>
#include <QPainterPath>
#include <QtMath>
#include <algorithm>

using namespace au::projectscene;

MidiTrackPreview::MidiTrackPreview(QQuickItem* parent)
    : QQuickPaintedItem(parent)
    , muse::Contextable(muse::iocCtxForQmlObject(this))
{
    // Never consume mouse input: track selection, seeking and marquee stay on the timeline canvas.
    setAcceptedMouseButtons(Qt::NoButton);
    setAcceptHoverEvents(false);
}

void MidiTrackPreview::setTrackId(qint64 trackId)
{
    if (m_trackId == trackId) {
        return;
    }
    m_trackId = trackId;
    emit trackIdChanged();
    if (m_initialized) {
        loadNotes();
    }
}

void MidiTrackPreview::setTrackColor(const QColor& color)
{
    if (m_trackColor != color) {
        m_trackColor = color;
        emit trackColorChanged();
        update();
    }
}

void MidiTrackPreview::setStartTime(qreal t)
{
    if (qFuzzyCompare(m_startTime, t)) {
        return;
    }
    m_startTime = t;
    emit startTimeChanged();
    update();
}

void MidiTrackPreview::setPixelsPerSecond(qreal pps)
{
    pps = std::clamp(pps, 0.5, 200000.0);
    if (qFuzzyCompare(m_pixelsPerSecond, pps)) {
        return;
    }
    m_pixelsPerSecond = pps;
    emit pixelsPerSecondChanged();
    update();
}

void MidiTrackPreview::init()
{
    if (m_initialized) {
        return;
    }
    m_initialized = true;

    if (globalContext()) {
        globalContext()->currentTrackeditProjectChanged().onNotify(this, [this]() {
            loadNotes();
        }, muse::async::Asyncable::Mode::SetReplace);
    }
    loadNotes();
}

void MidiTrackPreview::loadNotes()
{
    if (m_hasNoteSubscription) {
        m_noteListHolder.disconnect(this);
        m_hasNoteSubscription = false;
    }
    m_notes.clear();

    const trackedit::ITrackeditProjectPtr prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj || m_trackId < 0 || !prj->track(static_cast<trackedit::TrackId>(m_trackId)).has_value()) {
        emit noteCountChanged();
        update();
        return;
    }

    m_noteListHolder = prj->noteList(static_cast<trackedit::TrackId>(m_trackId));
    m_notes.assign(m_noteListHolder.begin(), m_noteListHolder.end());

    m_noteListHolder.onChanged(this, [this]() { reloadNotesData(); }, muse::async::Asyncable::Mode::SetReplace);
    m_noteListHolder.onItemAdded(this, [this](const trackedit::Note&) { reloadNotesData(); }, muse::async::Asyncable::Mode::SetReplace);
    m_noteListHolder.onItemChanged(this, [this](const trackedit::Note&) { reloadNotesData(); }, muse::async::Asyncable::Mode::SetReplace);
    m_noteListHolder.onItemRemoved(this, [this](const trackedit::Note&) { reloadNotesData(); }, muse::async::Asyncable::Mode::SetReplace);
    m_hasNoteSubscription = true;

    emit noteCountChanged();
    update();
}

void MidiTrackPreview::reloadNotesData()
{
    const trackedit::ITrackeditProjectPtr prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj || m_trackId < 0) {
        m_notes.clear();
    } else {
        const trackedit::Notes updated = prj->noteList(static_cast<trackedit::TrackId>(m_trackId));
        m_notes = updated;
    }
    emit noteCountChanged();
    update();
}

void MidiTrackPreview::paint(QPainter* painter)
{
    if (!painter || width() <= 0 || height() <= 0) {
        return;
    }

    const qreal w = width();
    const qreal h = height();
    const qreal bottomInset = 2.0;
    const qreal laneH = std::max(0.0, h - bottomInset);

    // Subtle track-color tinted clip background and accent border, like an audio region.
    painter->fillRect(QRectF(0.0, 0.0, w, laneH), QColor(40, 40, 46));
    QColor tint = m_trackColor;
    tint.setAlpha(26);
    painter->fillRect(QRectF(0.0, 0.0, w, laneH), tint);
    painter->fillRect(QRectF(0.0, 0.0, w, 2.0), QColor(m_trackColor.red(), m_trackColor.green(), m_trackColor.blue(), 170));

    if (m_notes.empty()) {
        return;
    }

    const qreal pps = std::max(0.5, m_pixelsPerSecond);
    const double tStart = m_startTime;
    const double tEnd = m_startTime + w / pps;

    int minP = 127;
    int maxP = 0;
    for (const auto& n : m_notes) {
        minP = std::min(minP, n.pitch);
        maxP = std::max(maxP, n.pitch);
    }
    minP = std::max(0, minP - 2);
    maxP = std::min(127, maxP + 2);
    if (maxP - minP < 12) {
        const int pad = (12 - (maxP - minP)) / 2;
        minP = std::max(0, minP - pad);
        maxP = std::min(127, maxP + pad);
    }
    const double pitchSpan = std::max(1, maxP - minP);

    painter->save();
    painter->setClipRect(QRectF(0.0, 2.0, w, laneH - 2.0));
    painter->setRenderHint(QPainter::Antialiasing, true);

    const qreal innerTop = 6.0;
    const qreal innerH = std::max(4.0, laneH - innerTop - 5.0);
    const qreal barH = std::clamp(innerH / pitchSpan * 1.1, 2.5, 9.0);

    QColor fill = m_trackColor.lighter(112);
    QColor border = m_trackColor.darker(125);

    for (const auto& n : m_notes) {
        if (n.startTime + n.duration < tStart || n.startTime > tEnd) {
            continue;
        }
        const qreal x1 = static_cast<qreal>((n.startTime - m_startTime) * pps);
        const qreal x2 = static_cast<qreal>((n.startTime + n.duration - m_startTime) * pps);
        const qreal rw = std::max(2.0, x2 - x1);
        const double rel = (static_cast<double>(n.pitch) - minP) / pitchSpan;
        const qreal y = innerTop + (1.0 - rel) * std::max(0.0, innerH - barH);

        const QRectF rect(x1, y, rw, barH);
        QPainterPath path;
        path.addRoundedRect(rect, 1.5, 1.5);
        painter->fillPath(path, fill);
        painter->setPen(QPen(border, 0.8));
        painter->drawPath(path);
    }

    painter->restore();
}
