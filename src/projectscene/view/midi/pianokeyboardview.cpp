/*
 * Audacity: A Digital Audio Editor
 */
#include "pianokeyboardview.h"

#include <QMouseEvent>
#include <QPainter>
#include <QWheelEvent>
#include <QtMath>
#include <algorithm>
#include <cmath>
#include <vector>

using namespace au::projectscene;

PianoKeyboardView::PianoKeyboardView(QQuickItem* parent)
    : QQuickPaintedItem(parent)
    , muse::Contextable(muse::iocCtxForQmlObject(this))
{
    setAcceptedMouseButtons(Qt::LeftButton);
    setAcceptHoverEvents(false);
}

void PianoKeyboardView::setBottomPitch(int pitch)
{
    const int clamped = std::clamp(pitch, 0, maxVisibleBottomPitch());
    if (m_bottomPitch == clamped) {
        return;
    }
    m_bottomPitch = clamped;
    emit bottomPitchChanged();
    update();
}

void PianoKeyboardView::setRowHeight(qreal height)
{
    const qreal clamped = std::clamp(height, 2.0, 64.0);
    if (qFuzzyCompare(m_rowHeight, clamped)) {
        return;
    }
    m_rowHeight = clamped;
    emit rowHeightChanged();
    update();
}

void PianoKeyboardView::setHighlightedPitches(const QVariantList& pitches)
{
    if (m_highlightedPitches == pitches) {
        return;
    }
    m_highlightedPitches = pitches;
    emit highlightedPitchesChanged();
    update();
}

void PianoKeyboardView::setWhiteKeyColor(const QColor& color) { if (m_whiteKeyColor != color) { m_whiteKeyColor = color; emit colorsChanged(); update(); } }
void PianoKeyboardView::setBlackKeyColor(const QColor& color) { if (m_blackKeyColor != color) { m_blackKeyColor = color; emit colorsChanged(); update(); } }
void PianoKeyboardView::setKeyBorderColor(const QColor& color) { if (m_keyBorderColor != color) { m_keyBorderColor = color; emit colorsChanged(); update(); } }
void PianoKeyboardView::setHighlightColor(const QColor& color) { if (m_highlightColor != color) { m_highlightColor = color; emit colorsChanged(); update(); } }
void PianoKeyboardView::setLabelColor(const QColor& color) { if (m_labelColor != color) { m_labelColor = color; emit colorsChanged(); update(); } }

bool PianoKeyboardView::isBlackKey(int pitch)
{
    const int pc = ((pitch % 12) + 12) % 12;
    return pc == 1 || pc == 3 || pc == 6 || pc == 8 || pc == 10;
}

QString PianoKeyboardView::octaveName(int pitch)
{
    // MIDI pitch 60 = C4 (middle C)
    const int pc = ((pitch % 12) + 12) % 12;
    static const char* names[12] = { "C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B" };
    const int octave = pitch / 12 - 1;
    return QStringLiteral("%1%2").arg(QLatin1String(names[pc])).arg(octave);
}

int PianoKeyboardView::maxVisibleBottomPitch() const
{
    const int visibleRows = std::max(1, static_cast<int>(std::ceil(height() / std::max(1.0, m_rowHeight))));
    return std::max(0, 127 - visibleRows + 1);
}

qreal PianoKeyboardView::keyY(int pitch) const
{
    return height() - static_cast<qreal>(pitch - m_bottomPitch + 1) * m_rowHeight;
}

int PianoKeyboardView::pitchAtY(qreal y) const
{
    return std::clamp(m_bottomPitch + static_cast<int>((height() - y) / std::max(1.0, m_rowHeight)), 0, 127);
}

void PianoKeyboardView::paint(QPainter* painter)
{
    if (!painter || width() <= 0 || height() <= 0) {
        return;
    }

    painter->setRenderHint(QPainter::Antialiasing, false);
    painter->fillRect(boundingRect(), m_keyBorderColor);

    std::vector<bool> highlighted(128, false);
    for (const QVariant& v : m_highlightedPitches) {
        const int p = v.toInt();
        if (p >= 0 && p < 128) {
            highlighted[p] = true;
        }
    }

    // Draw white keys first, then black keys on top so keys align 1:1 with pitch rows
    const int topPitch = std::min(127, m_bottomPitch + static_cast<int>(std::ceil(height() / m_rowHeight)) + 1);
    const int bottomVisible = std::max(0, m_bottomPitch);

    for (int pass = 0; pass < 2; ++pass) {
        const bool drawBlack = (pass == 1);
        for (int p = bottomVisible; p <= topPitch; ++p) {
            if (isBlackKey(p) != drawBlack) {
                continue;
            }
            const qreal y = keyY(p);
            if (y > height() || y + m_rowHeight < 0) {
                continue;
            }
            const qreal w = drawBlack ? width() * 0.64 : width();
            QRectF keyRect(0.0, y + 0.4, w - 0.5, std::max(1.0, m_rowHeight - 0.8));

            QColor fill = drawBlack ? m_blackKeyColor : m_whiteKeyColor;
            if (highlighted[p]) {
                fill = m_highlightColor;
            }

            painter->fillRect(keyRect, fill);
            painter->setPen(QPen(m_keyBorderColor, 0.6));
            painter->drawRect(keyRect);

            if (!drawBlack && (p % 12) == 0 && m_rowHeight >= 6.0) {
                painter->setPen(m_labelColor);
                QFont font = painter->font();
                font.setPixelSize(std::min(11.0, std::max(7.0, m_rowHeight * 0.85)));
                painter->setFont(font);
                painter->drawText(keyRect.adjusted(2, 0, -2, 0), Qt::AlignVCenter | Qt::AlignRight, octaveName(p));
            }
        }
    }

    // Crisp octave boundary line at C notes
    painter->setPen(QPen(m_keyBorderColor, 1.0));
    for (int p = bottomVisible; p <= topPitch; ++p) {
        if (p % 12 == 0) {
            const qreal y = keyY(p);
            painter->drawLine(QPointF(0, y), QPointF(width(), y));
        }
    }
}


void PianoKeyboardView::mousePressEvent(QMouseEvent* event)
{
    if (!event || event->button() != Qt::LeftButton) {
        event->ignore();
        return;
    }
    m_pressing = true;
    m_dragged = false;
    m_pressPos = event->position();
    m_pressBottomPitch = m_bottomPitch;
    event->accept();
}

void PianoKeyboardView::mouseMoveEvent(QMouseEvent* event)
{
    if (!m_pressing || !event) {
        event->ignore();
        return;
    }
    const qreal dy = event->position().y() - m_pressPos.y();
    if (std::abs(dy) > 2.0) {
        m_dragged = true;
    }
    if (m_dragged) {
        const int steps = static_cast<int>(std::llround(dy / std::max(1.0, m_rowHeight)));
        emit bottomPitchShiftRequested(std::clamp(m_pressBottomPitch + steps, 0, maxVisibleBottomPitch()));
    }
    event->accept();
}

void PianoKeyboardView::mouseReleaseEvent(QMouseEvent* event)
{
    if (!m_pressing || !event) {
        event->ignore();
        return;
    }
    m_pressing = false;
    if (!m_dragged) {
        const int pitch = pitchAtY(event->position().y());
        const int visibleRows = std::max(1, static_cast<int>(height() / std::max(1.0, m_rowHeight)));
        emit bottomPitchShiftRequested(std::clamp(pitch - visibleRows / 2, 0, maxVisibleBottomPitch()));
    }
    event->accept();
}

void PianoKeyboardView::wheelEvent(QWheelEvent* event)
{
    if (!event) {
        return;
    }
    const int deltaY = event->angleDelta().y();
    if (deltaY != 0) {
        const int step = (deltaY > 0 ? 2 : -2) * (event->modifiers().testFlag(Qt::ShiftModifier) ? 12 : 1);
        emit bottomPitchShiftRequested(std::clamp(m_bottomPitch + step, 0, maxVisibleBottomPitch()));
    }
    event->accept();
}
