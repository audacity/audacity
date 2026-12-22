/*
* Audacity: A Digital Audio Editor
*/
#include "volumepressuremeteritem.h"

#include <QLinearGradient>
#include <QPainter>
#include <QPainterPath>
#include <QRegion>
#include <QtMath>

#include <algorithm>

#include "playback/playbacktypes.h"

using au::playback::PlaybackMeterStyle;

namespace au::projectscene {
namespace {
constexpr qreal CORNER_RADIUS = 2.0;
constexpr int CLIP_INDICATOR_GAP = 2;

void buildRoundedRectPath(QPainterPath& path, qreal x, qreal y, qreal w, qreal h, qreal radius, bool roundTop, bool roundBottom)
{
    if (roundTop) {
        path.moveTo(x + radius, y);
        path.lineTo(x + w - radius, y);
        path.arcTo(QRectF(x + w - 2 * radius, y, 2 * radius, 2 * radius), 90, -90);
    } else {
        path.moveTo(x, y);
        path.lineTo(x + w, y);
    }

    if (roundBottom) {
        path.lineTo(x + w, y + h - radius);
        path.arcTo(QRectF(x + w - 2 * radius, y + h - 2 * radius, 2 * radius, 2 * radius), 0, -90);
        path.lineTo(x + radius, y + h);
        path.arcTo(QRectF(x, y + h - 2 * radius, 2 * radius, 2 * radius), 270, -90);
    } else {
        path.lineTo(x + w, y + h);
        path.lineTo(x, y + h);
    }

    if (roundTop) {
        path.lineTo(x, y + radius);
        path.arcTo(QRectF(x, y, 2 * radius, 2 * radius), 180, -90);
    } else {
        path.lineTo(x, y);
    }

    path.closeSubpath();
}

void fillRoundedRect(QPainter& p, const QBrush& brush, qreal x, qreal y, qreal w, qreal h, qreal radius, bool roundTop, bool roundBottom)
{
    QPainterPath path;
    buildRoundedRectPath(path, x, y, w, h, radius, roundTop, roundBottom);
    p.fillPath(path, brush);
}
}

VolumePressureMeterItem::VolumePressureMeterItem(QQuickItem* parent)
    : VolumePressureMeterItemBase(parent)
{
}

void VolumePressureMeterItem::paint(QPainter* painter)
{
    if (!painter) {
        return;
    }
    painter->setRenderHint(QPainter::Antialiasing, true);
    painter->setRenderHint(QPainter::SmoothPixmapTransform, true);

    if (hasClipIndicator()) {
        // Nothing is painted in the gap between the clip indicator and the meter
        const QRect gap(0, clipIndicatorHeight(), qCeil(width()), CLIP_INDICATOR_GAP);
        painter->setClipRegion(QRegion(boundingRect().toAlignedRect()).subtracted(gap), Qt::IntersectClip);
    }

    drawBackground(*painter);

    if (hasClipIndicator()) {
        drawClippedIndicator(*painter);
    }

    drawMeterBar(*painter);

    if (hasOutline()) {
        drawOutline(*painter);
    }
}

void VolumePressureMeterItem::setIndicatorWidth(qreal v)
{
    if (m_indicatorWidth == v) {
        return;
    }
    m_indicatorWidth = v;
    setWidth(v);
    emit indicatorWidthChanged();
    update();
}

void VolumePressureMeterItem::setShowClippedInfo(bool v)
{
    if (m_showClippedInfo == v) {
        return;
    }
    m_showClippedInfo = v;
    emit showClippedInfoChanged();
    update();
}

void VolumePressureMeterItem::setOverloadHeight(int v)
{
    if (m_overloadHeight == v) {
        return;
    }
    m_overloadHeight = v;
    emit overloadHeightChanged();
    update();
}

bool VolumePressureMeterItem::isClipping() const
{
    return updatedVolumePressure() >= maxDisplayedVolumePressure();
}

//! The overload area has to be tall enough for both the clip indicator and the gap
bool VolumePressureMeterItem::hasClipIndicator() const
{
    return m_showClippedInfo && m_overloadHeight > CLIP_INDICATOR_GAP;
}

int VolumePressureMeterItem::clipIndicatorHeight() const
{
    return std::max(0, m_overloadHeight - CLIP_INDICATOR_GAP);
}

//! Area the bar and the peak markers are drawn in, inside the outline if there is one
QRectF VolumePressureMeterItem::barRect() const
{
    const qreal inset = outlineWidth();
    return QRectF(inset, m_overloadHeight + inset, m_indicatorWidth - 2 * inset, height() - m_overloadHeight - 2 * inset);
}

qreal VolumePressureMeterItem::indicatorHeight() const
{
    return barRect().height();
}

qreal VolumePressureMeterItem::sampleValueToHeight(qreal sampleValue) const
{
    if (!meterModel()) {
        return 0.0;
    }
    return indicatorHeight() * meterModel()->sampleToPosition(sampleValue);
}

void VolumePressureMeterItem::drawBackground(QPainter& p) const
{
    QPainterPath path;
    buildRoundedRectPath(path, 0, 0, m_indicatorWidth, height(), CORNER_RADIUS, true, true);
    p.fillPath(path, meterBackgroundColor());
    // An outline is drawn last instead, see drawOutline()
    if (!hasOutline() && meterStrokeColor().isValid() && meterStrokeColor().alpha() > 0) {
        p.setPen(QPen(meterStrokeColor(), 1));
        p.drawPath(path);
    }
}

qreal VolumePressureMeterItem::outlineWidth() const
{
    qreal smallestSide = std::min(m_indicatorWidth, height() - m_overloadHeight);
    if (hasClipIndicator()) {
        smallestSide = std::min<qreal>(smallestSide, clipIndicatorHeight());
    }

    return outlineWidthFor(smallestSide);
}

bool VolumePressureMeterItem::hasOutline() const
{
    return outlineWidth() > 0;
}

void VolumePressureMeterItem::drawOutline(QPainter& p) const
{
    // Inset by half the pen width so the whole stroke falls inside the item
    const qreal strokeWidth = outlineWidth();
    const qreal inset = strokeWidth / 2;
    const qreal w = m_indicatorWidth - strokeWidth;
    const qreal radius = std::max(0.0, CORNER_RADIUS - inset);

    QPainterPath path;
    if (hasClipIndicator()) {
        buildRoundedRectPath(path, inset, inset, w, clipIndicatorHeight() - strokeWidth, radius, true, false);
        buildRoundedRectPath(path, inset, m_overloadHeight + inset, w, height() - m_overloadHeight - strokeWidth, radius, false, true);
    } else {
        buildRoundedRectPath(path, inset, inset, w, height() - strokeWidth, radius, true, true);
    }

    p.setPen(QPen(meterStrokeColor(), strokeWidth));
    p.drawPath(path);
}

void VolumePressureMeterItem::drawClippedIndicator(QPainter& p) const
{
    const QColor color = clipped() ? clippedColor() : noClippedColor();
    QPainterPath path;
    buildRoundedRectPath(path, 0, 0, m_indicatorWidth, clipIndicatorHeight(), CORNER_RADIUS, true, false);
    p.fillPath(path, color);
}

void VolumePressureMeterItem::drawClipping(QPainter& p) const
{
    QPainterPath path;
    buildRoundedRectPath(path, 0, 0, m_indicatorWidth, height(), CORNER_RADIUS, true, true);
    p.fillPath(path, clippedColor());
}

void VolumePressureMeterItem::drawBar(QPainter& p, const QBrush& brush, qreal barHeight) const
{
    const QRectF area = barRect();
    const qreal radius = std::max(0.0, CORNER_RADIUS - outlineWidth());
    fillRoundedRect(p, brush, area.left(), area.bottom() - barHeight, area.width(), barHeight, radius, false, true);
}

void VolumePressureMeterItem::drawMeterBar(QPainter& p)
{
    if (!meterModel()) {
        return;
    }
    switch (meterModel()->meterStyle()) {
    case PlaybackMeterStyle::MeterStyle::Default:
        drawBarStyleDefault(p);
        break;
    case PlaybackMeterStyle::MeterStyle::RMS:
        drawBarStyleRMS(p);
        break;
    case PlaybackMeterStyle::MeterStyle::Gradient:
        drawBarStyleGradient(p);
        break;
    }
}

void VolumePressureMeterItem::drawBarStyleDefault(QPainter& p)
{
    if (isClipping()) {
        drawClipping(p);
        return;
    }
    const qreal h = sampleValueToHeight(updatedVolumePressure());
    if (h > 0) {
        drawBar(p, defaultColor(), h);
    }
    drawPeakMarkers(p);
}

void VolumePressureMeterItem::drawBarStyleRMS(QPainter& p)
{
    if (isClipping()) {
        drawClipping(p);
        return;
    }
    const qreal yRMS = sampleValueToHeight(currentRMS());
    const qreal yPeak = sampleValueToHeight(currentVolumePressure());

    if (yRMS > 0) {
        drawBar(p, rmsColor(), yPeak);
        const QRectF area = barRect();
        p.fillRect(QRectF(area.left(), area.bottom() - yPeak, area.width(), yPeak - yRMS), rmsOverlayColor());
    }

    drawPeakMarkers(p);
}

void VolumePressureMeterItem::drawBarStyleGradient(QPainter& p)
{
    if (isClipping()) {
        drawClipping(p);
        return;
    }

    const qreal h = sampleValueToHeight(updatedVolumePressure());
    if (h > 0) {
        const QRectF area = barRect();
        QLinearGradient grad(0, area.top(), 0, area.bottom());
        grad.setColorAt(0.0, gradientColorRed());
        grad.setColorAt(0.2, gradientColorYellow());
        grad.setColorAt(1.0, gradientColorGreen());
        drawBar(p, grad, h);
    }
    drawPeakMarkers(p);
}

void VolumePressureMeterItem::drawPeakMarkers(QPainter& p)
{
    const QRectF area = barRect();
    const qreal recentH = sampleValueToHeight(recentPeak());
    if (recentH > 0) {
        p.fillRect(QRectF(area.left(), area.bottom() - recentH, area.width(), 1), recentPeakMarkerColor());
    }
    const qreal maxH = sampleValueToHeight(maxPeak());
    if (maxH > 0) {
        p.fillRect(QRectF(area.left(), area.bottom() - maxH, area.width(), 1), maxPeakMarkerColor());
    }
}
}
