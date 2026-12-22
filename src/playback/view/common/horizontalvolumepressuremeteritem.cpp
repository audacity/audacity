/*
* Audacity: A Digital Audio Editor
*/
#include "horizontalvolumepressuremeteritem.h"

#include <QLinearGradient>
#include <QPainter>
#include <QPainterPath>

#include <algorithm>
#include <cmath>

#include "playbacktypes.h"

namespace au::playback {
HorizontalVolumePressureMeterItem::HorizontalVolumePressureMeterItem(QQuickItem* parent)
    : VolumePressureMeterItemBase(parent)
{
}

void HorizontalVolumePressureMeterItem::paint(QPainter* painter)
{
    if (!painter) {
        return;
    }
    painter->setRenderHint(QPainter::Antialiasing, true);
    painter->setRenderHint(QPainter::SmoothPixmapTransform, true);

    drawBackground(*painter);

    if (m_showOverload) {
        drawClippedIndicator(*painter);
    }

    drawMeterBar(*painter);

    if (hasOutline()) {
        drawOutline(*painter);
    }
}

void HorizontalVolumePressureMeterItem::setShowOverload(bool v)
{
    if (m_showOverload == v) {
        return;
    }
    m_showOverload = v;
    emit showOverloadChanged();
    update();
}

void HorizontalVolumePressureMeterItem::setOverloadWidth(int v)
{
    if (m_overloadWidth == v) {
        return;
    }
    m_overloadWidth = v;
    emit overloadWidthChanged();
    emit overloadTotalSpaceChanged();
    update();
}

void HorizontalVolumePressureMeterItem::setOverloadSpacing(int v)
{
    if (m_overloadSpacing == v) {
        return;
    }
    m_overloadSpacing = v;
    emit overloadSpacingChanged();
    emit overloadTotalSpaceChanged();
    update();
}

bool HorizontalVolumePressureMeterItem::isClipping() const
{
    return currentVolumePressure() >= maxDisplayedVolumePressure();
}

qreal HorizontalVolumePressureMeterItem::indicatorWidth() const
{
    return width() - overloadTotalSpace();
}

qreal HorizontalVolumePressureMeterItem::sampleValueToWidth(qreal sampleValue) const
{
    if (!meterModel()) {
        return 0.0;
    }
    return std::floor(barRect().width() * meterModel()->sampleToPosition(sampleValue));
}

//! Area the bar and the peak markers are drawn in, inside the outline if there is one
QRectF HorizontalVolumePressureMeterItem::barRect() const
{
    const qreal inset = outlineWidth();
    return QRectF(inset, inset, indicatorWidth() - 2 * inset, height() - 2 * inset);
}

qreal HorizontalVolumePressureMeterItem::outlineWidth() const
{
    qreal smallestSide = std::min(indicatorWidth(), height());
    if (m_showOverload) {
        smallestSide = std::min<qreal>(smallestSide, m_overloadWidth);
    }

    return outlineWidthFor(smallestSide);
}

bool HorizontalVolumePressureMeterItem::hasOutline() const
{
    return outlineWidth() > 0;
}

void HorizontalVolumePressureMeterItem::drawBackground(QPainter& p) const
{
    const QRectF rect(0, 0, indicatorWidth(), height());
    p.fillRect(rect, meterBackgroundColor());
    // An outline is drawn last instead, see drawOutline()
    if (!hasOutline() && meterStrokeColor().isValid() && meterStrokeColor().alpha() > 0) {
        p.setPen(QPen(meterStrokeColor(), 1));
        p.drawRect(rect);
    }
}

void HorizontalVolumePressureMeterItem::drawOutline(QPainter& p) const
{
    // The stroke is filled as a frame that falls entirely inside each shape
    const qreal strokeWidth = outlineWidth();
    const auto addFrame = [strokeWidth](QPainterPath& path, const QRectF& rect) {
        path.addRect(rect);
        path.addRect(rect.adjusted(strokeWidth, strokeWidth, -strokeWidth, -strokeWidth));
    };

    QPainterPath path;
    addFrame(path, QRectF(0, 0, indicatorWidth(), height()));
    if (m_showOverload) {
        addFrame(path, QRectF(indicatorWidth() + m_overloadSpacing, 0, m_overloadWidth, height()));
    }
    p.fillPath(path, meterStrokeColor());
}

void HorizontalVolumePressureMeterItem::drawClippedIndicator(QPainter& p) const
{
    const QColor color = clipped() ? clippedColor() : noClippedColor();
    p.fillRect(QRectF(indicatorWidth() + m_overloadSpacing, 0, m_overloadWidth, height()), color);
}

void HorizontalVolumePressureMeterItem::drawMeterBar(QPainter& p)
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

void HorizontalVolumePressureMeterItem::drawBarStyleDefault(QPainter& p)
{
    if (isClipping()) {
        p.fillRect(QRectF(0, 0, indicatorWidth(), height()), clippedColor());
        return;
    }
    const qreal w = sampleValueToWidth(currentVolumePressure());
    if (w > 0) {
        const QRectF area = barRect();
        p.fillRect(QRectF(area.left(), area.top(), w, area.height()), defaultColor());
    }
    drawPeakMarkers(p);
}

void HorizontalVolumePressureMeterItem::drawBarStyleRMS(QPainter& p)
{
    if (isClipping()) {
        p.fillRect(QRectF(0, 0, indicatorWidth(), height()), clippedColor());
        return;
    }
    const qreal xRMS = sampleValueToWidth(currentRMS());
    const qreal xPeak = sampleValueToWidth(currentVolumePressure());

    const QRectF area = barRect();
    p.fillRect(QRectF(area.left(), area.top(), xPeak, area.height()), rmsColor());
    p.fillRect(QRectF(area.left() + xRMS, area.top(), xPeak - xRMS, area.height()), rmsOverlayColor());

    drawPeakMarkers(p);
}

void HorizontalVolumePressureMeterItem::drawBarStyleGradient(QPainter& p)
{
    if (isClipping()) {
        p.fillRect(QRectF(0, 0, indicatorWidth(), height()), clippedColor());
        return;
    }

    const qreal w = sampleValueToWidth(currentVolumePressure());
    if (w > 0) {
        const QRectF area = barRect();
        QLinearGradient grad(area.left(), 0, area.right(), 0);
        grad.setColorAt(0.0, gradientColorGreen());
        grad.setColorAt(0.8, gradientColorYellow());
        grad.setColorAt(1.0, gradientColorRed());
        p.fillRect(QRectF(area.left(), area.top(), w, area.height()), grad);
    }
    drawPeakMarkers(p);
}

void HorizontalVolumePressureMeterItem::drawPeakMarkers(QPainter& p)
{
    const QRectF area = barRect();
    // A marker at full scale stays inside the meter
    const qreal lastX = area.right() - 1;
    const qreal recentX = sampleValueToWidth(recentPeak());
    if (recentX > 0) {
        p.fillRect(QRectF(std::min(area.left() + recentX, lastX), area.top(), 1, area.height()), recentPeakMarkerColor());
    }
    const qreal maxX = sampleValueToWidth(maxPeak());
    if (maxX > 0) {
        p.fillRect(QRectF(std::min(area.left() + maxX, lastX), area.top(), 1, area.height()), maxPeakMarkerColor());
    }
}
}
