/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <QRectF>

#include "playback/view/common/volumepressuremeteritembase.h"

class QBrush;

namespace au::projectscene {
class VolumePressureMeterItem : public au::playback::VolumePressureMeterItemBase
{
    Q_OBJECT

    Q_PROPERTY(qreal indicatorWidth READ indicatorWidth WRITE setIndicatorWidth NOTIFY indicatorWidthChanged)
    Q_PROPERTY(bool showClippedInfo READ showClippedInfo WRITE setShowClippedInfo NOTIFY showClippedInfoChanged)
    Q_PROPERTY(int overloadHeight READ overloadHeight WRITE setOverloadHeight NOTIFY overloadHeightChanged)

public:
    explicit VolumePressureMeterItem(QQuickItem* parent = nullptr);

    void paint(QPainter* painter) override;

    qreal indicatorWidth() const { return m_indicatorWidth; }
    void setIndicatorWidth(qreal v);

    bool showClippedInfo() const { return m_showClippedInfo; }
    void setShowClippedInfo(bool v);

    int overloadHeight() const { return m_overloadHeight; }
    void setOverloadHeight(int v);

signals:
    void indicatorWidthChanged();
    void showClippedInfoChanged();
    void overloadHeightChanged();

protected:
    bool isClipping() const override;
    qreal recentPeakFloor() const override { return -145.0; }

private:
    bool hasClipIndicator() const;
    int clipIndicatorHeight() const;
    QRectF barRect() const;
    qreal indicatorHeight() const;
    qreal sampleValueToHeight(qreal sampleValue) const;

    qreal outlineWidth() const;
    bool hasOutline() const;

    void drawBackground(QPainter& p) const;
    void drawOutline(QPainter& p) const;
    void drawClippedIndicator(QPainter& p) const;
    void drawClipping(QPainter& p) const;
    void drawBar(QPainter& p, const QBrush& brush, qreal barHeight) const;
    void drawMeterBar(QPainter& p);
    void drawBarStyleDefault(QPainter& p);
    void drawBarStyleRMS(QPainter& p);
    void drawBarStyleGradient(QPainter& p);
    void drawPeakMarkers(QPainter& p);

    qreal m_indicatorWidth = 0.0;
    bool m_showClippedInfo = true;
    //! Height of the clip indicator and of the gap that separates it from the meter
    int m_overloadHeight = 8;
};
}
