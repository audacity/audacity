/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <QColor>
#include <QQuickPaintedItem>
#include <QVariantList>

#include "modularity/ioc.h"

namespace au::projectscene {
//! Vertical piano keyboard whose keys align 1:1 with the pitch rows of a PianoRollView
class PianoKeyboardView : public QQuickPaintedItem, public muse::Contextable
{
    Q_OBJECT

    Q_PROPERTY(int bottomPitch READ bottomPitch WRITE setBottomPitch NOTIFY bottomPitchChanged FINAL)
    Q_PROPERTY(qreal rowHeight READ rowHeight WRITE setRowHeight NOTIFY rowHeightChanged FINAL)
    Q_PROPERTY(QVariantList highlightedPitches READ highlightedPitches WRITE setHighlightedPitches NOTIFY highlightedPitchesChanged FINAL)

    Q_PROPERTY(QColor whiteKeyColor READ whiteKeyColor WRITE setWhiteKeyColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor blackKeyColor READ blackKeyColor WRITE setBlackKeyColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor keyBorderColor READ keyBorderColor WRITE setKeyBorderColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor highlightColor READ highlightColor WRITE setHighlightColor NOTIFY colorsChanged FINAL)
    Q_PROPERTY(QColor labelColor READ labelColor WRITE setLabelColor NOTIFY colorsChanged FINAL)

public:
    explicit PianoKeyboardView(QQuickItem* parent = nullptr);

    int bottomPitch() const { return m_bottomPitch; }
    void setBottomPitch(int pitch);

    qreal rowHeight() const { return m_rowHeight; }
    void setRowHeight(qreal height);

    QVariantList highlightedPitches() const { return m_highlightedPitches; }
    void setHighlightedPitches(const QVariantList& pitches);

    QColor whiteKeyColor() const { return m_whiteKeyColor; }
    void setWhiteKeyColor(const QColor& color);

    QColor blackKeyColor() const { return m_blackKeyColor; }
    void setBlackKeyColor(const QColor& color);

    QColor keyBorderColor() const { return m_keyBorderColor; }
    void setKeyBorderColor(const QColor& color);

    QColor highlightColor() const { return m_highlightColor; }
    void setHighlightColor(const QColor& color);

    QColor labelColor() const { return m_labelColor; }
    void setLabelColor(const QColor& color);

    void paint(QPainter* painter) override;

    static bool isBlackKey(int pitch);
    static QString octaveName(int pitch);

signals:
    void bottomPitchChanged();
    void rowHeightChanged();
    void highlightedPitchesChanged();
    void colorsChanged();

    //! Emitted when user wants to scroll the pitch range by a delta in semitones
    void bottomPitchShiftRequested(int newBottomPitch);
    void pitchPreviewRequested(int pitch);
    void pitchPreviewEnded();

protected:
    void mousePressEvent(QMouseEvent* event) override;
    void mouseMoveEvent(QMouseEvent* event) override;
    void mouseReleaseEvent(QMouseEvent* event) override;
    void wheelEvent(QWheelEvent* event) override;

private:
    qreal keyY(int pitch) const;
    int pitchAtY(qreal y) const;
    int maxVisibleBottomPitch() const;

    int m_bottomPitch = 36;
    qreal m_rowHeight = 8.0;
    QVariantList m_highlightedPitches;

    QColor m_whiteKeyColor { 0xe8, 0xe8, 0xe8 };
    QColor m_blackKeyColor { 0x22, 0x22, 0x26 };
    QColor m_keyBorderColor { 0x55, 0x55, 0x5c };
    QColor m_highlightColor { 0x3d, 0x9b, 0xd6 };
    QColor m_labelColor { 0x33, 0x33, 0x38 };

    bool m_pressing = false;
    QPointF m_pressPos;
    int m_pressBottomPitch = 36;
    bool m_dragged = false;
    int m_previewPitch = -1;
};
}
