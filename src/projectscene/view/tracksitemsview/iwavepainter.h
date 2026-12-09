#pragma once

#include <utility>

#include <QColor>

namespace au::projectscene {
class IWavePainter
{
public:
    struct Style {
        QColor normalBackground;
        QColor selectedBackground;
        QColor samplePen;
        QColor selectedSamplePen;
        QColor sampleBrush;
        QColor rmsPen;
        QColor rmsSelectedPen;
        QColor clippedPen;
        QColor centerLine;
        QColor sampleHead;
        QColor sampleStalk;
        QColor sampleHeadSelection;
    };

    struct Geometry {
        double height = 0.0;
        double width = 0.0;
        double left = 0.0;
    };

    struct Params {
        Geometry geometry;
        double zoom = 0.0;
        double fromTime = 0.0;
        double toTime = 0.0;
        double selectionStartTime = 0.0;
        double selectionEndTime = 0.0;
        double channelHeightRatio = 0.5;
        bool showRMS = false;
        bool showClipping = false;
        Style style;
        bool isLinear = true;
        double dbRange = -60.0;
        std::pair<float, float> displayBounds = { -1.0f, 1.0f };
    };

    enum class PlotType
    {
        MinMaxRMS,
        ConnectingDots,
        Stem
    };
};
}
