import QtQuick 2.15
import Audacity.UiComponents
import Audacity.BuiltinEffectsCollection

GridPlot {
    id: root

    property alias model: painter.model
    property int min: -36
    property int step: 6

    function requestPaint() {
        painter.requestPaint()
    }

    QtObject {
        id: prv

        readonly property int max: 0
        readonly property var ticks: (function () {
                const result = []
                const span = prv.max - root.min
                for (let i = root.min; i <= prv.max; i += root.step) {
                    result.push({
                        label: String(i),
                        position: (i - root.min) / span
                    })
                }
                return result
            })()
    }

    xTicks: prv.ticks
    yTicks: prv.ticks

    CompressionCurvePainter {
        id: painter
        anchors.fill: parent
        min: root.min
        max: prv.max
    }
}
