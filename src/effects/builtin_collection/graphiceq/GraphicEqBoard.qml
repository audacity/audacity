import QtQuick 2.15
import QtQuick.Controls 2.15
import Muse.UiComponents

import Audacity.UiComponents

Item {
    id: root

    property var bandsModel: null
    property int minDbGain: -1
    property int maxDbGain: -1

    property var navigationPanel: null
    property int navigationOrderStart: 0

    width: gridLines.width
    height: prv.labelHeight + prv.labelBottomMargin + prv.faderHeight

    QtObject {
        id: prv

        readonly property int faderHeight: 352
        readonly property int labelHeight: 16
        readonly property int labelBottomMargin: 16
        readonly property int fontSize: 10

        property var pressedFader: null
        property var lastPaintingFader: null
        property var tooltipFader: null
        property bool isPainting: false

        function mouseIsOver(item) {
            const p = mouseArea.mapToItem(item, mouseArea.mouseX, mouseArea.mouseY)
            return p.x >= 0 && p.x <= item.width && p.y >= 0 && p.y <= item.height
        }

        function faderUnderMouse() {
            for (let i = 0; i < repeater.count; ++i) {
                const f = repeater.itemAt(i).getFader()
                if (prv.mouseIsOver(f)) {
                    return f
                }
            }
            return null
        }

        function moveTooltip(fader) {
            if (prv.tooltipFader === fader) {
                return
            }
            prv.tooltipFader = fader
            if (!fader) {
                sharedEqTooltip.hide(true)
                return
            }

            sharedEqTooltip.parent = fader.handle
            if (sharedEqTooltip.isOpened) {
                sharedEqTooltip.repositionWindowIfNeed()
            } else {
                sharedEqTooltip.show(true)
            }
        }

        function updateFader(fader) {
            if (!fader) {
                return
            }

            const p = mouseArea.mapToItem(fader, mouseArea.mouseX, mouseArea.mouseY)
            const newValue = fader.min + (fader.max - fader.min) * (1 - p.y / fader.height)
            fader.requestNewValue(Math.min(Math.max(newValue, fader.min), fader.max))
        }
    }

    ValueTooltip {
        id: sharedEqTooltip

        value: prv.tooltipFader ? prv.tooltipFader.value : 0
        unitText: qsTrc("global", "dB")
        sizingText: "-60.0" + sharedEqTooltip.unitText
    }

    GraphicEqGridLines {
        id: gridLines

        min: root.minDbGain
        max: root.maxDbGain
        lineWidth: faderRow.width + faderRow.spacing
        height: prv.faderHeight
        anchors.horizontalCenter: parent.horizontalCenter
        fontSize: prv.fontSize
        y: faderRow.y + prv.labelHeight + prv.labelBottomMargin
    }

    MouseArea {
        id: mouseArea

        anchors.fill: parent

        hoverEnabled: true

        onPressed: function (mouse) {
            if (mouse.button !== Qt.LeftButton) {
                return
            }
            prv.isPainting = false
            prv.lastPaintingFader = null
            prv.tooltipFader = null
            const fader = prv.faderUnderMouse()
            prv.pressedFader = fader
            prv.updateFader(fader)
            if (fader) {
                fader.showTooltip()
            }
        }

        onPositionChanged: function (mouse) {
            if (!(mouse.buttons & Qt.LeftButton)) {
                return
            }

            const fader = prv.faderUnderMouse()

            if (!prv.isPainting) {
                prv.isPainting = fader && fader !== prv.pressedFader
                if (prv.isPainting && prv.pressedFader) {
                    prv.pressedFader.hideTooltip()
                }
            }

            if (!prv.isPainting) {
                prv.updateFader(prv.pressedFader)
            } else {
                if (fader) {
                    prv.lastPaintingFader = fader
                }
                const targetFader = fader || prv.lastPaintingFader
                prv.moveTooltip(targetFader)
                prv.updateFader(targetFader)
            }
        }

        onReleased: function (mouse) {
            prv.moveTooltip(null)
            if (prv.pressedFader && !prv.isPainting && !prv.mouseIsOver(prv.pressedFader.handle)) {
                prv.pressedFader.hideTooltip()
            }
        }

        onDoubleClicked: function (mouse) {
            if (mouse.button !== Qt.LeftButton) {
                return
            }
            const fader = prv.faderUnderMouse()
            if (fader) {
                fader.requestNewValue(0)
            }
        }
    }

    Row {
        id: faderRow

        spacing: 16
        x: gridLines.gridlineHorizontalCenter - width / 2
        height: prv.faderHeight + prv.labelHeight + prv.labelBottomMargin

        Repeater {
            id: repeater

            model: bandsModel

            delegate: Column {
                width: fader.width
                spacing: prv.labelBottomMargin

                function getFader() {
                    return fader
                }

                StyledTextLabel {
                    width: 16
                    height: prv.labelHeight
                    font.pixelSize: prv.fontSize
                    horizontalAlignment: Text.AlignHCenter
                    verticalAlignment: Text.AlignVCenter
                    text: model.centerFreq
                    anchors.horizontalCenter: parent.horizontalCenter
                    elide: Text.ElideNone
                }

                GraphicEqFader {
                    id: fader

                    height: prv.faderHeight
                    hoverTooltipEnabled: !mouseArea.pressed
                    min: root.minDbGain
                    max: root.maxDbGain
                    anchors.horizontalCenter: parent.horizontalCenter

                    navigation.panel: root.navigationPanel
                    navigation.order: root.navigationOrderStart + index
                    navigation.accessible.name: qsTrc("effects/graphiceq", "%1 Hz").arg(model.centerFreq)

                    value: model.dbGain

                    function requestNewValue(newValue) {
                        model.dbGain = newValue
                    }
                }
            }
        }
    }
}
