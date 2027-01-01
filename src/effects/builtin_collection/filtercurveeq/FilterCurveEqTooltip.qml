import QtQuick

import Muse.Ui
import Muse.UiComponents

StyledPopupView {
    id: root

    padding: 8
    margins: 8
    contentWidth: Math.ceil(Math.max(fontMetrics.advanceWidth("00.0 " + root.kHzUnit), label.implicitWidth))
    contentHeight: Math.ceil(label.implicitHeight)

    placementPolicies: PopupView.PreferAbove
    openPolicies: PopupView.NoActivateFocus

    property real freq: 0
    property real gain: 0

    readonly property string kHzUnit: qsTrc("effects/units", "kHz")

    property int decimalPlaces: 1

    property int showDelay: ui.theme.tooltipDelay
    property int hideDelay: ui.theme.tooltipDelay

    function freqLabel(f) {
        if (f >= 1000) {
            return (f / 1000).toFixed(root.decimalPlaces) + " " + root.kHzUnit
        }
        return Math.round(f) + " " + qsTrc("effects/units", "Hz")
    }

    Item {
        id: content

        anchors.fill: parent

        StyledTextLabel {
            id: label

            anchors.horizontalCenter: parent.horizontalCenter
            text: root.freqLabel(root.freq) + "\n" + root.gain.toFixed(root.decimalPlaces) + " " + qsTrc("global", "dB")
        }
    }

    FontMetrics {
        id: fontMetrics

        font: label.font
    }

    Timer {
        id: openTimer

        interval: root.showDelay
        repeat: false

        onTriggered: {
            root.open()
        }
    }

    Timer {
        id: closeTimer

        interval: root.hideDelay
        repeat: false

        onTriggered: {
            root.close()
        }
    }

    function show(noDelay = false) {
        if (noDelay) {
            root.open()
        } else {
            openTimer.restart()
        }
        closeTimer.stop()
    }

    function hide(noDelay = false) {
        if (noDelay) {
            root.close()
        } else {
            closeTimer.restart()
        }
        openTimer.stop()
    }
}
