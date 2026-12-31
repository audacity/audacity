/*
* Audacity: A Digital Audio Editor
*/
import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents
import Muse.GraphicalEffects

StyledDialogView {
    id: root

    property string message: ""
    property int elapsedMs: 0
    property bool showElapsedTime: true
    property bool canAbort: false

    modal: true
    frameless: true
    closeOnEscape: false

    contentWidth: content.width
    contentHeight: content.height

    margins: 16

    readonly property double openedAt: Date.now()
    property int elapsedSeconds: Math.floor(root.elapsedMs / 1000)

    onNavigationActivateRequested: {
        if (root.canAbort) {
            cancelButton.navigation.requestActive()
        }
    }

    function formatElapsed(seconds) {
        const hours = Math.floor(seconds / 3600)
        const minutes = Math.floor(seconds / 60) % 60
        return hours + ":" + String(minutes).padStart(2, "0") + ":" + String(seconds % 60).padStart(2, "0")
    }

    Timer {
        interval: 1000
        repeat: true
        running: root.showElapsedTime

        onTriggered: {
            root.elapsedSeconds = Math.floor((root.elapsedMs + Date.now() - root.openedAt) / 1000)
        }
    }

    ColumnLayout {
        id: content

        width: 320

        spacing: 16

        StyledTextLabel {
            Layout.fillWidth: true

            text: root.title

            font: ui.theme.largeBodyBoldFont
            horizontalAlignment: Text.AlignLeft

            visible: !isEmpty
        }

        StyledTextLabel {
            Layout.fillWidth: true

            text: root.message

            horizontalAlignment: Text.AlignLeft
            wrapMode: Text.Wrap
            maximumLineCount: 3

            visible: !isEmpty
        }

        Rectangle {
            id: track

            Layout.fillWidth: true
            Layout.preferredHeight: 8

            color: ui.theme.backgroundSecondaryColor

            radius: 3
            border.color: ui.theme.strokeColor
            border.width: Math.max(ui.theme.borderWidth, 1)

            Item {
                id: lane

                anchors.fill: parent
                anchors.margins: track.border.width

                clip: true

                layer.enabled: ui.isEffectsAllowed
                layer.effect: RoundedCornersEffect {
                    radius: track.radius - track.border.width
                }

                property real sweep

                NumberAnimation on sweep {
                    from: 0
                    to: 1
                    duration: 1500
                    loops: Animation.Infinite
                }

                Rectangle {
                    id: runner

                    x: (lane.width + runner.width) * lane.sweep - runner.width
                    height: lane.height
                    width: lane.width / 3

                    radius: track.radius
                    color: ui.theme.accentColor
                }
            }
        }

        StyledTextLabel {
            Layout.fillWidth: true

            visible: root.showElapsedTime
            horizontalAlignment: Text.AlignHCenter

            //: %1 is the time since the operation started, in hours, minutes and seconds (for example, 0:03:15).
            text: qsTrc("appshell", "Elapsed time: %1").arg(root.formatElapsed(root.elapsedSeconds))
        }

        FlatButton {
            id: cancelButton

            Layout.alignment: Qt.AlignRight

            visible: root.canAbort
            text: qsTrc("global", "Cancel")

            navigation.panel: NavigationPanel {
                name: "GenericProgressDialog"
                section: root.navigationSection
                order: 1
            }

            onClicked: {
                root.reject()
            }
        }
    }
}
