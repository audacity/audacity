import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

StyledDialogView {
    id: root

    property var trackId: -1

    title: qsTrc("projectscene", "Piano roll")

    contentWidth: 1160
    contentHeight: 680
    modal: true
    resizable: true
    closeOnEscape: true

    property real viewStartTime: 0
    property real viewPixelsPerSecond: 100

    QtObject {
        id: prv

        property int snapIndex: 3
        property real currentSnapBeats: 0.5

        readonly property var snapOptions: [
            { text: "1/1", value: 4.0 },
            { text: "1/2", value: 2.0 },
            { text: "1/4", value: 1.0 },
            { text: "1/8", value: 0.5 },
            { text: "1/16", value: 0.25 },
            { text: "1/32", value: 0.125 }
        ]
    }

    function applyGridSnap() {
        rollView.gridDuration = (60.0 / Math.max(1.0, rollView.tempo)) * prv.currentSnapBeats
    }

    function fitHorizontal(startT, endT) {
        const span = Math.max(0.1, endT - startT)
        root.viewPixelsPerSecond = Math.max(1.0, Math.min(100000.0, rollView.width / span))
        root.viewStartTime = Math.max(0.0, startT)
    }

    onOpened: {
        Qt.callLater(function () {
            rollView.forceActiveFocus()
        })
    }

    ColumnLayout {
        anchors.fill: parent
        anchors.margins: 8
        spacing: 6

        RowLayout {
            Layout.fillWidth: true
            spacing: 6

            FlatButton {
                text: qsTrc("projectscene", "Draw")
                accentButton: rollView.toolMode === 0
                Layout.preferredHeight: 28
                onClicked: rollView.toolMode = 0
            }

            FlatButton {
                text: qsTrc("projectscene", "Select")
                accentButton: rollView.toolMode === 1
                Layout.preferredHeight: 28
                onClicked: rollView.toolMode = 1
            }

            FlatButton {
                text: qsTrc("projectscene", "Snap")
                accentButton: rollView.snapEnabled
                Layout.preferredHeight: 28
                onClicked: rollView.snapEnabled = !rollView.snapEnabled
            }

            Text {
                text: qsTrc("projectscene", "Grid:")
                color: ui.theme.fontPrimaryColor
            }

            StyledDropdown {
                Layout.preferredWidth: 86
                Layout.preferredHeight: 28
                model: prv.snapOptions
                currentIndex: prv.snapIndex

                onActivated: function (index, value) {
                    prv.snapIndex = index
                    prv.currentSnapBeats = value
                    root.applyGridSnap()
                }
            }

            Text {
                text: Math.round(rollView.tempo) + " BPM"
                color: ui.theme.fontSecondaryColor
            }

            Item { Layout.fillWidth: true }

            FlatButton {
                text: qsTrc("projectscene", "Fit notes")
                Layout.preferredHeight: 28
                onClicked: rollView.fitToNotes()
            }

            FlatButton {
                text: qsTrc("projectscene", "Import…")
                Layout.preferredHeight: 28
                onClicked: rollView.importMidi()
            }

            FlatButton {
                text: qsTrc("projectscene", "Export…")
                Layout.preferredHeight: 28
                onClicked: rollView.exportMidi()
            }
        }

        RowLayout {
            Layout.fillWidth: true
            spacing: 6

            FlatButton {
                text: qsTrc("projectscene", "Quantize")
                enabled: rollView.hasSelection
                Layout.preferredHeight: 26
                onClicked: rollView.quantizeSelectedNotes()
            }

            FlatButton {
                text: "-1 st"
                enabled: rollView.hasSelection
                Layout.preferredHeight: 26
                onClicked: rollView.transposeSelectedNotes(-1)
            }

            FlatButton {
                text: "+1 st"
                enabled: rollView.hasSelection
                Layout.preferredHeight: 26
                onClicked: rollView.transposeSelectedNotes(1)
            }

            FlatButton {
                text: "-Oct"
                enabled: rollView.hasSelection
                Layout.preferredHeight: 26
                onClicked: rollView.transposeSelectedNotes(-12)
            }

            FlatButton {
                text: "+Oct"
                enabled: rollView.hasSelection
                Layout.preferredHeight: 26
                onClicked: rollView.transposeSelectedNotes(12)
            }

            Text {
                text: qsTrc("projectscene", "Velocity:")
                color: ui.theme.fontPrimaryColor
            }

            StyledSlider {
                from: 1
                to: 127
                Layout.preferredWidth: 100
                value: { rollView.selectedCount; return rollView.selectedVelocity() }
                onMoved: rollView.setSelectedNotesVelocity(value)
            }

            Text {
                text: Math.round(rollView.selectedVelocity())
                color: ui.theme.fontSecondaryColor
            }

            Item { Layout.fillWidth: true }

            FlatButton {
                text: qsTrc("projectscene", "Select all")
                Layout.preferredHeight: 26
                onClicked: rollView.selectAllNotes()
            }

            FlatButton {
                text: qsTrc("projectscene", "Delete")
                enabled: rollView.hasSelection
                Layout.preferredHeight: 26
                onClicked: rollView.deleteSelectedNotes()
            }
        }

        Rectangle {
            Layout.fillWidth: true
            Layout.fillHeight: true
            color: "#2a2a2e"
            clip: true

            PianoKeyboardView {
                id: keyboard

                x: 0
                y: 0
                width: 64
                height: rollView.gridHeight

                bottomPitch: rollView.bottomPitch
                rowHeight: rollView.rowHeight
                highlightedPitches: rollView.selectedPitches

                onBottomPitchShiftRequested: function (newBottomPitch) {
                    rollView.bottomPitch = newBottomPitch
                }
            }

            PianoRollView {
                id: rollView

                x: 64
                y: 0
                width: Math.max(0, parent.width - 64)
                height: parent.height

                trackId: Number(root.trackId)
                selectedNoteColor: ui.theme.accentColor
                velocityLaneHeight: 72

                startTime: root.viewStartTime
                pixelsPerSecond: root.viewPixelsPerSecond

                onFitRequested: function (startT, endT) {
                    root.fitHorizontal(startT, endT)
                }

                onWheelScrolled: function (mouseXLocal, pixelDeltaX, pixelDeltaY, angleDeltaY, modifiers) {
                    const ctrl = (modifiers & Qt.ControlModifier) !== 0
                    const shift = (modifiers & Qt.ShiftModifier) !== 0

                    if (ctrl && angleDeltaY !== 0) {
                        const factor = angleDeltaY > 0 ? 1.15 : (1.0 / 1.15)
                        const oldPps = root.viewPixelsPerSecond
                        const newPps = Math.max(5.0, Math.min(50000.0, oldPps * factor))
                        const timeAtCursor = root.viewStartTime + mouseXLocal / oldPps
                        root.viewPixelsPerSecond = newPps
                        root.viewStartTime = Math.max(0.0, timeAtCursor - mouseXLocal / newPps)
                    } else if (shift) {
                        rollView.scrollPitch(angleDeltaY > 0 ? 2 : -2)
                    } else {
                        const dx = pixelDeltaX !== 0 ? pixelDeltaX : -angleDeltaY
                        root.viewStartTime = Math.max(0.0, root.viewStartTime - dx / root.viewPixelsPerSecond)
                    }
                }

                onContextMenuRequested: function (localX, localY) {
                    pianoMenuModel.load()
                    const p = rollView.mapToItem(pianoMenuLoader.parent, localX, localY)
                    pianoMenuLoader.show(Qt.point(p.x, p.y), pianoMenuModel.items)
                }

                Component.onCompleted: {
                    init()
                    root.applyGridSnap()
                    fitToNotes()
                }
            }

            Connections {
                target: rollView
                function onTempoChanged() {
                    root.applyGridSnap()
                }
            }

            PianoRollContextMenuModel {
                id: pianoMenuModel
                pianoRoll: rollView
            }

            ContextMenuLoader {
                id: pianoMenuLoader

                onHandleMenuItem: function (itemId) {
                    pianoMenuModel.handleMenuItem(itemId)
                }
            }
        }

        RowLayout {
            Layout.fillWidth: true
            spacing: 6

            FlatButton {
                text: qsTrc("projectscene", "Pan -")
                Layout.preferredHeight: 22
                onClicked: root.viewStartTime = Math.max(0.0, root.viewStartTime - rollView.width / root.viewPixelsPerSecond * 0.5)
            }

            FlatButton {
                text: qsTrc("projectscene", "Pan +")
                Layout.preferredHeight: 22
                onClicked: root.viewStartTime += rollView.width / root.viewPixelsPerSecond * 0.5
            }

            FlatButton {
                text: qsTrc("projectscene", "Zoom -")
                Layout.preferredHeight: 22
                onClicked: root.viewPixelsPerSecond = Math.max(5.0, root.viewPixelsPerSecond / 1.25)
            }

            FlatButton {
                text: qsTrc("projectscene", "Zoom +")
                Layout.preferredHeight: 22
                onClicked: root.viewPixelsPerSecond = Math.min(50000.0, root.viewPixelsPerSecond * 1.25)
            }

            Text {
                Layout.fillWidth: true
                wrapMode: Text.WordWrap
                font.pixelSize: 10
                color: ui.theme.fontSecondaryColor
                text: qsTrc("projectscene", "Velocity lane below: drag bars to edit · Arrows: transpose/nudge · Del: delete · Ctrl+C/V: copy/paste · Ctrl+Z: undo · Double-click note: delete")
            }
        }
    }
}
