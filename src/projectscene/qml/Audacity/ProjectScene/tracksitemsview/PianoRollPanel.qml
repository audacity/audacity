/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

Item {
    id: root

    property alias navigationSection: navPanel.section
    property alias navigationOrderStart: navPanel.order

    property int toolMode: 0
    property bool snapEnabled: true
    property real viewStartTime: 0
    property real viewPixelsPerSecond: 100

    NavigationPanel {
        id: navPanel
        name: "PianoRollPanel"
        direction: NavigationPanel.Horizontal
        enabled: root.enabled && root.visible
    }

    PianoRollPanelModel {
        id: panelModel

        onRevealTimeRequested: function (time) {
            const span = rollView.width / Math.max(1.0, root.viewPixelsPerSecond)
            if (time < rollView.startTime + span * 0.1 || time > rollView.startTime + span * 0.85) {
                root.viewStartTime = Math.max(0.0, time - span * 0.2)
            }
        }

        onFitNotesRequested: {
            Qt.callLater(rollView.fitToNotes)
        }

        onFollowPlayheadRequested: function (time) {
            const span = rollView.width / Math.max(1.0, root.viewPixelsPerSecond)
            if (time > root.viewStartTime + span * 0.85 || time < root.viewStartTime) {
                root.viewStartTime = Math.max(0.0, time - span * 0.2)
            }
        }
    }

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
        root.viewPixelsPerSecond = Math.max(5.0, Math.min(50000.0, rollView.width / span))
        root.viewStartTime = Math.max(0.0, startT)
    }

    ColumnLayout {
        anchors.fill: parent
        anchors.margins: 6
        spacing: 4

        RowLayout {
            Layout.fillWidth: true
            spacing: 6

            StyledTextLabel {
                Layout.preferredWidth: 150
                elide: Text.ElideRight
                text: panelModel.trackTitle.length > 0 ? qsTrc("projectscene", "Track: %1").arg(panelModel.trackTitle) : qsTrc("projectscene", "No MIDI track")
            }

            FlatButton {
                text: qsTrc("projectscene", "Draw")
                minWidth: 24
                accentButton: root.toolMode === 0
                Layout.preferredHeight: 26
                onClicked: root.toolMode = 0
            }

            FlatButton {
                text: qsTrc("projectscene", "Select")
                minWidth: 24
                accentButton: root.toolMode === 1
                Layout.preferredHeight: 26
                onClicked: root.toolMode = 1
            }

            FlatButton {
                text: qsTrc("projectscene", "Snap")
                minWidth: 24
                accentButton: root.snapEnabled
                Layout.preferredHeight: 26
                onClicked: root.snapEnabled = !root.snapEnabled
            }

            FlatButton {
                text: qsTrc("projectscene", "Note preview")
                minWidth: 24
                accentButton: rollView.auditionEnabled
                Layout.preferredHeight: 26
                onClicked: rollView.auditionEnabled = !rollView.auditionEnabled
            }

            StyledTextLabel {
                text: qsTrc("projectscene", "Grid:")
            }

            StyledDropdown {
                Layout.preferredWidth: 84
                Layout.preferredHeight: 26
                model: prv.snapOptions
                currentIndex: prv.snapIndex

                onActivated: function (index, value) {
                    prv.snapIndex = index
                    prv.currentSnapBeats = value
                    root.applyGridSnap()
                }
            }

            StyledTextLabel {
                color: ui.theme.fontSecondaryColor
                text: Math.round(rollView.tempo) + " BPM"
            }

            Item { Layout.fillWidth: true }

            FlatButton {
                text: qsTrc("projectscene", "Fit notes")
                minWidth: 24
                Layout.preferredHeight: 26
                onClicked: rollView.fitToNotes()
            }

            FlatButton {
                text: qsTrc("projectscene", "Import…")
                minWidth: 24
                Layout.preferredHeight: 26
                onClicked: rollView.importMidi()
            }

            FlatButton {
                text: qsTrc("projectscene", "Export…")
                minWidth: 24
                Layout.preferredHeight: 26
                onClicked: rollView.exportMidi()
            }
        }

        RowLayout {
            Layout.fillWidth: true
            spacing: 5

            FlatButton {
                text: qsTrc("projectscene", "Quantize")
                minWidth: 24
                enabled: rollView.hasSelection
                Layout.preferredHeight: 24
                onClicked: rollView.quantizeSelectedNotes()
            }

            FlatButton {
                text: "-1 st"
                minWidth: 24
                enabled: rollView.hasSelection
                Layout.preferredHeight: 24
                onClicked: rollView.transposeSelectedNotes(-1)
            }

            FlatButton {
                text: "+1 st"
                minWidth: 24
                enabled: rollView.hasSelection
                Layout.preferredHeight: 24
                onClicked: rollView.transposeSelectedNotes(1)
            }

            FlatButton {
                text: "-Oct"
                minWidth: 24
                enabled: rollView.hasSelection
                Layout.preferredHeight: 24
                onClicked: rollView.transposeSelectedNotes(-12)
            }

            FlatButton {
                text: "+Oct"
                minWidth: 24
                enabled: rollView.hasSelection
                Layout.preferredHeight: 24
                onClicked: rollView.transposeSelectedNotes(12)
            }

            StyledTextLabel {
                text: qsTrc("projectscene", "Velocity:")
            }

            StyledSlider {
                from: 1
                to: 127
                Layout.preferredWidth: 90
                value: rollView.selectedCount > 0 ? rollView.selectedVelocity() : rollView.defaultVelocity
                onMoved: rollView.setSelectedNotesVelocity(value)
            }

            StyledTextLabel {
                color: ui.theme.fontSecondaryColor
                text: Math.round(rollView.selectedVelocity())
            }

            Item { Layout.fillWidth: true }

            StyledTextLabel {
                color: ui.theme.fontSecondaryColor
                font.pixelSize: 10
                text: qsTrc("projectscene", "Space: play · Ctrl+Z: undo")
            }

            FlatButton {
                text: qsTrc("projectscene", "Select all")
                minWidth: 24
                Layout.preferredHeight: 24
                onClicked: rollView.selectAllNotes()
            }

            FlatButton {
                text: qsTrc("projectscene", "Delete")
                minWidth: 24
                enabled: rollView.hasSelection
                Layout.preferredHeight: 24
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

                onPitchPreviewRequested: function (pitch) {
                    rollView.previewPitch(pitch)
                }
            }

            PianoRollView {
                id: rollView

                x: 64
                y: 0
                width: Math.max(0, parent.width - 64)
                height: parent.height

                trackId: panelModel.trackId
                selectedNoteColor: ui.theme.accentColor
                velocityLaneHeight: 48

                snapEnabled: root.snapEnabled
                toolMode: root.toolMode

                startTime: root.viewStartTime
                pixelsPerSecond: root.viewPixelsPerSecond
                playheadTime: panelModel.playheadTime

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

            Text {
                anchors.centerIn: parent
                visible: panelModel.trackId < 0
                color: ui.theme.fontSecondaryColor
                text: qsTrc("projectscene", "Click a MIDI track to edit its notes, or create one with Tracks → New MIDI track")
            }
        }
    }

    Component.onCompleted: {
        rollView.init()
        panelModel.init()
        root.applyGridSnap()
        Qt.callLater(rollView.fitToNotes)
    }
}
