import QtQuick

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

TrackItemsContainer {
    id: root

    property color trackColor: ui.theme.accentColor
    property bool snapEnabled: true
    readonly property real keyboardWidth: 56

    contentComponent: Component {
        Item {
            id: pianoRollArea

            property alias rollView: rollView

            PianoKeyboardView {
                id: keyboard

                x: 0
                y: 0
                width: root.keyboardWidth
                height: rollView.gridHeight

                bottomPitch: rollView.bottomPitch
                rowHeight: rollView.rowHeight
                highlightedPitches: rollView.selectedPitches
                highlightColor: root.trackColor

                onBottomPitchShiftRequested: function (newBottomPitch) {
                    rollView.bottomPitch = newBottomPitch
                }
            }

            PianoRollView {
                id: rollView

                x: root.keyboardWidth
                y: 0
                width: Math.max(0, pianoRollArea.width - root.keyboardWidth)
                height: pianoRollArea.height

                trackId: root.trackId
                noteColor: root.trackColor
                selectedNoteColor: ui.theme.accentColor

                snapEnabled: root.snapEnabled
                toolMode: 0

                readonly property real pps: (root.context && root.context.zoom > 0) ? root.context.zoom : 100
                startTime: (root.context ? root.context.frameStartTime : 0) + root.keyboardWidth / pps
                pixelsPerSecond: pps

                onWheelScrolled: function (mouseXLocal, pixelDeltaX, pixelDeltaY, angleDeltaY, modifiers) {
                    if (!root.context) {
                        return
                    }
                    const globalX = root.keyboardWidth + mouseXLocal
                    const pd = Qt.point(pixelDeltaX, pixelDeltaY)
                    const ad = Qt.point(0, angleDeltaY)
                    root.context.onWheel(globalX, pd, ad)
                }

                onContextMenuRequested: function (localX, localY) {
                    pianoMenuModel.load()
                    const p = rollView.mapToItem(pianoMenuLoader.parent, localX, localY)
                    pianoMenuLoader.show(Qt.point(p.x, p.y), pianoMenuModel.items)
                }
            }

            Text {
                anchors.left: parent.left
                anchors.right: parent.right
                anchors.bottom: parent.bottom
                anchors.leftMargin: root.keyboardWidth + 12
                anchors.bottomMargin: 8
                horizontalAlignment: Text.AlignLeft
                wrapMode: Text.WordWrap
                visible: rollView.noteCount === 0
                color: ui.theme.fontSecondaryColor
                opacity: 0.8
                font.pixelSize: 11
                text: qsTrc("projectscene", "Click to draw notes · Drag notes to move · Drag edges to resize · Double-click a note to delete")
            }

            // Highlight/focus overlays above opaque canvas
            Rectangle {
                anchors.fill: parent
                color: ui.theme.extra["white_color"]
                opacity: root.isTrackSelected ? 0.07 : 0.0
                visible: opacity > 0
            }

            Rectangle {
                anchors.fill: parent
                color: "transparent"
                border.color: ui.theme.extra["focus_state_color"]
                border.width: 2
                visible: root.isTrackFocused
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

            Component.onCompleted: rollView.init()
        }
    }

    onInitRequired: {
        if (contentItem && contentItem.rollView) {
            contentItem.rollView.init()
        }
    }
}
