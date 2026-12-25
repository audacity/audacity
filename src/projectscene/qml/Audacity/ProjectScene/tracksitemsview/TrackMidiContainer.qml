import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

TrackItemsContainer {
    id: root

    property color trackColor: ui.theme.accentColor
    property bool snapEnabled: true

    contentComponent: Component {
        Item {
            id: clipArea

            readonly property var tctx: root.context
            property real dragDxPx: 0

            MidiTrackClipsModel {
                id: clipsModel
                trackId: Number(root.trackId)
            }

            // Right-click on empty lane areas opens the MIDI clip context menu (e.g. Paste at time).
            // Left button is left unaccepted so normal timeline seek/selection works unchanged.
            MouseArea {
                anchors.fill: parent
                acceptedButtons: Qt.RightButton
                preventStealing: true

                onReleased: {
                    if (mouse.button !== Qt.RightButton) {
                        return
                    }
                    clipsModel.focusTrack()
                    const p = mapToItem(clipArea, mouse.x, 0)
                    clipMenuModel.contextTime = clipArea.tctx ? clipArea.tctx.positionToTime(p.x) : 0
                    clipMenuModel.load()
                    const mp = mapToItem(clipMenuLoader.parent, mouse.x, mouse.y)
                    clipMenuLoader.show(Qt.point(mp.x, mp.y), clipMenuModel.items)
                }
            }

            Repeater {
                model: clipsModel

                Rectangle {
                    id: clipBlock

                    required property var clipId
                    required property real startTime
                    required property real endTime
                    required property string title
                    required property bool selected
                    required property var notes

                    property real dragOffsetPx: clipArea.dragDxPx
                    readonly property var tctx: root.context
                    readonly property real baseX: tctx ? tctx.timeToPosition(startTime) : 0
                    readonly property real baseEndX: tctx ? tctx.timeToPosition(endTime) : baseX + 40
                    readonly property real minDragPx: tctx ? (tctx.timeToPosition(0.0) - baseX) : -baseX

                    x: baseX + (selected ? clipArea.dragDxPx : 0)
                    y: 2
                    width: Math.max(5, baseEndX - baseX - 2)
                    height: Math.max(12, clipArea.height - 4 - root.bottomSeparatorHeight)
                    radius: 4
                    clip: true
                    color: "#2c2c33"
                    border.width: selected ? 2 : 1
                    border.color: selected ? ui.theme.accentColor : Qt.darker(root.trackColor, 1.25)

                    Rectangle {
                        anchors.fill: parent
                        color: Qt.rgba(root.trackColor.r, root.trackColor.g, root.trackColor.b, 0.30)
                    }

                    Canvas {
                        id: noteCanvas
                        anchors.left: parent.left
                        anchors.right: parent.right
                        anchors.top: headerBar.bottom
                        anchors.bottom: parent.bottom
                        anchors.margins: 4

                        property var notesSource: clipBlock.notes
                        onNotesSourceChanged: requestPaint()
                        onWidthChanged: requestPaint()
                        onHeightChanged: requestPaint()

                        onPaint: {
                            const ctx = getContext("2d")
                            ctx.clearRect(0, 0, width, height)
                            const list = notesSource ? notesSource : []
                            ctx.fillStyle = Qt.rgba(root.trackColor.r, root.trackColor.g, root.trackColor.b, 0.95)
                            for (let i = 0; i < list.length; ++i) {
                                const n = list[i]
                                ctx.fillRect(Number(n.x) * width, Number(n.y) * Math.max(1, height - 3), Math.max(1.5, Number(n.w) * width), 2.5)
                            }
                        }
                    }

                    Rectangle {
                        id: headerBar
                        anchors.left: parent.left
                        anchors.right: parent.right
                        anchors.top: parent.top
                        height: 16
                        color: Qt.darker(root.trackColor, clipBlock.selected ? 0.95 : 1.12)

                        Text {
                            anchors.fill: parent
                            anchors.leftMargin: 6
                            anchors.rightMargin: 6
                            verticalAlignment: Text.AlignVCenter
                            text: String(clipBlock.title || "MIDI")
                            font.pixelSize: 10
                            color: "white"
                            elide: Text.ElideRight
                            clip: true
                        }
                    }

                    Rectangle {
                        anchors.fill: parent
                        color: "white"
                        opacity: clipBlock.selected ? 0.08 : 0.0
                        visible: opacity > 0
                    }

                    MouseArea {
                        anchors.fill: parent
                        acceptedButtons: Qt.LeftButton | Qt.RightButton
                        preventStealing: true

                        property real pressAreaX: 0
                        property bool moved: false

                        onPressed: {
                            pressAreaX = mapToItem(clipArea, mouse.x, 0).x
                            moved = false
                            clipArea.dragDxPx = 0
                            clipsModel.resetMovePreview()
                            if (mouse.button === Qt.LeftButton) {
                                const mod = (mouse.modifiers & (Qt.ControlModifier | Qt.ShiftModifier)) !== 0
                                clipsModel.selectClip(Number(clipBlock.clipId), mod)
                            } else if (mouse.button === Qt.RightButton && !clipBlock.selected) {
                                clipsModel.selectClip(Number(clipBlock.clipId), false)
                            }
                        }

                        onPositionChanged: {
                            if (!pressed || !(pressedButtons & Qt.LeftButton)) {
                                return
                            }
                            const dx = mapToItem(clipArea, mouse.x, 0).x - pressAreaX
                            if (Math.abs(dx) > 3) {
                                moved = true
                            }
                            if (moved) {
                                const pps = (clipBlock.tctx && clipBlock.tctx.zoom > 0) ? clipBlock.tctx.zoom : 100
                                const res = clipsModel.previewMove(Number(clipBlock.clipId), dx, pps, root.snapEnabled)
                                clipArea.dragDxPx = Number(res.dxPx)
                                const gtime = Number(res.guidelineTime)
                                if (gtime >= 0) {
                                    root.updateItemGuideline(gtime)
                                } else {
                                    root.clearItemGuideline()
                                }
                            }
                        }

                        onReleased: {
                            if (mouse.button === Qt.LeftButton) {
                                if (moved) {
                                    const pps = (clipBlock.tctx && clipBlock.tctx.zoom > 0) ? clipBlock.tctx.zoom : 100
                                    const dt = clipArea.dragDxPx / pps
                                    clipsModel.commitMove(Number(clipBlock.clipId), dt, pps)
                                }
                                clipArea.dragDxPx = 0
                                moved = false
                                clipsModel.resetMovePreview()
                                root.clearItemGuideline()
                            } else if (mouse.button === Qt.RightButton) {
                                const p = mapToItem(clipArea, mouse.x, 0)
                                clipMenuModel.contextTime = clipBlock.tctx ? clipBlock.tctx.positionToTime(p.x) : clipBlock.startTime
                                clipMenuModel.load()
                                const mp = mapToItem(clipMenuLoader.parent, mouse.x, mouse.y)
                                clipMenuLoader.show(Qt.point(mp.x, mp.y), clipMenuModel.items)
                            }
                        }

                        onCanceled: {
                            clipArea.dragDxPx = 0
                            moved = false
                            clipsModel.resetMovePreview()
                            root.clearItemGuideline()
                        }
                    }
                }
            }

            MidiClipContextMenuModel {
                id: clipMenuModel
                clipsModel: clipsModel
            }

            ContextMenuLoader {
                id: clipMenuLoader
                onHandleMenuItem: {
                    clipMenuModel.handleMenuItem(itemId)
                }
            }

            Component.onCompleted: clipsModel.init()
        }
    }

    onInitRequired: {
    }
}