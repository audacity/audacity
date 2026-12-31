/*
* Audacity: A Digital Audio Editor
*/
import QtQuick
import QtQuick.Layouts
import QtQuick.Controls

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

Item {
    id: root

    property alias tracksModel: tracksModel

    // property alias contextMenuModel: contextMenuModel
    property int effectsSectionWidth: 240 // TODO: can this be set as a constant that can be imported?
    property alias showEffectsSection: effectSectionModel.showEffectsSection
    property int selectedTrackIndex: -1

    property var navigationPanels: null
    property var headerNavigationPanels: null
    property NavigationPanel effectsNavigationPanel: null

    signal openEffectsRequested
    signal panelActive(var trackId)

    PanelTracksListModel {
        id: tracksModel
    }

    TracksViewStateModel {
        id: tracksViewState
    }

    TracksPanelContextMenuModel {
        id: panelContextMenuModel
    }

    ContextMenuLoader {
        id: panelContextMenuLoader

        onHandleMenuItem: function (itemId) {
            panelContextMenuModel.handleMenuItem(itemId)
        }
    }

    Component.onCompleted: {
        tracksViewState.init()
        tracksModel.load()
        effectSectionModel.load()
        panelContextMenuModel.load()
    }

    QtObject {
        id: prv

        property string currentItemNavigationName: ""
    }

    Rectangle {
        anchors.fill: parent
        color: ui.theme.backgroundSecondaryColor
    }

    // Under the track list: only right clicks on its empty part, below the tracks, reach it
    MouseArea {
        x: contentColumn.x
        y: contentColumn.y
        width: contentColumn.width
        height: contentColumn.height

        acceptedButtons: Qt.RightButton

        onClicked: function (e) {
            panelContextMenuLoader.show(Qt.point(e.x + x, e.y + y), panelContextMenuModel.items)
        }
    }

    RowLayout {

        anchors.fill: parent
        spacing: 0

        ColumnLayout {
            id: effectColumn

            Layout.preferredWidth: root.effectsSectionWidth
            Layout.maximumWidth: root.effectsSectionWidth
            Layout.minimumWidth: root.effectsSectionWidth
            Layout.fillHeight: true

            visible: effectSectionModel.showEffectsSection
            spacing: 0

            RealtimeEffectSectionModel {
                id: effectSectionModel

                navigationFocusInsideEffectsPanel: root.effectsNavigationPanel.section.active || trackEffectsSection.hasPendingDialogRestore || masterEffectsSection.hasPendingDialogRestore

                onFocusEffectsPanelRequested: {
                    Qt.callLater(function () {
                        if (root.effectsNavigationPanel && effectColumn.visible) {
                            trackEffectsSection.requestActive()
                        }
                    })
                }
            }

            SeparatorLine {}

            TrackEffectsSection {
                id: trackEffectsSection

                navigationPanel: root.effectsNavigationPanel
                navigationOrderStart: 1

                Layout.fillWidth: true
                Layout.fillHeight: true
                Layout.minimumHeight: trackEffectsSection.minimumHeight

                isMasterTrack: false
            }

            SeparatorLine {
                id: separator

                MouseArea {
                    id: mouseArea

                    anchors.left: parent.left
                    anchors.right: parent.right
                    anchors.verticalCenter: parent.verticalCenter
                    height: 10

                    cursorShape: Qt.SizeVerCursor

                    property real startY: 0
                    property real startHeight: 0

                    onPressed: mouse => {
                        startY = mouse.y
                        startHeight = trackEffectsSection.height
                    }

                    onPositionChanged: mouse => {
                        const deltaY = mouse.y - startY
                        const newMasterHeight = masterEffectsSection.height - deltaY
                        masterEffectsSection.Layout.preferredHeight = Math.min(newMasterHeight, effectColumn.height - trackEffectsSection.minimumHeight)
                    }
                }
            }

            TrackEffectsSection {
                id: masterEffectsSection

                navigationPanel: root.effectsNavigationPanel
                navigationOrderStart: trackEffectsSection.navigationOrderEnd + 1

                Layout.fillWidth: true
                Layout.preferredHeight: 300
                Layout.minimumHeight: masterEffectsSection.minimumHeight

                isMasterTrack: true
            }
        }

        SeparatorLine {}

        ColumnLayout {
            id: contentColumn

            Layout.fillWidth: true
            Layout.fillHeight: true

            readonly property int sideMargin: 12
            spacing: sideMargin

            TracksListView {
                id: view

                Layout.topMargin: 1
                Layout.fillWidth: true
                Layout.fillHeight: true

                spacing: 0
                cacheBuffer: 3000

                tracksViewState: tracksViewState

                model: tracksModel

                delegate: Loader {
                    id: trackItemLoader

                    property var trackItemData: itemData
                    property int index: model.index

                    width: view.width

                    sourceComponent: (itemData && itemData.trackType === TrackType.LABEL) ? labelItemComp : (itemData && itemData.trackType === TrackType.MIDI ? midiItemComp : waveItemComp)

                    onLoaded: {
                        trackItemLoader.item.init()
                    }

                    Component {
                        id: waveItemComp

                        WaveTrackItem {
                            property int index: trackItemLoader.index

                            item: trackItemLoader.trackItemData

                            isSelected: Boolean(item) ? item.isSelected : false
                            isFocused: Boolean(item) ? item.isFocused : false
                            container: view

                            navigation.name: Boolean(item) ? item.title + index : ""
                            navigation.panel: root.navigationPanels && root.navigationPanels[index] ? root.navigationPanels[index] : null
                            navigation.order: 0
                            headerNavigationPanel: root.headerNavigationPanels && root.headerNavigationPanels[index] ? root.headerNavigationPanels[index] : null
                            navigation.accessible.name: Boolean(item) ? (isSelected ? qsTrc("projectscene", "Track %1: %2, audio track, selected").arg(index + 1).arg(item.title) : qsTrc("projectscene", "Track %1: %2, audio track").arg(index + 1).arg(item.title)) : ""
                            navigation.accessible.description: qsTrc("projectscene", "Press Enter to select or deselect")
                            navigation.accessible.role: MUAccessible.Group
                            navigation.onActiveChanged: {
                                if (navigation.active) {
                                    prv.currentItemNavigationName = navigation.name

                                    view.ensureVerticallyVisible(this)
                                }
                            }

                            onInteractionStarted: {
                                tracksViewState.requestVerticalScrollLock()
                            }

                            onInteractionEnded: {
                                tracksViewState.requestVerticalScrollUnlock()
                            }

                            onSelectionRequested: function (exclusive) {
                                tracksModel.selectRow(index, exclusive)
                            }

                            onDataSelectionRequested: {
                                tracksModel.selectAudioData(index)
                            }

                            onOpenEffectsRequested: {
                                tracksModel.focusTrack(index)
                                effectSectionModel.showEffectsSection = true
                                root.openEffectsRequested()

                                trackEffectsSection.requestActive()
                            }

                            onRemoveSelectionRequested: {
                                tracksModel.removeSelection()
                            }

                            onMouseReleased: function (releasedItem, x, y) {
                                root.panelActive(item.trackId)
                            }

                            Component.onCompleted: {
                                mousePressed.connect(dragHandler.startDrag)
                                mouseReleased.connect(dragHandler.endDrag)
                                mouseMoved.connect(dragHandler.onMouseMove)
                            }
                        }
                    }

                    Component {
                        id: labelItemComp

                        LabelTrackItem {
                            property int index: trackItemLoader.index

                            item: trackItemLoader.trackItemData

                            isSelected: Boolean(item) ? item.isSelected : false
                            isFocused: Boolean(item) ? item.isFocused : false
                            container: view

                            navigation.name: Boolean(item) ? item.title + index : ""
                            navigation.panel: root.navigationPanels && root.navigationPanels[index] ? root.navigationPanels[index] : null
                            navigation.order: 0
                            headerNavigationPanel: root.headerNavigationPanels && root.headerNavigationPanels[index] ? root.headerNavigationPanels[index] : null
                            navigation.accessible.name: Boolean(item) ? (isSelected ? qsTrc("projectscene", "Track %1: %2, label track, selected").arg(index + 1).arg(item.title) : qsTrc("projectscene", "Track %1: %2, label track").arg(index + 1).arg(item.title)) : ""
                            navigation.accessible.description: qsTrc("projectscene", "Press Enter to select or deselect")
                            navigation.accessible.role: MUAccessible.Group
                            navigation.onActiveChanged: {
                                if (navigation.active) {
                                    prv.currentItemNavigationName = navigation.name

                                    view.ensureVerticallyVisible(this)
                                }
                            }

                            onInteractionStarted: {
                                tracksViewState.requestVerticalScrollLock()
                            }

                            onInteractionEnded: {
                                tracksViewState.requestVerticalScrollUnlock()
                            }

                            onSelectionRequested: function (exclusive) {
                                tracksModel.selectRow(index, exclusive)
                            }

                            onDataSelectionRequested: {
                                tracksModel.selectAudioData(index)
                            }

                            onRemoveSelectionRequested: {
                                tracksModel.removeSelection()
                            }

                            onAddLabelToSelectionRequested: {
                                tracksModel.addLabelToSelection()
                            }

                            onMouseReleased: function (releasedItem, x, y) {
                                root.panelActive(item.trackId)
                            }

                            Component.onCompleted: {
                                mousePressed.connect(dragHandler.startDrag)
                                mouseReleased.connect(dragHandler.endDrag)
                                mouseMoved.connect(dragHandler.onMouseMove)
                            }
                        }
                    }

                    Component {
                        id: midiItemComp

                        MidiTrackItem {
                            property int index: trackItemLoader.index

                            item: trackItemLoader.trackItemData

                            isSelected: Boolean(item) ? item.isSelected : false
                            isFocused: Boolean(item) ? item.isFocused : false
                            container: view

                            navigation.name: Boolean(item) ? item.title + index : ""
                            navigation.panel: root.navigationPanels && root.navigationPanels[index] ? root.navigationPanels[index] : null
                            navigation.order: 0
                            headerNavigationPanel: root.headerNavigationPanels && root.headerNavigationPanels[index] ? root.headerNavigationPanels[index] : null
                            navigation.accessible.name: Boolean(item) ? (isSelected ? qsTrc("projectscene", "Track %1: %2, MIDI track, selected").arg(index + 1).arg(item.title) : qsTrc("projectscene", "Track %1: %2, MIDI track").arg(index + 1).arg(item.title)) : ""
                            navigation.accessible.description: qsTrc("projectscene", "Press Enter to select or deselect")
                            navigation.accessible.role: MUAccessible.Group
                            navigation.onActiveChanged: {
                                if (navigation.active) {
                                    prv.currentItemNavigationName = navigation.name

                                    view.ensureVerticallyVisible(this)
                                }
                            }

                            onInteractionStarted: {
                                tracksViewState.requestVerticalScrollLock()
                            }

                            onInteractionEnded: {
                                tracksViewState.requestVerticalScrollUnlock()
                            }

                            onSelectionRequested: function (exclusive) {
                                tracksModel.selectRow(index, exclusive)
                            }

                            onDataSelectionRequested: {
                                tracksModel.selectAudioData(index)
                            }

                            onRemoveSelectionRequested: {
                                tracksModel.removeSelection()
                            }

                            onMouseReleased: function (releasedItem, x, y) {
                                root.panelActive(item.trackId)
                            }

                            Component.onCompleted: {
                                mousePressed.connect(dragHandler.startDrag)
                                mouseReleased.connect(dragHandler.endDrag)
                                mouseMoved.connect(dragHandler.onMouseMove)
                            }
                        }
                    }
                }

                Item {
                    id: wheelHandler

                    anchors.fill: parent

                    WheelHandler {
                        acceptedDevices: PointerDevice.Mouse | PointerDevice.TouchPad

                        onWheel: function (wheelEvent) {
                            const delta = wheelEvent.pixelDelta.y !== 0 ? wheelEvent.pixelDelta.y : wheelEvent.angleDelta.y
                            view.scrollVerticallyBy(-delta)
                        }
                    }
                }

                Item {
                    id: dragHandler

                    anchors.fill: parent

                    property bool dragging: false
                    property int dragFirstIndex: -1
                    property int dragLastIndex: -1
                    property int dropIndex: -1

                    Rectangle {
                        id: dropCursor
                        width: parent.width
                        height: 2
                        color: ui.theme.accentColor
                        visible: dragHandler.dropIndex >= 0
                        y: {
                            if (dragHandler.dropIndex >= 0 && dragHandler.dropIndex < view.count) {
                                let loader = view.itemAtIndex(dragHandler.dropIndex)
                                return Boolean(loader) ? loader.y - view.contentY : 0
                            }
                            return view.originY + view.contentHeight - view.contentY - tracksViewState.tracksVerticalScrollPadding
                        }
                    }

                    function startDrag(item, mouseX, mouseY) {
                        let selection = tracksModel.selectionModel().selectedIndexes
                        if (selection.length === 0) {
                            return
                        }

                        mouseY = view.mapFromItem(item, mouseX, mouseY).y + view.contentY

                        dragFirstIndex = selection[0].row
                        dragLastIndex = selection[selection.length - 1].row

                        dragging = true
                    }

                    function endDrag() {
                        dragging = false
                        setDraggedStateForTracks(false)

                        if (dragFirstIndex < dropIndex) {
                            dropIndex--
                        }

                        if (dragFirstIndex == dropIndex || dropIndex < 0) {
                            return
                        }

                        let selectedRows = tracksModel.selectionModel().selectedIndexes.map(index => index.row)

                        tracksModel.requestTracksMove(selectedRows, dropIndex)
                        dropIndex = -1
                    }

                    function onMouseMove(item, mouseX, mouseY) {
                        if (!dragging) {
                            return
                        }

                        mouseY = view.mapFromItem(item, mouseX, mouseY).y + view.contentY

                        let itemAtCursor = view.itemAt(0, mouseY)
                        let indexAtCursor = view.indexAt(0, mouseY)

                        if (itemAtCursor) {
                            if (itemAtCursor.height / 2 < view.mapToItem(itemAtCursor, 0, mouseY - view.contentY).y) {
                                indexAtCursor++
                            }
                        } else {
                            indexAtCursor = mouseY < 0 ? 0 : view.count
                        }

                        if (dragFirstIndex > indexAtCursor || (dragLastIndex + 1) < indexAtCursor) {
                            dropIndex = indexAtCursor
                            setDraggedStateForTracks(true)
                        } else {
                            dropIndex = -1
                            setDraggedStateForTracks(false)
                        }
                    }

                    function setDraggedStateForTracks(state) {
                        tracksModel.selectionModel().selectedIndexes.forEach(selectedIndex => {
                            let loader = view.itemAtIndex(selectedIndex.row)
                            if (Boolean(loader) && Boolean(loader.item)) {
                                loader.item.dragged = state
                            }
                        })
                    }
                }
            }
        }
    }
}
