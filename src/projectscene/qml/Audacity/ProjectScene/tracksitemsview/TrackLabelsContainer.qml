import QtQuick

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

TrackItemsContainer {
    id: root

    TrackLabelsListModel {
        id: labelsModel
        moveController: root.moveController
        trackId: root.trackId
        context: root.context
    }

    TrackLabelsLayoutManager {
        id: layoutManager
        labelsModel: labelsModel
        context: root.context
    }

    onInitRequired: function () {
        labelsModel.init()
        layoutManager.init()
    }

    contentComponent: Component {
        Item {
            Item {
                id: labelsClipArea

                anchors.fill: parent
                anchors.leftMargin: -root.canvasIndentWidth
                anchors.bottomMargin: root.bottomSeparatorHeight
                z: 1
                clip: true

                Item {
                    id: labelsContainer

                    anchors.fill: parent
                    anchors.leftMargin: root.canvasIndentWidth

                    function mapToAllLabels(e, f) {
                        for (let i = 0; i < repeater.count; i++) {
                            let labelLoader = repeater.itemAt(i)
                            if (labelLoader && labelLoader.item) {
                                let labelPos = labelLoader.mapFromItem(this, e.x, e.y)
                                f(labelLoader.item, {
                                    button: e.button,
                                    modifiers: e.modifiers,
                                    x: labelPos.x,
                                    y: labelPos.y
                                })
                            }
                        }
                    }

                    function checkIfAnyLabel(f) {
                        for (let i = 0; i < repeater.count; i++) {
                            let labelLoader = repeater.itemAt(i)
                            if (labelLoader && labelLoader.item) {
                                if (f(labelLoader.item)) {
                                    return true
                                }
                            }
                        }
                        return false
                    }

                    property bool pressAlreadySelected: false

                    //! NOTE Where a stalk lies over a header, both take the press
                    function selectOncePerPress(key, select) {
                        if (pressAlreadySelected) {
                            return
                        }
                        pressAlreadySelected = true
                        Qt.callLater(() => labelsContainer.pressAlreadySelected = false)
                        select()
                        root.itemHeaderPressed(key)
                    }

                    MouseArea {
                        id: labelsContainerMouseArea
                        anchors.fill: parent

                        propagateComposedEvents: true

                        hoverEnabled: true
                        pressAndHoldInterval: 0

                        cursorShape: Qt.BlankCursor
                        enabled: !root.selectionInProgress

                        // While a selection edit is in progress the cursor on the track body
                        // should indicate a horizontal resize. We reuse SelectionLeft.png as a
                        // generic selection-edit cursor here — the actual left/right edge
                        // direction is handled by ItemsSelection's own handle MouseAreas.
                        readonly property string selectionEditCursor: ":/images/customCursorShapes/SelectionLeft.png"
                        readonly property string idleCursor: ":/images/customCursorShapes/IBeamCursor.png"
                        readonly property int iBeamSize: 26

                        function updateCustomCursor() {
                            if (root.selectionEditInProgress) {
                                CustomCursorProvider.setCursorShape(labelsContainerMouseArea, selectionEditCursor)
                            } else {
                                CustomCursorProvider.setCursorShape(labelsContainerMouseArea, idleCursor, iBeamSize)
                            }
                        }

                        // Timer to wait for hover state to update after item creation
                        Timer {
                            id: clearGuidelineTimer
                            interval: 0

                            onTriggered: {
                                if (root.moveActive || labelsContainerMouseArea.containsMouse) {
                                    return
                                }

                                const overAnyLabel = labelsContainer.checkIfAnyLabel(labelItem => labelItem.hover)
                                if (!overAnyLabel) {
                                    root.clearItemGuideline()
                                }
                            }
                        }

                        Component.onCompleted: updateCustomCursor()
                        Connections {
                            target: root
                            function onSelectionEditInProgressChanged() {
                                labelsContainerMouseArea.updateCustomCursor()
                            }
                        }

                        onPressed: function (e) {
                            e.accepted = false
                        }

                        onClicked: function (e) {
                            e.accepted = false
                        }

                        onReleased: function (e) {
                            e.accepted = false
                        }

                        onDoubleClicked: function (e) {
                            e.accepted = true
                        }

                        onPositionChanged: function (e) {
                            labelsContainer.mapToAllLabels(e, function (labelItem, mouseEvent) {
                                labelItem.labelItemMousePositionChanged(mouseEvent.x, mouseEvent.y)
                            })

                            let time = root.context.findGuideline(root.context.positionToTime(e.x, true))
                            root.updateItemGuideline(time)
                        }

                        onContainsMouseChanged: function () {
                            labelsContainer.mapToAllLabels({
                                x: mouseX,
                                y: mouseY
                            }, function (labelItem, mouseEvent) {
                                labelItem.setContainsMouse(containsMouse)
                            })

                            if (!containsMouse && !root.moveActive) {
                                clearGuidelineTimer.restart()
                            } else {
                                clearGuidelineTimer.stop()
                            }
                        }

                        Connections {
                            target: root.context

                            function onFrameTimeChanged() {
                                if (labelsContainerMouseArea.containsMouse && !root.moveActive && !root.selectionInProgress) {
                                    let time = root.context.findGuideline(root.context.positionToTime(labelsContainerMouseArea.mouseX, true))
                                    root.updateItemGuideline(time)
                                }
                            }
                        }
                    }

                    Repeater {
                        id: repeater
                        model: labelsModel

                        delegate: Loader {
                            id: labelLoader

                            property var itemData: model.item

                            height: parent.height - y
                            width: itemData.width
                            x: itemData.x
                            y: (itemData.visualHeight + 2) * itemData.level
                            z: Boolean(itemData) && itemData.isEditing ? 1000 : itemData.level

                            asynchronous: true

                            active: !itemData.dragged
                            enabled: !itemData.isDragGhost

                            onActiveChanged: {
                                if (!active) {
                                    // The dragged label is destroyed before it can report that it is no longer hovered
                                    root.itemHeaderHoveredChanged(false)
                                    root.hover = labelsContainer.checkIfAnyLabel(labelItem => labelItem.hover)
                                }
                            }

                            visible: y < root.height

                            sourceComponent: {
                                if (!itemData.focused) {
                                    if ((itemData.x + itemData.width) < (0 - labelsModel.cacheBufferPx)) {
                                        return null
                                    }

                                    if (itemData.x > (labelsContainer.width + labelsModel.cacheBufferPx)) {
                                        return null
                                    }
                                }

                                return labelComp
                            }

                            Component {
                                id: labelComp

                                LabelItem {
                                    id: item

                                    property var itemData: labelLoader.itemData

                                    readonly property bool titleEditRequested: Boolean(itemData) && itemData.titleEditRequested

                                    function startRequestedTitleEdit() {
                                        if (!Boolean(itemData)) {
                                            return
                                        }

                                        item.editTitle()
                                        labelsModel.titleEditRequestHandled(itemData.key)
                                    }

                                    onTitleEditRequestedChanged: {
                                        if (titleEditRequested) {
                                            Qt.callLater(startRequestedTitleEdit)
                                        }
                                    }

                                    title: Boolean(itemData) ? itemData.title : ""
                                    labelColor: Boolean(itemData) ? itemData.color : null
                                    labelKey: Boolean(itemData) ? itemData.key : null
                                    isSelected: Boolean(itemData) && itemData.selected
                                    isFocused: Boolean(itemData) && itemData.focused

                                    selectionInProgress: root.selectionInProgress
                                    selectionEditInProgress: root.selectionEditInProgress
                                    verticalSelectionEditInProgress: root.verticalSelectionEditInProgress

                                    isLeftLinked: Boolean(itemData) && itemData.isLeftLinked
                                    isRightLinked: Boolean(itemData) && itemData.isRightLinked
                                    isLinkedActive: Boolean(itemData) && itemData.isLinkedActive
                                    isPoint: Boolean(itemData) && itemData.isPoint
                                    leftVisibleMargin: Boolean(itemData) ? itemData.leftVisibleMargin : 0

                                    startTime: Boolean(itemData) ? itemData.time.startTime : 0
                                    endTime: Boolean(itemData) ? itemData.time.endTime : 0

                                    timeSelection.isDataSelected: root.isDataSelected
                                    timeSelection.startTime: root.context.selectionStartTime
                                    timeSelection.endTime: root.context.selectionEndTime
                                    timeSelection.start: Boolean(itemData) ? Math.floor(root.context.selectionStartPosition - itemData.x + 0.5) : 0
                                    timeSelection.width: Boolean(itemData) ? Math.floor(root.context.selectionEndPosition - itemData.x + 0.5) - timeSelection.start : 0
                                    timeSelection.color: Boolean(itemData) ? labelsModel.timeSelectionColor(itemData.color) : "transparent"

                                    container: repeater

                                    navigation.name: Boolean(itemData) ? itemData.key.itemId() : ""
                                    navigation.panel: root.navigationPanel
                                    navigation.column: Boolean(itemData) ? Math.floor(itemData.x) : 0
                                    navigation.accessible.name: Boolean(itemData) ? itemData.title : ""
                                    navigation.onActiveChanged: {
                                        if (navigation.highlight) {
                                            root.context.animatedInsureVisible(itemData.time.startTime)
                                            root.ensureVerticallyVisible()
                                        }
                                    }

                                    onLabelItemMousePositionChanged: function (xWithinLabel, yWithinLabel) {
                                        var yWithinTrack = yWithinLabel
                                        var xWithinTrack = xWithinLabel + itemData.x

                                        trackItemMousePositionChanged(xWithinTrack, yWithinTrack, itemData.key)

                                        // During a move/stretch the guideline follows the dragged edge
                                        // (handleLabelGuideline), not the cursor.
                                        const editInProgress = root.moveActive || itemData.isEditing
                                        if (!editInProgress) {
                                            let time = root.context.findGuideline(root.context.positionToTime(xWithinTrack, true))
                                            root.updateItemGuideline(time)
                                        }
                                    }

                                    onRequestSelected: {
                                        labelsContainer.selectOncePerPress(itemData.key, () => labelsModel.selectLabel(itemData.key))
                                    }

                                    onRequestSingleSelected: {
                                        labelsContainer.selectOncePerPress(itemData.key, () => labelsModel.selectLabel(itemData.key))
                                    }

                                    onRequestSelectLinkedGroup: function (rightSide) {
                                        labelsContainer.selectOncePerPress(itemData.key, () => labelsModel.selectLabelWithSharedStalk(itemData.key, rightSide))
                                    }

                                    onRequestSelectionReset: {
                                        labelsModel.resetSelectedLabels()
                                        root.selectionResetRequested()
                                    }

                                    onTitleEditStarted: {
                                        itemData.isEditing = true
                                    }

                                    onTitleEditAccepted: function (newTitle) {
                                        labelsModel.changeLabelTitle(itemData.key, newTitle)
                                        labelsModel.resetSelectedLabels()
                                    }

                                    onTitleEditCanceled: {
                                        labelsModel.resetSelectedLabels()
                                    }

                                    onTitleEditFinished: {
                                        itemData.isEditing = false
                                    }

                                    onLabelStartEditRequested: function () {
                                        itemData.isEditing = true
                                        labelsModel.startEditItem(itemData.key)
                                    }

                                    onLabelEndEditRequested: function () {
                                        labelsModel.endEditItem(itemData.key)
                                        itemData.isEditing = false
                                    }

                                    onLabelCancelDragEditRequested: function () {
                                        if (labelsModel.cancelItemDragEdit(itemData.key)) {
                                            root.itemDragEditCanceled()
                                        }
                                        itemData.isEditing = false
                                        root.clearItemGuideline()
                                    }

                                    onLabelLeftStretchRequested: function (unlink, completed) {
                                        var leftLinkedLabelKey = layoutManager.leftLinkedLabel(itemData.key)
                                        labelsModel.stretchLabelLeft(itemData.key, leftLinkedLabelKey, unlink, completed)

                                        handleLabelGuideline(itemData.key, Direction.Left, completed)
                                    }

                                    onLabelRightStretchRequested: function (unlink, completed) {
                                        var rightLinkedLabelKey = layoutManager.rightLinkedLabel(itemData.key)
                                        labelsModel.stretchLabelRight(itemData.key, rightLinkedLabelKey, unlink, completed)

                                        handleLabelGuideline(itemData.key, Direction.Right, completed)
                                    }

                                    onHeaderHoveredChanged: function () {
                                        root.itemHeaderHoveredChanged(headerHovered)
                                    }

                                    onHoverChanged: function () {
                                        root.hover = labelsContainer.checkIfAnyLabel(function (labelItem) {
                                            return labelItem && labelItem.hover
                                        })
                                    }

                                    onVisualWidthChanged: function () {
                                        itemData.visualWidth = item.visualWidth
                                    }

                                    onActivateLeftLinkedLabel: {
                                        layoutManager.activateLeftLinkedLabel(itemData.key)
                                    }

                                    onActivateRightLinkedLabel: {
                                        layoutManager.activateRightLinkedLabel(itemData.key)
                                    }

                                    onDeactivateLinkedLabel: {
                                        layoutManager.deactivateLinkedLabel(itemData.key)
                                    }

                                    Connections {
                                        target: labelsModel
                                        function onItemContextMenuOpenRequested(key) {
                                            if (key === item.itemData.key) {
                                                item.openContextMenu()
                                            }
                                        }
                                    }

                                    Connections {
                                        target: root.container
                                        function onItemContextMenuRequested(itemKey, x, y, modifiers) {
                                            if (itemKey === item.itemData.key) {
                                                const pos = item.mapFromItem(root.canvas, x, y)
                                                item.openContextMenuAt(pos.x, pos.y)
                                            }
                                        }
                                    }

                                    Component.onCompleted: {
                                        itemData.visualHeight = item.headerDefaultHeight

                                        if (titleEditRequested) {
                                            Qt.callLater(startRequestedTitleEdit)
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }

            // this one is transparent, it's on top of the labels
            // to have extend/reduce selection area handles
            ItemsSelection {
                id: labelsSelection

                isDataSelected: root.isDataSelected
                selectionInProgress: root.selectionInProgress
                context: root.context

                anchors.fill: parent
                z: 1

                onSelectionResize: function (x1, x2, completed) {
                    root.selectionResize(x1, x2, completed)
                }

                onRequestSelectionContextMenu: function (x, y) {
                    let position = mapToItem(root.parent, Qt.point(x, y))
                    root.requestSelectionContextMenu(position.x, position.y)
                }

                onHandleGuideline: function (x, completed) {
                    root.handleTimeGuideline(x, completed)
                }
            }
        }
    }

    Connections {
        target: root.container

        function onItemReleaseRequested(itemKey) {
            labelsModel.toggleTracksDataSelectionByLabel(itemKey)
        }

        function onCancelItemDragEditRequested(itemKey) {
            if (labelsModel.cancelItemDragEdit(itemKey)) {
                root.itemDragEditCanceled()
            }
        }

        function onStartAutoScroll() {
            if (root.context) {
                root.context.startAutoScroll(root.context.mousePositionTime())
            }
        }

        function onStopAutoScroll() {
            if (root.context) {
                root.context.stopAutoScroll()
            }
        }
    }

    function handleLabelGuideline(labelKey, direction, completed) {
        if (labelsModel.containsItem(labelKey)) {
            if (completed) {
                root.clearItemGuideline()
            } else {
                let time = labelsModel.findGuideline(labelKey, direction)
                updateItemGuideline(time)
            }
        }
    }
}
