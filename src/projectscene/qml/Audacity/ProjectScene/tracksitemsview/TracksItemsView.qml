import QtQuick
import QtQuick.Controls

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene
import Audacity.Project
import Audacity.Playback
import Audacity.Spectrogram
import Audacity.Record

Rectangle {
    id: root

    property var navPanels: null
    property var rulerNavPanels: null

    //! NOTE: the control of the empty project, it has no item of its own,
    //! so the tracks area draws the navigation focus border for it
    property NavigationControl navDefaultControl: null

    property NavigationSection timelineNavigationSection: null

    readonly property alias tracksAreaItem: content

    property bool itemHovered: false
    property bool itemHeaderHovered: false
    property var hoveredItemKey: null

    property var hoveredTrackId: -1
    property double hoveredTrackVerticalPosition
    property double hoveredTrackHeight
    property bool tracksHovered: false

    property bool guidelineVisible: false
    property double guidelinePos: -1

    property alias altPressed: tracksViewState.altPressed
    property alias ctrlPressed: tracksViewState.ctrlPressed
    property alias isSplitMode: splitToolController.active

    signal externalDropAreaEntered(var drop)
    signal externalDropAreaExited
    signal externalDropAreaDropped(var drop)

    onExternalDropAreaEntered: drop => {
        importDropArea.externalDropAreaEntered(drop)
    }

    onExternalDropAreaExited: {
        importDropArea.externalDropAreaExited()
    }

    onExternalDropAreaDropped: drop => {
        importDropArea.externalDropAreaDropped(drop)
    }

    color: ui.theme.backgroundPrimaryColor

    clip: true

    TrackItemsMoveController {
        id: itemsMoveController
        context: timeline.context

        onGuidelineChanged: function (time) {
            root.updateGuidelineAtTime(time)
        }

        onKeyboardTrackChanged: function (trackId) {
            const trackY = tracksViewState.trackVerticalPosition(trackId) + tracksViewState.tracksVerticalOffset
            tracksViewState.ensureVerticallyVisible(tracksViewState.tracksVerticalOffset, tracksItemsView.height, trackY, tracksViewState.trackHeight(trackId))
        }
    }

    MouseHelper {
        id: mouseHelper
    }

    QtObject {
        id: prv

        property bool playRegionActivated: false
        property bool itemHeaderPressed: false
        readonly property int headerHeight: 20

        function cancelItemDragEdit() {
            if (mainMouseArea.pressed) {
                // This will lead to a cancel signal on `mainMouseArea` that will call back into this function,
                // but this time in released state.
                mouseHelper.callUngrabMouseOnItem(mainMouseArea)
                return
            }
            if (itemsMoveController.cancel()) {
                root.hoveredItemKey = null
                root.itemHeaderHovered = false
                tracksItemsView.mouseMoveActive = false
                timeline.context.updateSelectedItemTime()
                return
            }
            if (root.hoveredItemKey) {
                tracksItemsView.cancelItemDragEditRequested(root.hoveredItemKey)
            }
        }

        function setGuidelinePosition(time) {
            root.guidelinePos = timeline.context.timeToPosition(time)
        }

        function updateGuidelineVisibility() {
            root.guidelineVisible = root.guidelinePos >= 0
        }
    }

    PlaybackStateModel {
        id: playbackState
    }

    PlayRegionModel {
        id: playRegionModel
    }

    LeadInRecordingIndicatorModel {
        id: leadInIndicator
    }

    ViewTracksListModel {
        id: tracksModel

        onTotalTracksHeightChanged: {
            let totalContentHeight = tracksModel.totalTracksHeight + tracksViewState.tracksVerticalScrollPadding
            timeline.context.onResizeFrameContentHeight(totalContentHeight)

            const maxOffset = Math.max(totalContentHeight - tracksItemsView.height, 0) + tracksItemsView.listHeaderHeight
            const offset = tracksItemsView.verticalOffset()
            if (offset > maxOffset) {
                tracksItemsView.contentY -= offset - maxOffset
            }
        }

        onEscapePressed: {
            prv.cancelItemDragEdit()
        }
    }

    ProjectPropertiesModel {
        id: project

        onCaptureThumbnail: function captureThumbnail() {
            // hide playCursor for the time grabbing image
            playCursor.visible = false
            project.grabThumbnail(content)
            playCursor.visible = true
        }
    }

    SelectionContextMenuModel {
        id: selectionContextMenuModel
    }

    ContextMenuLoader {
        id: selectionContextMenuLoader

        onHandleMenuItem: function (itemId) {
            selectionContextMenuModel.handleMenuItem(itemId)
        }
    }

    CanvasContextMenuModel {
        id: canvasContextMenuModel
    }

    ContextMenuLoader {
        id: canvasContextMenuLoader

        onHandleMenuItem: function (itemId) {
            canvasContextMenuModel.handleMenuItem(itemId)
        }
    }

    TracksViewStateModel {
        id: tracksViewState
    }

    PlayCursorController {
        id: playCursorController
        context: timeline.context
    }

    PlayRegionController {
        id: playRegionController
        context: timeline.context
    }

    SplitToolController {
        id: splitToolController
        context: timeline.context

        clipHovered: root.itemHovered
        hoveredTrack: root.hoveredTrackId

        onActiveChanged: {
            if (active) {
                selectionViewController.cancelSpectrogramEdit()
                itemsSelection.visible = false
            }
        }
    }

    SelectionViewController {
        id: selectionViewController
        context: timeline.context
        resistancePx: prv.headerHeight
    }

    Component.onCompleted: {
        //! NOTE Models depend on geometry, so let's create a page first and then initialize the models
        Qt.callLater(root.init)

        playbackState.init()
        playRegionModel.init()
        leadInIndicator.init()
        selectionViewController.load()
        selectionContextMenuModel.load()
        canvasContextMenuModel.load()

        splitToolController.init(root)
    }

    function init() {
        timeline.init()
        playRegionController.init()
        playCursorController.init()
        tracksViewState.init()
        itemsMoveController.init()
        project.init()

        //! NOTE Loading tracks, or rather clips, is the most havy operation.
        // Let's make sure that everything is loaded and initialized before this,
        // to avoid double loading at the beginning, when some parameters are initialized.
        Qt.callLater(tracksModel.load)

        //! NOTE setting verticalY has to be done after tracks are loaded,
        // otherwise project always starts at the very top
        Qt.callLater(tracksItemsView.applyTracksVerticalOffset)
    }

    Rectangle {
        id: canvasIndent
        anchors.top: timelineHeader.bottom
        anchors.bottom: parent.bottom
        height: timelineHeader.height
        width: content.anchors.leftMargin
        color: ui.theme.backgroundQuarternaryColor
    }

    Item {
        id: timelineHeader

        anchors.top: parent.top
        anchors.left: parent.left
        anchors.right: parent.right
        height: timeline.height
        z: content.z + 1 // to prevent clips overlapping timeline ruler

        clip: true

        Rectangle {
            id: timelineIndent

            anchors.top: parent.top
            anchors.left: parent.left

            height: timeline.height
            width: content.anchors.leftMargin

            color: timeline.color

            SeparatorLine {
                id: topBorder

                anchors.bottom: parent.bottom

                width: parent.width

                color: ui.theme.strokeColor
            }
        }

        MouseArea {
            id: timelineMouseArea
            anchors.fill: parent
            hoverEnabled: true

            property bool playRegionActivated: false

            function convertToTimelinePosition(e) {
                let position = mapToItem(timeline, Qt.point(e.x, e.y))
                position.x = Math.max(0, position.x)
                position.y = Math.max(0, position.y)
                return position
            }

            onPositionChanged: function (e) {
                let position = convertToTimelinePosition(e)
                timeline.updateCursorPosition(position.x, position.y)
                playRegionController.updatePosition(position.x)
            }

            onPressed: function (e) {
                let position = convertToTimelinePosition(e)
                if (timeline.isMajorSection(position.y)) {
                    playRegionController.startInteraction(position.x, root.ctrlPressed)
                    playRegionActivated = true
                }
            }

            onReleased: function (e) {
                let position = convertToTimelinePosition(e)
                playRegionController.finishInteraction(position.x)
            }

            onClicked: function (e) {
                let position = convertToTimelinePosition(e)
                if (!playRegionActivated) {
                    let time = timeline.context.positionToTime(position.x)
                    playCursorController.seekToTime(time, playbackState.isPlaying || timeline.context.playbackOnRulerClickEnabled)
                    playCursorController.setPlaybackRegionByTime(time, time)
                }
                playRegionActivated = false
            }

            Connections {
                target: root

                function onCtrlPressedChanged() {
                    if (!root.ctrlPressed) {
                        playRegionController.finishInteraction(timelineMouseArea.mouseX)
                    }
                }
            }
        }

        Timeline {
            id: timeline

            anchors.top: parent.top
            anchors.left: timelineIndent.right
            anchors.right: verticalRulerPanelHeader.left

            height: 40

            navigationSection: root.timelineNavigationSection

            Timer {
                id: playCursorReleaseTimer
                interval: 100
                repeat: false
                onTriggered: {
                    head.dragActive = false
                    timeline.displayedPlayCursorX = playCursorController.positionX
                }
            }

            property double displayedPlayCursorX: playCursorController.positionX

            readonly property real devicePixelRatio: Screen.devicePixelRatio > 0 ? Screen.devicePixelRatio : 1
            readonly property real playCursorPixelX: snapToDevicePixel(displayedPlayCursorX)
            readonly property real devicePixel: Math.max(1, Math.round(devicePixelRatio)) / devicePixelRatio

            readonly property real windowOriginX: {
                root.x
                root.width
                return timeline.mapToItem(null, 0, 0).x
            }

            function snapToDevicePixel(x) {
                return Math.round((x + windowOriginX) * devicePixelRatio) / devicePixelRatio - windowOriginX
            }

            function updateCursorPosition(x, y) {
                const snappedTime = timeline.context.applyDetectedSnap(timeline.context.positionToTime(x))
                lineCursor.x = timeline.snapToDevicePixel(timeline.context.timeToPosition(snappedTime))
                timeline.context.updateMousePositionTime(x)
                tracksViewState.setMouseY(Math.max(0, Math.min(y, mainMouseArea.height)))
            }

            Connections {
                target: playCursorController

                function onPositionXChanged() {
                    if (head.dragActive) {
                        return
                    }

                    timeline.displayedPlayCursorX = playCursorController.positionX
                }
            }

            Rectangle {
                id: lineCursor

                y: parent.top
                height: timeline.height
                width: timeline.devicePixel

                color: ui.theme.fontPrimaryColor
            }

            Rectangle {
                id: timelineSelRect

                x: timeline.context.singleItemSelected ? timeline.context.selectedItemStartPosition : timeline.context.selectionStartPosition
                width: timeline.context.singleItemSelected ? timeline.context.selectedItemEndPosition - x : timeline.context.selectionEndPosition - x

                anchors.top: parent.verticalCenter
                anchors.bottom: parent.bottom

                color: ui.theme.extra["selection_highlight_color"]
                opacity: 0.3
            }

            PlayCursorHead {
                id: head

                anchors.top: parent.top
                anchors.topMargin: 24

                property bool dragActive: false
                property double dragPositionX: timeline.displayedPlayCursorX

                x: timeline.playCursorPixelX - lineX

                MouseArea {
                    anchors.fill: parent
                    hoverEnabled: true
                    cursorShape: pressed || timelineMouseArea.pressed ? Qt.ClosedHandCursor : Qt.OpenHandCursor

                    onPressed: function (e) {
                        head.dragActive = true
                        head.dragPositionX = Math.max(mapToItem(timeline, e.x, e.y).x, timeline.context.timeToPosition(0.0))
                        timeline.displayedPlayCursorX = head.dragPositionX
                    }

                    onPositionChanged: function (e) {
                        var ix = Math.max(mapToItem(timeline, e.x, e.y).x, timeline.context.timeToPosition(0.0))
                        if (pressed) {
                            head.dragPositionX = ix
                            timeline.displayedPlayCursorX = ix
                            playCursorController.seekToTime(timeline.context.positionToTime(ix))
                        }
                        timeline.updateCursorPosition(ix, 0)
                    }

                    onReleased: function (e) {
                        var ix = Math.max(mapToItem(timeline, e.x, e.y).x, timeline.context.timeToPosition(0.0))
                        let ixTime = timeline.context.positionToTime(ix)
                        playCursorController.seekToTime(ixTime)
                        if (!timelineMouseArea.playRegionActivated) {
                            playCursorController.seekToTime(ixTime, playbackState.isPlaying || timeline.context.playbackOnRulerClickEnabled)
                            playCursorController.setPlaybackRegionByTime(ixTime, ixTime)
                        }
                        playCursorReleaseTimer.restart()
                    }

                    onCanceled: {
                        playCursorReleaseTimer.stop()
                        head.dragActive = false
                        timeline.displayedPlayCursorX = playCursorController.positionX
                    }
                }
            }
        }

        Rectangle {
            id: verticalRulerPanelHeader

            anchors.top: parent.top
            anchors.right: parent.right
            height: timeline.height
            width: tracksModel.isVerticalRulersVisible ? tracksModel.verticalRulerWidth : 0

            color: ui.theme.backgroundSecondaryColor

            SeparatorLine {
                anchors.left: parent.left
                anchors.bottom: parent.bottom

                width: parent.width

                color: ui.theme.strokeColor
            }

            SeparatorLine {
                anchors.top: parent.top
                anchors.left: parent.left

                orientation: Qt.Vertical

                height: parent.height

                color: ui.theme.strokeColor
            }
        }
    }

    CustomCursor {
        id: customCursor

        readonly property string pencilShape: ":/images/customCursorShapes/Pencil.png"
        readonly property string smoothShape: ":/images/customCursorShapes/Smooth.png"
        readonly property string leftTrimShape: ":/images/customCursorShapes/ClipTrimLeft.png"
        readonly property string rightTrimShape: ":/images/customCursorShapes/ClipTrimRight.png"
        readonly property string leftStretchShape: ":/images/customCursorShapes/ClipStretchLeft.png"
        readonly property string rightStretchShape: ":/images/customCursorShapes/ClipStretchRight.png"

        active: {
            // Don't show custom cursor during playback or recording for sample editing
            if ((content.isNearSample || content.isIsolationMode) && (playbackState.isPlaying || playbackState.isRecording)) {
                return false
            }

            return (content.isIsolationMode || content.isNearSample || content.leftTrimContainsMouse || content.rightTrimContainsMouse || content.leftTrimPressedButtons || content.rightTrimPressedButtons || (content.isBrush && root.itemHovered))
        }
        source: {
            if (content.isBrush) {
                return smoothShape
            }

            if (content.isNearSample || content.isIsolationMode) {
                return pencilShape
            }

            var isLeft = content.leftTrimContainsMouse || content.leftTrimPressedButtons
            if (root.altPressed) {
                return isLeft ? leftStretchShape : rightStretchShape
            }
            return isLeft ? leftTrimShape : rightTrimShape
        }
        size: content.isIsolationMode || (!content.isBrush && content.isNearSample) ? 36 : 26
    }

    Rectangle {
        id: content
        objectName: "ItemsView"
        anchors.leftMargin: 12
        anchors.top: timelineHeader.bottom
        anchors.bottom: parent.bottom
        anchors.left: parent.left
        anchors.right: parent.right

        property bool isBrush: false
        property bool isIsolationMode: false
        property bool isNearSample: false
        property bool leftTrimContainsMouse: false
        property bool rightTrimContainsMouse: false
        property bool leftTrimPressedButtons: false
        property bool rightTrimPressedButtons: false

        GridLines {
            timelineRuler: timeline.ruler
            anchors.fill: parent
        }

        MouseArea {
            id: mainMouseArea
            anchors.fill: parent

            preventStealing: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton

            Component.onCompleted: CustomCursorProvider.setCursorShape(mainMouseArea, ":/images/customCursorShapes/IBeamCursor.png", 26)

            hoverEnabled: true

            property var lastItemClickKey: null
            property bool itemWasMoved: false
            property bool marqueeReleased: false
            property int gestureButton: Qt.NoButton
            property int ignoredButtons: Qt.NoButton
            property point pressStartPosition: Qt.point(0, 0)
            readonly property int moveThreshold: 5

            onWheel: function (wheelEvent) {
                timeline.onWheel(wheelEvent.x, wheelEvent.pixelDelta, wheelEvent.angleDelta)
            }

            onPressed: function (e) {
                if (gestureButton !== Qt.NoButton) {
                    ignoredButtons |= e.button
                    return
                }
                gestureButton = e.button
                ignoredButtons = Qt.NoButton

                itemWasMoved = false

                if (itemsMoveController.keyboardActive) {
                    itemsMoveController.finish()
                }
                if (root.altPressed) {
                    return
                }

                if (e.button === Qt.LeftButton) {
                    if ((root.itemHeaderHovered || prv.itemHeaderPressed) && !(splitToolController.active && splitToolController.hoveredTrackSplittable)) {
                        itemsMoveController.start(hoveredItemKey)
                        lastItemClickKey = root.hoveredItemKey
                    } else {
                        content.forceActiveFocus()

                        const pressBelongsToSplitTool = splitToolController.active && splitToolController.trackSplittable(tracksViewState.trackAtPosition(e.x, e.y))

                        if (!((e.modifiers & (Qt.ControlModifier | Qt.ShiftModifier)) || pressBelongsToSplitTool)) {
                            // Don't move the playhead yet: the seek is deferred to the release
                            // and dropped if this press turns into a drag
                            playCursorController.beginSeekGesture(timeline.context.positionToTime(e.x), e.x, e.y)
                        }

                        if (!pressBelongsToSplitTool) {
                            const spectrogramHit = tracksItemsView.getSpectrogramHit(e.y)
                            selectionViewController.onPressed(timeline.context.positionToTime(e.x), e.y, spectrogramHit)
                            selectionViewController.resetSelectedItems()
                            itemsSelection.visible = true
                        }
                        snapGuidelineToPosition(e.x)

                        splitToolController.mouseDown(e.x)
                        lastItemClickKey = null
                    }

                    pressStartPosition = Qt.point(e.x, e.y)
                } else if (e.button === Qt.RightButton) {
                    selectionViewController.startMarquee(timeline.context.positionToTime(e.x), e.y)
                }
            }

            onPositionChanged: function (e) {
                timeline.updateCursorPosition(e.x, e.y)
                if (itemsMoveController.keyboardActive) {
                    return
                }
                splitToolController.mouseMove(e.x)
                playCursorController.updateSeekGesture(e.x, e.y)

                if (itemsMoveController.active && !itemWasMoved) {
                    var dx = Math.abs(e.x - pressStartPosition.x)
                    var dy = Math.abs(e.y - pressStartPosition.y)
                    if (dx > moveThreshold || dy > moveThreshold) {
                        itemWasMoved = true
                    }
                }

                if (itemsMoveController.active && itemWasMoved) {
                    tracksItemsView.mouseMoveActive = true
                    itemsMoveController.update()
                    tracksItemsView.startAutoScroll()
                } else {
                    selectionViewController.onPositionChanged(timeline.context.positionToTime(e.x), e.y)

                    snapGuidelineToPosition(e.x)
                }
            }

            onReleased: function (e) {
                if (e.button !== gestureButton) {
                    return
                }
                gestureButton = Qt.NoButton

                if (e.button === Qt.RightButton) {
                    const marqueeEnded = selectionViewController.marqueeActive
                    selectionViewController.finishMarquee()
                    if (marqueeEnded) {
                        return
                    }

                    if (root.itemHovered && root.hoveredItemKey) {
                        tracksItemsView.itemContextMenuRequested(root.hoveredItemKey, e.x, e.y, e.modifiers)
                    } else if (!tracksHovered) {
                        canvasContextMenuLoader.show(Qt.point(e.x + timelineIndent.width, e.y + timelineHeader.height), canvasContextMenuModel.items)
                    }
                    return
                }

                if (e.button !== Qt.LeftButton || itemsMoveController.keyboardActive) {
                    return
                }

                marqueeReleased = false

                if (!itemWasMoved && lastItemClickKey) {
                    tracksItemsView.itemReleaseRequested(lastItemClickKey)
                }

                if (itemsMoveController.active) {
                    root.hoveredItemKey = itemsMoveController.finish()
                    tracksItemsView.mouseMoveActive = false
                    tracksItemsView.stopAutoScroll()
                } else {
                    splitToolController.mouseUp(e.x)

                    if (selectionViewController.selectionInProgress) {
                        marqueeReleased = selectionViewController.marqueeActive
                        let releaseTime = timeline.context.positionToTime(e.x)
                        selectionViewController.onReleased(releaseTime, e.y)

                        // Deferred from the press. A plain click repositions the playhead and the
                        // next playback start; a drag selection moves them to its start when stopped.
                        if (playCursorController.endSeekGesture(timeline.context.selectionStartTime)) {
                            playCursorController.setPlaybackRegionByTime(timeline.context.selectionStartTime, timeline.context.selectionEndTime)
                        }
                    } else {
                        playCursorController.cancelSeekGesture()
                    }

                    itemsSelection.visible = false
                    hideGuideline()
                }
            }

            onCanceled: e => {
                gestureButton = Qt.NoButton
                ignoredButtons = Qt.NoButton
                playCursorController.cancelSeekGesture()
                selectionViewController.cancelMarquee()
                prv.cancelItemDragEdit()
            }

            onClicked: e => {
                if (ignoredButtons & e.button) {
                    ignoredButtons &= ~e.button
                    return
                }

                if (e.button !== Qt.LeftButton) {
                    return
                }

                if (!root.itemHovered && !itemWasMoved && !marqueeReleased) {
                    selectionViewController.resetSelectedItems()
                }
            }

            onDoubleClicked: e => {
                if ((ignoredButtons & e.button) || e.button !== Qt.LeftButton) {
                    return
                }

                if (root.isSplitMode && splitToolController.trackSplittable(tracksViewState.trackAtPosition(e.x, e.y))) {
                    return
                }

                if (root.itemHovered && root.hoveredItemKey && selectionViewController.selectItemData(root.hoveredItemKey, e.y)) {
                    playCursorController.seekToTimeKeepingView(timeline.context.selectedItemStartTime)
                    playCursorController.setPlaybackRegionByTime(timeline.context.selectedItemStartTime, timeline.context.selectedItemEndTime)
                } else {
                    selectionViewController.selectTrackAudioData(e.y)
                    playCursorController.seekToTimeKeepingView(timeline.context.selectionStartTime)
                    playCursorController.setPlaybackRegionByTime(timeline.context.selectionStartTime, timeline.context.selectionEndTime)
                }
                itemsSelection.visible = false
            }
        }

        // Drives the snap guideline while hovering empty project space below the last track.
        HoverHandler {
            id: emptyAreaGuidelineHandler

            enabled: !itemsMoveController.active

            function processHover() {
                let pos = point.position
                timeline.updateCursorPosition(pos.x, pos.y)

                if (tracksViewState.trackAtPosition(pos.x, pos.y) !== -1) {
                    // Over a track: let the track container own the guideline.
                    return
                }

                root.snapGuidelineToPosition(pos.x)
            }

            onPointChanged: {
                if (hovered) {
                    processHover()
                }
            }

            onHoveredChanged: {
                if (!hovered) {
                    root.hideGuideline()
                }
            }
        }

        Connections {
            target: timeline.context

            function onFrameTimeChanged() {
                if (emptyAreaGuidelineHandler.hovered && !mainMouseArea.pressed && !tracksViewState.isItemEditInProgress()) {
                    emptyAreaGuidelineHandler.processHover()
                }
            }
        }

        StyledViewScrollAndZoomArea {
            id: tracksItemsViewArea

            anchors.fill: parent
            anchors.rightMargin: tracksModel.isVerticalRulersVisible ? verticalRulerPanelHeader.width : 0

            view: tracksItemsView

            horizontalScrollbarSize: timeline.context.horizontalScrollbarSize
            startHorizontalScrollPosition: timeline.context.startHorizontalScrollPosition

            verticalScrollbarSize: timeline.context.verticalScrollbarSize
            startVerticalScrollPosition: timeline.context.startVerticalScrollPosition

            scrollbarThickness: 12
            scrollbarAlwaysVisibleWhenNeeded: true
            scrollbarOpacityNormal: 0.5
            scrollbarOpacityPressed: 0.8

            TracksListView {
                id: tracksItemsView

                anchors.fill: parent
                clip: false // do not clip so clip handles are visible

                tracksViewState: tracksViewState

                property bool mouseMoveActive: false

                onMouseMoveActiveChanged: {
                    if (mouseMoveActive) {
                        CustomCursorProvider.overrideStandardCursor(Qt.ClosedHandCursor)
                    } else {
                        CustomCursorProvider.restoreCursor()
                    }
                }

                ScrollBar.horizontal: null

                function checkIfAnyTrack(f) {
                    for (let i = 0; i < tracksItemsView.count; i++) {
                        let trackLoader = tracksItemsView.itemAtIndex(i)
                        if (trackLoader && trackLoader.item) {
                            if (f(trackLoader.item)) {
                                return true
                            }
                        }
                    }
                    return false
                }

                function getSpectrogramHit(y) {
                    var spectrogramHit = null
                    checkIfAnyTrack(function (trackItem) {
                        if (trackItem.getSpectrogramHit) {
                            spectrogramHit = trackItem.getSpectrogramHit(y)
                            if (spectrogramHit) {
                                return true
                            }
                        }
                        return false
                    })
                    if (spectrogramHit) {
                        return spectrogramHit
                    } else {
                        return SpectrogramHitFactory.createNullSpectrogramHit()
                    }
                }

                signal itemReleaseRequested(var itemKey)
                signal itemContextMenuRequested(var itemKey, real x, real y, int modifiers)
                signal cancelItemDragEditRequested(var itemKey)
                signal startAutoScroll
                signal stopAutoScroll

                signal previewImportClipRequested(var trackIds, real startPos, var durations, var titles)
                signal clearPreviewImportClip(var excludeTrackIds)

                onContentYChanged: {
                    if (!verticalScrollLocked) {
                        timeline.context.startVerticalScrollPosition = tracksItemsView.verticalOffset() - tracksItemsView.listHeaderHeight
                        if (tracksItemsView.mouseMoveActive) {
                            itemsMoveController.update()
                        }
                    }
                }

                onHeightChanged: {
                    timeline.context.onResizeFrameHeight(tracksItemsView.height)
                    tracksViewState.setTracksViewportHeight(tracksItemsView.height - tracksItemsView.listHeaderHeight)
                }

                Connections {
                    target: timeline.context

                    function onViewContentYChangeRequested(delta) {
                        tracksItemsView.scrollVerticallyBy(delta)
                    }
                }

                interactive: false

                // Keeps tracks just outside the viewport alive, so scrolling
                // vertically does not destroy and recreate their clips
                // (matches the track headers in TracksPanel)
                cacheBuffer: 3000

                model: tracksModel

                delegate: Loader {
                    id: trackItemLoader

                    property var itemData: model
                    property int index: model.index

                    width: tracksItemsView.width

                    sourceComponent: trackType === TrackType.LABEL ? trackLabelsContainer : (trackType === TrackType.MIDI ? trackMidiContainerComp : trackClipsContainerComp)

                    onLoaded: {
                        trackItemLoader.item.init()
                    }

                    Component {
                        id: trackClipsContainerComp

                        TrackClipsContainer {
                            id: trackClipsContainer

                            property var itemData: trackItemLoader.itemData
                            property int index: trackItemLoader.index

                            width: trackItemLoader.width

                            context: timeline.context

                            moveController: itemsMoveController
                            container: tracksItemsView
                            canvas: content

                            trackId: itemData.trackId
                            trackTitle: itemData.trackTitle
                            trackColor: itemData.color
                            headerHeight: prv.headerHeight
                            sampleRate: itemData.trackSampleRate

                            isLeadInRecordingTrack: leadInIndicator.visible && leadInIndicator.trackIds.indexOf(itemData.trackId) !== -1
                            leadInRecordingStartTime: leadInIndicator.startTime

                            isDataSelected: itemData.isDataSelected
                            isTrackSelected: itemData.isTrackSelected
                            isTrackFocused: itemData.isTrackFocused
                            isMultiSelectionActive: itemData.isMultiSelectionActive
                            isTrackAudible: itemData.isTrackAudible
                            dbRange: itemData.dbRange
                            isAutomationEnabled: itemData.isAutomationEnabled
                            isWaveformViewVisible: itemData.isWaveformViewVisible
                            isSpectrogramViewVisible: itemData.isSpectrogramViewVisible

                            moveActive: tracksItemsView.mouseMoveActive || tracksViewState.keyboardMoveActive

                            altPressed: root.altPressed
                            ctrlPressed: root.ctrlPressed

                            selectionInProgress: selectionViewController.selectionInProgress
                            selectionEditInProgress: selectionViewController.selectionEditInProgress
                            verticalSelectionEditInProgress: selectionViewController.verticalSelectionEditInProgress

                            onHoverChanged: function () {
                                root.itemHovered = tracksItemsView.checkIfAnyTrack(function (trackItem) {
                                    return trackItem && trackItem.hover
                                })
                            }

                            selectionStartFrequency: itemData.frequencySelection.startFrequency
                            selectionEndFrequency: itemData.frequencySelection.endFrequency
                            pressedSpectrogram: selectionViewController.pressedSpectrogram
                            spectralSelectionEnabled: selectionViewController.spectralSelectionEnabled
                            selectionController: selectionViewController
                            splitToolActive: splitToolController.active

                            navigationPanel: navPanels && navPanels[index] ? navPanels[index] : null

                            onTrackMousePositionChanged: function (xWithinTrack, yWithinTrack) {
                                let xGlobalPosition = xWithinTrack
                                let yGlobalPosition = y + yWithinTrack - tracksItemsView.contentY

                                timeline.updateCursorPosition(xGlobalPosition, yGlobalPosition)
                            }

                            onTrackItemMousePositionChanged: function (xWithinTrack, yWithinTrack, itemKey) {
                                let xGlobalPosition = xWithinTrack
                                let yGlobalPosition = y + yWithinTrack - tracksItemsView.contentY

                                timeline.updateCursorPosition(xGlobalPosition, yGlobalPosition)

                                root.hoveredTrackId = trackId
                                root.hoveredItemKey = itemKey
                                root.hoveredTrackHeight = tracksViewState.trackHeight(trackId)
                                root.hoveredTrackVerticalPosition = tracksViewState.trackVerticalPosition(trackId)

                                splitToolController.mouseMove(xWithinTrack)
                            }

                            onSetHoveredItemKey: function (itemKey) {
                                root.hoveredItemKey = itemKey
                            }

                            onItemHeaderHoveredChanged: function (val) {
                                root.itemHeaderHovered = val
                            }

                            onItemSelectedRequested: {
                                selectionViewController.resetDataSelection()
                                itemsSelection.visible = false
                            }

                            onSelectionResetRequested: {
                                selectionViewController.resetDataSelection()
                            }

                            onRequestSelectionContextMenu: function (x, y) {
                                let mapped = trackClipsContainer.mapToItem(tracksItemsView, x, y)
                                selectionContextMenuLoader.show(Qt.point(mapped.x + canvasIndent.width, mapped.y + timelineHeader.height), selectionContextMenuModel.items)
                            }

                            onSelectionResize: function (x1, x2, completed) {
                                selectionViewController.onSelectionHorizontalResize(timeline.context.positionToTime(x1), timeline.context.positionToTime(x2), completed)
                            }

                            onEnsureVerticallyVisible: function () {
                                tracksItemsView.ensureVerticallyVisible(this)
                            }

                            onInteractionStarted: {
                                tracksViewState.requestVerticalScrollLock()
                            }

                            onInteractionEnded: {
                                tracksViewState.requestVerticalScrollUnlock()
                            }

                            onItemDragEditCanceled: {
                                root.hoveredItemKey = null
                                root.itemHeaderHovered = false
                                tracksItemsView.mouseMoveActive = false
                                timeline.context.updateSelectedItemTime()
                            }

                            onIsBrushChanged: function () {
                                content.isBrush = tracksItemsView.checkIfAnyTrack(function (track) {
                                    return track && track.isBrush
                                })
                            }

                            onIsIsolationModeChanged: function () {
                                content.isIsolationMode = tracksItemsView.checkIfAnyTrack(function (track) {
                                    return track && track.isIsolationMode
                                })
                            }

                            onIsNearSampleChanged: function () {
                                content.isNearSample = tracksItemsView.checkIfAnyTrack(function (track) {
                                    return track && track.isNearSample
                                })
                            }

                            onLeftTrimContainsMouseChanged: function () {
                                content.leftTrimContainsMouse = tracksItemsView.checkIfAnyTrack(function (track) {
                                    return track && track.leftTrimContainsMouse
                                })
                            }

                            onRightTrimContainsMouseChanged: function () {
                                content.rightTrimContainsMouse = tracksItemsView.checkIfAnyTrack(function (track) {
                                    return track && track.rightTrimContainsMouse
                                })
                            }

                            onLeftTrimPressedButtonsChanged: function () {
                                content.leftTrimPressedButtons = tracksItemsView.checkIfAnyTrack(function (track) {
                                    return track && track.leftTrimPressedButtons
                                })
                            }

                            onRightTrimPressedButtonsChanged: function () {
                                content.rightTrimPressedButtons = tracksItemsView.checkIfAnyTrack(function (track) {
                                    return track && track.rightTrimPressedButtons
                                })
                            }

                            onUpdateItemGuideline: function (time) {
                                root.updateGuidelineAtTime(time)
                            }

                            onHandleTimeGuideline: function (x) {
                                root.snapGuidelineToPosition(x)
                            }

                            Connections {
                                target: tracksItemsView

                                function onPreviewImportClipRequested(tracksIds, startPos, durations, titles) {
                                    for (let i = 0; i < tracksIds.length; i++) {
                                        if (tracksIds[i] == trackClipsContainer.trackId) {
                                            const startTime = timeline.context.positionToTime(startPos)
                                            const endPos = timeline.context.timeToPosition(startTime + durations[i])
                                            trackClipsContainer.movePreviewClip(startPos, endPos - startPos, titles[i])
                                        }
                                    }
                                }

                                function onClearPreviewImportClip(excludeTrackIds) {
                                    if (!excludeTrackIds.includes(trackClipsContainer.trackId)) {
                                        trackClipsContainer.clearPreviewClip()
                                    }
                                }
                            }
                        }
                    }

                    Component {
                        id: trackMidiContainerComp

                        TrackMidiContainer {
                            property var itemData: trackItemLoader.itemData
                            property int index: trackItemLoader.index

                            width: trackItemLoader.width

                            context: timeline.context
                            canvas: content
                            container: tracksItemsView
                            canvasIndentWidth: content.anchors.leftMargin

                            trackId: itemData.trackId
                            trackTitle: itemData.trackTitle
                            trackColor: itemData.color
                            snapEnabled: tracksViewState.snapEnabled

                            isDataSelected: itemData.isDataSelected
                            isTrackSelected: itemData.isTrackSelected
                            isTrackFocused: itemData.isTrackFocused
                            isMultiSelectionActive: itemData.isMultiSelectionActive
                            isTrackAudible: itemData.isTrackAudible

                            selectionInProgress: selectionViewController.selectionInProgress
                            selectionEditInProgress: selectionViewController.selectionEditInProgress
                            verticalSelectionEditInProgress: selectionViewController.verticalSelectionEditInProgress

                            navigationPanel: navPanels && navPanels[index] ? navPanels[index] : null

                            onInteractionStarted: {
                                tracksViewState.requestVerticalScrollLock()
                            }

                            onInteractionEnded: {
                                tracksViewState.requestVerticalScrollUnlock()
                            }

                            onUpdateItemGuideline: function (time) {
                                root.updateGuidelineAtTime(time)
                            }
                        }
                    }

                    Component {
                        id: trackLabelsContainer

                        TrackLabelsContainer {
                            property var itemData: trackItemLoader.itemData
                            property int index: trackItemLoader.index

                            width: trackItemLoader.width

                            context: timeline.context
                            moveController: itemsMoveController
                            container: tracksItemsView
                            canvas: content
                            canvasIndentWidth: content.anchors.leftMargin

                            trackId: itemData.trackId
                            trackTitle: itemData.trackTitle
                            isDataSelected: itemData.isDataSelected
                            isTrackSelected: itemData.isTrackSelected
                            isTrackFocused: itemData.isTrackFocused
                            isMultiSelectionActive: itemData.isMultiSelectionActive
                            isTrackAudible: itemData.isTrackAudible

                            moveActive: tracksItemsView.mouseMoveActive || tracksViewState.keyboardMoveActive

                            altPressed: root.altPressed
                            ctrlPressed: root.ctrlPressed

                            selectionInProgress: selectionViewController.selectionInProgress
                            selectionEditInProgress: selectionViewController.selectionEditInProgress
                            verticalSelectionEditInProgress: selectionViewController.verticalSelectionEditInProgress

                            navigationPanel: navPanels && navPanels[index] ? navPanels[index] : null

                            onHoverChanged: function () {
                                root.itemHovered = tracksItemsView.checkIfAnyTrack(function (trackItem) {
                                    return trackItem && trackItem.hover
                                })
                            }

                            onTrackItemMousePositionChanged: function (xWithinTrack, yWithinTrack, itemKey) {
                                let xGlobalPosition = xWithinTrack
                                let yGlobalPosition = y + yWithinTrack - tracksItemsView.contentY

                                timeline.updateCursorPosition(xGlobalPosition, yGlobalPosition)

                                root.hoveredTrackId = trackId
                                root.hoveredItemKey = itemKey
                                root.hoveredTrackHeight = tracksViewState.trackHeight(trackId)
                                root.hoveredTrackVerticalPosition = tracksViewState.trackVerticalPosition(trackId)

                                splitToolController.mouseMove(xWithinTrack)
                            }

                            onSetHoveredItemKey: function (itemKey) {
                                root.hoveredItemKey = itemKey
                            }

                            onItemHeaderHoveredChanged: function (val) {
                                root.itemHeaderHovered = val
                            }

                            //! NOTE Whether a header is hovered can be out of date at the press: a label tells that it took the press
                            onItemHeaderPressed: function (itemKey) {
                                root.hoveredItemKey = itemKey
                                prv.itemHeaderPressed = true
                                Qt.callLater(() => prv.itemHeaderPressed = false)
                            }

                            onInteractionStarted: {
                                tracksViewState.requestVerticalScrollLock()
                            }

                            onInteractionEnded: {
                                tracksViewState.requestVerticalScrollUnlock()
                            }

                            onItemDragEditCanceled: {
                                root.hoveredItemKey = null
                                root.itemHeaderHovered = false
                                tracksItemsView.mouseMoveActive = false
                            }

                            onSelectionResize: function (x1, x2, completed) {
                                selectionViewController.onSelectionHorizontalResize(timeline.context.positionToTime(x1), timeline.context.positionToTime(x2), completed)
                            }

                            onRequestSelectionContextMenu: function (x, y) {
                                let mapped = trackItemLoader.item.mapToItem(tracksItemsView, x, y)
                                selectionContextMenuLoader.show(Qt.point(mapped.x + canvasIndent.width, mapped.y + timelineHeader.height), selectionContextMenuModel.items)
                            }

                            onItemSelectedRequested: {
                                selectionViewController.resetDataSelection()
                                itemsSelection.visible = false
                            }

                            onSelectionResetRequested: {
                                selectionViewController.resetDataSelection()
                            }

                            onUpdateItemGuideline: function (time) {
                                root.updateGuidelineAtTime(time)
                            }

                            onHandleTimeGuideline: function (x) {
                                root.snapGuidelineToPosition(x)
                            }

                            onEnsureVerticallyVisible: function () {
                                tracksItemsView.ensureVerticallyVisible(this)
                            }
                        }
                    }
                }
            }

            onPinchToZoom: function (scale, pos) {
                timeline.context.pinchToZoom(scale, pos)
            }

            onScrollHorizontal: function (newPos) {
                timeline.context.scrollHorizontal(newPos)
            }

            onScrollVertical: function (newPos) {
                timeline.context.scrollVertical(newPos)
            }
        }

        Rectangle {
            id: itemsSelection

            anchors.top: parent.top
            anchors.bottom: parent.bottom
            color: ui.theme.extra["selection_highlight_color"]
            opacity: 0.05
            visible: false

            x: Math.max(timeline.context.selectionStartPosition, 0.0)
            width: timeline.context.selectionEndPosition - x
        }

        Rectangle {
            id: marqueeSelection

            visible: selectionViewController.marqueeActive

            x: selectionViewController.marqueeRect.x
            y: selectionViewController.marqueeRect.y
            width: selectionViewController.marqueeRect.width
            height: selectionViewController.marqueeRect.height

            color: ui.colorWithAlphaF(ui.theme.extra["marquee_selection_color"], 0.12)
            border.color: ui.theme.extra["marquee_selection_color"]
            border.width: 1
        }

        PlaybackSeekLine {
            anchors.top: tracksItemsViewArea.top
            anchors.bottom: parent.bottom

            x: timeline.snapToDevicePixel(timeline.context.lastPlaybackSeekPosition)
            // The seek line marks "where playback will resume" — meaningless
            // while recording (the playhead is being driven by record position),
            // so hide it to avoid showing a stale marker at the pre-record cursor.
            visible: !playbackState.isRecording
        }

        PlayCursorLine {
            id: playCursor

            anchors.top: tracksItemsViewArea.top
            anchors.bottom: parent.bottom

            x: timeline.playCursorPixelX
        }

        Rectangle {
            id: snapGuideline

            anchors.top: content.top
            anchors.bottom: content.bottom

            width: timeline.devicePixel
            x: timeline.snapToDevicePixel(playRegionController.guidelineVisible ? playRegionController.guidelinePosition : (root.guidelineVisible ? root.guidelinePos : -1))

            color: tracksViewState.snapEnabled ? ui.theme.extra["guideline_snap_enabled_color"] : ui.theme.extra["guideline_snap_disabled_color"]

            visible: root.guidelineVisible || playRegionController.guidelineVisible
        }

        Rectangle {
            id: splitGuideline

            x: timeline.snapToDevicePixel(splitToolController.guidelinePosition)
            y: splitToolController.singleTrack ? hoveredTrackVerticalPosition : 0

            width: timeline.devicePixel
            height: splitToolController.singleTrack ? hoveredTrackHeight : content.height

            color: ui.theme.extra["guideline_split_color"]

            visible: splitToolController.guidelineVisible
        }

        VerticalRulersPanel {
            id: verticalRulers

            model: tracksModel
            context: timeline.context
            navPanels: root.rulerNavPanels

            height: parent.height
            width: verticalRulerPanelHeader.width
            anchors.right: parent.right
            anchors.bottom: parent.bottom
        }

        NavigationFocusBorder {
            navigationCtrl: root.navDefaultControl
            drawOutsideParent: false
        }
    }

    LoopRegionGuideline {
        id: loopRegionGuidelineLeft
        anchors.top: parent.top
        anchors.bottom: parent.bottom
        z: timelineHeader.z + 1
        context: timeline.context
        time: playRegionModel.start
        contentX: content.x
        windowOriginX: timeline.windowOriginX
        visible: playRegionModel.active
    }

    LoopRegionGuideline {
        id: loopRegionGuidelineRight
        anchors.top: parent.top
        anchors.bottom: parent.bottom
        z: timelineHeader.z + 1
        context: timeline.context
        time: playRegionModel.end
        contentX: content.x
        windowOriginX: timeline.windowOriginX
        visible: playRegionModel.active
    }

    ImportDropArea {
        id: importDropArea

        anchors.fill: root

        tracksItemsView: tracksItemsView
        tracksViewState: tracksViewState
        timeline: timeline

        onSetGuidelineRequested: function (pos, visibility) {
            root.guidelinePos = pos
            root.guidelineVisible = visibility
        }
    }

    function snapGuidelineToPosition(x) {
        let time = timeline.context.applyDetectedSnap(timeline.context.positionToTime(x))
        root.updateGuidelineAtTime(timeline.context.findGuideline(time))
    }

    function updateGuidelineAtTime(time) {
        prv.setGuidelinePosition(time)
        prv.updateGuidelineVisibility()
    }

    function hideGuideline() {
        root.guidelineVisible = false
    }
}
