import QtQuick

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene
import Audacity.Playback
import Audacity.Spectrogram

TrackItemsContainer {
    id: root

    property bool isBrush: false
    property bool isIsolationMode: false
    property bool isNearSample: false
    property bool leftTrimContainsMouse: false
    property bool rightTrimContainsMouse: false
    property bool leftTrimPressedButtons: false
    property bool rightTrimPressedButtons: false
    //! While a fade is dragged, the guideline follows the end of the fade rather than the cursor
    property bool fadeEditActive: false
    property real dbRange: -60.0
    property color trackColor
    required property int headerHeight
    required property bool isAutomationEnabled
    required property bool isWaveformViewVisible
    required property bool isSpectrogramViewVisible
    required property double selectionStartFrequency
    required property double selectionEndFrequency
    required property bool spectralSelectionEnabled
    required property var pressedSpectrogram
    required property double sampleRate
    required property var selectionController
    required property bool splitToolActive

    signal movePreviewClip(int x, int width, string title)
    signal clearPreviewClip
    signal trackMousePositionChanged(real x, real y)

    //! Where a clip nobody interacts with can show as a light view instead of a full ClipItem
    readonly property bool lightViewPossible: root.isWaveformViewVisible && !root.isSpectrogramViewVisible && !root.isAutomationEnabled

    QtObject {
        id: prv
        readonly property bool isMultiView: root.isSpectrogramViewVisible && root.isWaveformViewVisible
        readonly property real viewHeight: (root.height - root.headerHeight) / (prv.isMultiView ? 2 : 1)
    }

    Rectangle {
        id: clipHeaderArea

        anchors.top: parent.top
        anchors.left: parent.left
        anchors.right: parent.right
        anchors.leftMargin: (root.canvas && root.canvas.anchors && root.canvas.anchors.leftMargin) ? -root.canvas.anchors.leftMargin : 0
        height: root.headerHeight

        color: ui.theme.extra["black_color"]
        opacity: 0.1
    }

    PlaybackStateModel {
        id: playbackState
    }

    Component.onCompleted: playbackState.init()

    TrackClipsListModel {
        id: clipsModel
        moveController: root.moveController
        trackId: root.trackId
        context: root.context
    }

    onInitRequired: function () {
        clipsModel.init()
    }

    function changeClipTitle(index, newTitle) {
        clipsModel.changeClipTitle(index, newTitle)
        clipsModel.resetSelectedClips()
    }

    function getSpectrogramHit(mouseY) {
        if (!contentItem) {
            return null
        }
        // Get spectrogram hit does the mapping to canvas internally
        const e = {
            x: 0,
            y: 0
        }
        var hit = null
        contentItem.clipsContainer.mapToAllClips(e, function (clipItem, mouseEvent, controller) {
            hit = clipItem.getSpectrogramHit(mouseY)
            if (hit) {
                controller.shouldStop = true
            }
        })
        return hit
    }

    onCtrlPressedChanged: {
        if (!root.ctrlPressed && contentItem) {
            contentItem.clipsContainer.mapToAllClips({
                x: 0,
                y: 0
            }, function (clipItem, mouseEvent) {
                clipItem.isIsolationMode = false
            })
        }
    }

    contentComponent: Component {
        Item {
            property alias clipsContainer: clipsContainer

            //! clip
            Item {
                id: clipsContainer

                anchors.fill: parent
                anchors.bottomMargin: root.bottomSeparatorHeight
                z: 1

                property double targetHeightRatio: 0.5
                readonly property int minChannelHeight: 20
                readonly property int viewHeight: prv.isMultiView ? (root.height / 2) : root.height
                readonly property int yMinValue: Math.min(viewHeight / 2, minChannelHeight)
                readonly property int yMaxValue: Math.max(viewHeight / 2, viewHeight - minChannelHeight)

                property bool multiSampleEdit: false
                property int currentChannel: 0

                //! NOTE A light view has none of what the clips are asked for or told below
                function isFullClipItem(item) {
                    return Boolean(item) && !item.isLightView
                }

                //! NOTE A full ClipItem that goes away, e.g. back to a light view, doesn't tell that it is
                //! no longer hovered or near a sample
                function refreshClipStates(headerWasHovered) {
                    root.isNearSample = checkIfAnyClip(clipItem => clipItem.isNearSample)
                    root.hover = checkIfAnyClip(clipItem => clipItem.hover)
                    root.isBrush = checkIfAnyClip(clipItem => clipItem.isBrush)
                    root.leftTrimContainsMouse = checkIfAnyClip(clipItem => clipItem.leftTrimContainsMouse)
                    root.rightTrimContainsMouse = checkIfAnyClip(clipItem => clipItem.rightTrimContainsMouse)
                    root.leftTrimPressedButtons = checkIfAnyClip(clipItem => clipItem.leftTrimPressedButtons)
                    root.rightTrimPressedButtons = checkIfAnyClip(clipItem => clipItem.rightTrimPressedButtons)
                    //! NOTE Whether a header is hovered is told for all the tracks together: a clip that goes away
                    //! in this track must not take it back for a header hovered in another one
                    if (headerWasHovered) {
                        root.itemHeaderHoveredChanged(checkIfAnyClip(clipItem => clipItem.headerHovered))
                    }
                }

                function mapToAllClips(e, f) {
                    const controller = {
                        shouldStop: false
                    }
                    for (let i = 0; i < repeator.count; i++) {
                        let clipLoader = repeator.itemAt(i)
                        if (clipLoader && isFullClipItem(clipLoader.item)) {
                            let clipPos = clipLoader.mapFromItem(this, e.x, e.y)
                            f(clipLoader.item, {
                                button: e.button,
                                modifiers: e.modifiers,
                                x: clipPos.x,
                                y: clipPos.y
                            }, controller)
                            if (controller.shouldStop) {
                                break
                            }
                        }
                    }
                }

                function checkIfAnyClip(f) {
                    for (let i = 0; i < repeator.count; i++) {
                        let clipLoader = repeator.itemAt(i)
                        if (clipLoader && isFullClipItem(clipLoader.item)) {
                            if (f(clipLoader.item)) {
                                return true
                            }
                        }
                    }
                    return false
                }

                function updateChannelHeightRatio(position) {
                    const newY = Math.min(Math.max(position, yMinValue), yMaxValue)
                    root.trackViewState.changeChannelHeightRatio(newY / viewHeight)
                }

                function resetTargetHeightRatio() {
                    targetHeightRatio = root.trackViewState.channelHeightRatio
                }

                onHeightChanged: {
                    updateChannelHeightRatio(clipsContainer.targetHeightRatio * viewHeight)
                }

                MouseArea {
                    id: clipsContainerMouseArea
                    propagateComposedEvents: true
                    hoverEnabled: true
                    pressAndHoldInterval: 0
                    enabled: !root.selectionInProgress
                    cursorShape: Qt.BlankCursor

                    // While a selection edit is in progress the cursor on the track body
                    // should indicate a horizontal resize. We reuse SelectionLeft.png as a
                    // generic selection-edit cursor here — the actual left/right edge
                    // direction is handled by ItemsSelection's own handle MouseAreas.
                    readonly property string selectionEditCursor: ":/images/customCursorShapes/SelectionLeft.png"
                    readonly property string idleCursor: ":/images/customCursorShapes/IBeamCursor.png"
                    readonly property int iBeamSize: 26

                    function updateCustomCursor() {
                        if (root.selectionEditInProgress) {
                            CustomCursorProvider.setCursorShape(clipsContainerMouseArea, selectionEditCursor)
                        } else {
                            CustomCursorProvider.setCursorShape(clipsContainerMouseArea, idleCursor, iBeamSize)
                        }
                    }

                    // Timer to wait for hover state to update after item creation
                    Timer {
                        id: clearGuidelineTimer
                        interval: 0

                        onTriggered: {
                            if (root.moveActive || clipsContainerMouseArea.containsMouse) {
                                return
                            }

                            const overAnyClip = clipsContainer.checkIfAnyClip(clipItem => clipItem.hover || clipItem.leftTrimContainsMouse || clipItem.rightTrimContainsMouse)
                            if (!overAnyClip) {
                                root.clearItemGuideline()
                            }
                        }
                    }

                    Component.onCompleted: updateCustomCursor()
                    Connections {
                        target: root
                        function onSelectionEditInProgressChanged() {
                            clipsContainerMouseArea.updateCustomCursor()
                        }
                    }

                    anchors.fill: parent

                    // Only grab mouse buttons in sample/brush editing; otherwise let
                    // presses fall through to the main area (selection, seek, etc.)
                    // while still receiving hover moves to drive the snap guideline.
                    onPressed: function (e) {
                        // Try sending the click to select the clip if its ClipItem is not yet created
                        if (root.lightViewPossible && e.button === Qt.LeftButton && !root.splitToolActive && !root.trackViewState.isTrackCollapsed && e.y < root.headerHeight) {
                            const press = clipsModel.pressHeaderWithoutClipItem(e.x, root.isDataSelected)
                            if (press.key !== undefined) {
                                if (press.selected) {
                                    root.itemSelectedRequested()
                                }
                                root.setHoveredItemKey(press.key)
                                root.itemHeaderHoveredChanged(true)
                            }
                        }
                        e.accepted = root.isNearSample || root.isBrush || root.altPressed
                    }

                    onDoubleClicked: function (e) {
                        e.accepted = root.isNearSample || root.isBrush || root.altPressed
                    }

                    onPressAndHold: function (e) {
                        if (root.isNearSample || root.altPressed) {
                            if (root.ctrlPressed) {
                                root.isIsolationMode = true
                            } else if (!root.altPressed) {
                                clipsContainer.multiSampleEdit = true
                            }

                            clipsContainer.mapToAllClips(e, function (clipItem, mouseEvent) {
                                clipItem.mousePressAndHold(mouseEvent.x, mouseEvent.y)
                                clipItem.setLastSample(mouseEvent.x, mouseEvent.y)

                                if (root.ctrlPressed) {
                                    clipItem.isIsolationMode = true
                                } else if (!root.altPressed) {
                                    clipItem.multiSampleEdit = true
                                }
                                clipItem.currentChannel = clipsContainer.currentChannel
                            })

                            clipsContainerMouseArea.hoverEnabled = true
                            e.accepted = false
                        }
                    }

                    onReleased: function (e) {
                        clipsContainer.multiSampleEdit = false
                        root.isIsolationMode = false

                        clipsContainer.mapToAllClips(e, function (clipItem, mouseEvent) {
                            clipItem.multiSampleEdit = false
                            root.isIsolationMode = false
                            clipItem.mouseReleased(mouseEvent.x, mouseEvent.y)
                        })
                    }

                    onPositionChanged: function (e) {
                        if (root.isNearSample || root.isBrush) {
                            clipsContainer.mapToAllClips(e, function (clipItem, mouseEvent) {
                                clipItem.mousePositionChanged(mouseEvent.x, mouseEvent.y)
                                clipItem.setLastSample(mouseEvent.x, mouseEvent.y)
                            })
                        }

                        if (root.lightViewPossible) {
                            clipsModel.requestDelegateAt(e.x)
                        }

                        // Show the snap guideline while hovering the empty track body
                        // (the area between/around clips that no ClipItem covers).
                        let time = root.context.findGuideline(root.context.positionToTime(e.x, true))
                        root.updateItemGuideline(time)
                    }

                    Connections {
                        target: root.context

                        function onFrameTimeChanged() {
                            if (clipsContainerMouseArea.containsMouse && !root.moveActive && !root.selectionInProgress) {
                                if (root.lightViewPossible) {
                                    clipsModel.requestDelegateAt(clipsContainerMouseArea.mouseX)
                                }

                                let time = root.context.findGuideline(root.context.positionToTime(clipsContainerMouseArea.mouseX, true))
                                root.updateItemGuideline(time)
                            }
                        }
                    }

                    onContainsMouseChanged: function () {
                        if (root.isNearSample || root.isBrush) {
                            clipsContainer.mapToAllClips({
                                x: mouseX,
                                y: mouseY
                            }, function (clipItem, mouseEvent) {
                                clipItem.setContainsMouse(containsMouse)
                            })
                        }

                        if (!containsMouse) {
                            clipsModel.releaseHoverDelegates()
                        }

                        if (!containsMouse && !root.moveActive) {
                            clearGuidelineTimer.restart()
                        } else {
                            clearGuidelineTimer.stop()
                        }
                    }
                }

                Repeater {
                    id: repeator

                    model: clipsModel

                    delegate: Loader {
                        id: loader

                        property var itemData: model.item
                        property int index: model.index

                        height: parent.height
                        width: Math.max(3, itemData.width)
                        x: itemData.x

                        //! NOTE: The scene graph doesn't skip items outside the window: clips
                        //! outside the view are hidden, so that each frame only syncs and draws
                        //! the visible ones. A focused clip stays visible to keep its focus.
                        visible: !itemData.dragged && (inView || itemData.focused)
                        enabled: !itemData.dragged && !itemData.isDragGhost

                        readonly property bool inView: itemData.inView

                        //! NOTE: Only the clips interacted with get a full ClipItem, the others a light view
                        readonly property bool fullViewWanted: !root.lightViewPossible || itemData.delegateRequested || itemData.needsFullView || itemData.selected || itemData.focused || itemData.dragged || itemData.isDragGhost || itemData.titleEditRequested || itemData.movesWithSelection || (clipsModel.keyboardNavigation && inView && (itemData.navigationEntry || (Boolean(root.navigationPanel) && root.navigationPanel.active)))

                        //! NOTE: Not switched while the view is being loaded. A ClipItem destroyed half created
                        //! crashes: what is in it then looks for its context, which is gone by that time.
                        property bool fullView: fullViewWanted

                        function updateFullView() {
                            if (status !== Loader.Loading) {
                                fullView = fullViewWanted
                            }
                        }

                        onFullViewWantedChanged: updateFullView()
                        onStatusChanged: Qt.callLater(updateFullView)
                        Component.onCompleted: {
                            fullView = fullViewWanted
                            itemData.fullViewShown = fullViewShown
                        }

                        //! NOTE: Light views that stay outside the view and its buffer are unloaded; full ClipItems are kept
                        active: itemData.loaded || fullView
                        asynchronous: !inView
                        sourceComponent: fullView ? clipComp : clipLightComp

                        readonly property bool fullViewShown: fullView && status === Loader.Ready
                        onFullViewShownChanged: {
                            itemData.fullViewShown = fullViewShown
                        }

                        z: clipsContainer.isFullClipItem(item) && item.raised ? 1 : 0

                        property bool hadFullClipItem: false
                        property bool itemHeaderHovered: false
                        onItemChanged: {
                            const wasFull = hadFullClipItem
                            hadFullClipItem = clipsContainer.isFullClipItem(item)
                            if (!wasFull && hadFullClipItem) {
                                //! NOTE Created for the mouse being over the clip
                                if (itemData.delegateRequested) {
                                    item.assumeHovered()
                                }
                            }
                            if (wasFull && !hadFullClipItem) {
                                clipsContainer.refreshClipStates(itemHeaderHovered)
                                itemHeaderHovered = false
                            }
                        }

                        Component {
                            id: clipLightComp

                            ClipItemLight {
                                id: lightItem

                                context: root.context
                                clipKey: loader.itemData.key
                                clipTime: loader.itemData.time
                                title: loader.itemData.title
                                clipColor: loader.itemData.color
                                clipSelectedColor: loader.itemData.selectedColor
                                clipTimeSelectionColor: clipsModel.timeSelectionColor(loader.itemData.color)
                                currentClipStyle: clipsModel.clipStyle
                                headerHeight: root.headerHeight
                                collapsed: root.trackViewState.isTrackCollapsed
                                isAudible: root.isTrackAudible
                                isDataSelected: root.isDataSelected
                                showChannelSplitter: clipsModel.isStereo
                                channelHeightRatio: root.trackViewState.channelHeightRatio
                                isLinear: root.trackViewState.isLinear
                                dbRange: root.dbRange
                                displayBounds: root.trackViewState.displayBounds
                                selectionStart: loader.itemData.selectionStart
                                selectionWidth: loader.itemData.selectionWidth
                                leftVisibleMargin: loader.itemData.leftVisibleMargin
                                pitch: loader.itemData.pitch
                                isPitchModified: loader.itemData.isPitchModified
                                speedPercentage: loader.itemData.speedPercentage
                                isSpeedModified: loader.itemData.isSpeedModified

                                Connections {
                                    target: loader.itemData
                                    function onContentChanged() {
                                        lightItem.updateView()
                                    }
                                }
                            }
                        }

                        Component {
                            id: clipSmallComp

                            ClipItemSmall {
                                property var itemData: loader.itemData
                                property int index: loader.index

                                clipColor: itemData.color
                                clipSelectedColor: itemData.selectedColor
                                collapsed: root.trackViewState.isTrackCollapsed
                            }
                        }

                        Component {
                            id: clipComp

                            ClipItem {
                                id: item

                                property var itemData: loader.itemData
                                property int index: loader.index

                                readonly property bool titleEditRequested: Boolean(itemData) && itemData.titleEditRequested

                                function startRequestedTitleEdit() {
                                    if (!Boolean(itemData)) {
                                        return
                                    }

                                    item.editTitle()
                                    clipsModel.titleEditRequestHandled(itemData.key)
                                }

                                onTitleEditRequestedChanged: {
                                    if (titleEditRequested) {
                                        Qt.callLater(startRequestedTitleEdit)
                                    }
                                }

                                Component.onCompleted: {
                                    if (titleEditRequested) {
                                        Qt.callLater(startRequestedTitleEdit)
                                    }
                                }

                                context: root.context
                                canvas: root.canvas

                                title: itemData.title
                                clipColor: itemData.color
                                clipSelectedColor: itemData.selectedColor
                                clipTimeSelectionColor: clipsModel.timeSelectionColor(itemData.color)
                                isGrouped: itemData.isGrouped
                                isDragGhost: itemData.isDragGhost
                                clipKey: itemData.key
                                clipTime: itemData.time
                                pitch: itemData.pitch
                                isPitchModified: itemData.isPitchModified
                                fadeInDuration: itemData.fadeInDuration
                                fadeOutDuration: itemData.fadeOutDuration
                                fadeInType: itemData.fadeInType
                                fadeOutType: itemData.fadeOutType

                                currentClipStyle: clipsModel.clipStyle
                                headerHeight: root.headerHeight

                                speedPercentage: itemData.speedPercentage
                                isSpeedModified: itemData.isSpeedModified
                                clipSelected: itemData.selected
                                clipMovesWithSelection: itemData.movesWithSelection
                                isMultiSelectionActive: root.isMultiSelectionActive
                                isDataSelected: root.isDataSelected
                                clipFocused: itemData.focused
                                moveActive: root.moveActive
                                isAudible: root.isTrackAudible
                                dbRange: root.dbRange
                                isLinear: root.trackViewState.isLinear
                                displayBounds: root.trackViewState.displayBounds
                                isAutomationEnabled: root.isAutomationEnabled
                                isPlaying: playbackState.isPlaying
                                isWaveformViewVisible: root.isWaveformViewVisible
                                isSpectrogramViewVisible: root.isSpectrogramViewVisible
                                multiSampleEdit: clipsContainer.multiSampleEdit
                                altPressed: root.altPressed
                                selectionInProgress: root.selectionInProgress
                                selectionEditInProgress: root.selectionEditInProgress
                                verticalSelectionEditInProgress: root.verticalSelectionEditInProgress
                                asymmetricStereoHeightsPossible: clipsModel.asymmetricStereoHeightsPossible

                                selectionStart: itemData.selectionStart
                                selectionWidth: itemData.selectionWidth

                                selectionStartFrequency: root.selectionStartFrequency
                                selectionEndFrequency: root.selectionEndFrequency
                                pressedSpectrogram: root.pressedSpectrogram
                                spectralSelectionEnabled: root.spectralSelectionEnabled
                                splitToolActive: root.splitToolActive

                                leftVisibleMargin: itemData.leftVisibleMargin
                                rightVisibleMargin: itemData.rightVisibleMargin
                                collapsed: root.trackViewState.isTrackCollapsed
                                channelHeightRatio: root.trackViewState.channelHeightRatio
                                showChannelSplitter: clipsModel.isStereo

                                interactive: root.lightViewPossible || loader.inView || itemData.focused || itemData.selected

                                onInUseChanged: {
                                    if (inUse) {
                                        clipsModel.holdDelegate(itemData.key)
                                    } else {
                                        clipsModel.releaseDelegate(itemData.key)
                                    }
                                }

                                navigationName: Boolean(itemData) ? itemData.key.itemId() : ""
                                navigationPanel: root.navigationPanel
                                navigationColumn: itemData ? Math.floor(itemData.x) : 0
                                onNavigationActiveChanged: {
                                    if (navigation && navigation.highlight) {
                                        root.context.animatedInsureVisible(itemData.time.startTime)
                                        root.ensureVerticallyVisible()
                                    }
                                }

                                distanceToLeftNeighbor: itemData.distanceToLeftNeighbor
                                distanceToRightNeighbor: itemData.distanceToRightNeighbor

                                onIsNearSampleChanged: function () {
                                    root.isNearSample = clipsContainer.checkIfAnyClip(function (clipItem) {
                                        if (clipItem.isNearSample) {
                                            clipsContainer.currentChannel = clipItem.currentChannel
                                        }
                                        return clipItem && clipItem.isNearSample
                                    })
                                }

                                onHoverChanged: function () {
                                    root.hover = clipsContainer.checkIfAnyClip(function (clipItem) {
                                        return clipItem && clipItem.hover
                                    })
                                }

                                onIsBrushChanged: function () {
                                    root.isBrush = clipsContainer.checkIfAnyClip(function (clipItem) {
                                        return clipItem && clipItem.isBrush
                                    })
                                }

                                onLeftTrimContainsMouseChanged: function () {
                                    root.leftTrimContainsMouse = clipsContainer.checkIfAnyClip(function (clipItem) {
                                        return clipItem && clipItem.leftTrimContainsMouse
                                    })
                                }

                                onRightTrimContainsMouseChanged: function () {
                                    root.rightTrimContainsMouse = clipsContainer.checkIfAnyClip(function (clipItem) {
                                        return clipItem && clipItem.rightTrimContainsMouse
                                    })
                                }

                                onLeftTrimPressedButtonsChanged: function () {
                                    root.leftTrimPressedButtons = clipsContainer.checkIfAnyClip(function (clipItem) {
                                        return clipItem && clipItem.leftTrimPressedButtons
                                    })
                                }

                                onRightTrimPressedButtonsChanged: function () {
                                    root.rightTrimPressedButtons = clipsContainer.checkIfAnyClip(function (clipItem) {
                                        return clipItem && clipItem.rightTrimPressedButtons
                                    })
                                }

                                onHeaderHoveredChanged: function () {
                                    //! NOTE The mouse can come to be over the header without moving, when the clip
                                    //! is created under it, so the hovered clip isn't only told on mouse moves
                                    loader.itemHeaderHovered = headerHovered
                                    if (headerHovered) {
                                        root.setHoveredItemKey(itemData.key)
                                    }
                                    root.itemHeaderHoveredChanged(headerHovered)
                                }

                                onClipStartEditRequested: function () {
                                    clipsModel.startEditItem(itemData.key)
                                }

                                onClipEndEditRequested: function () {
                                    clipsModel.endEditItem(itemData.key)

                                    root.clearItemGuideline()
                                }

                                onAutomationPointDragged: {
                                    root.setHoveredItemKey(itemData.key)
                                    clipsModel.setFocusedItem(itemData.key)
                                }

                                onClipLeftTrimRequested: function (completed, action) {
                                    clipsModel.trimLeftClip(itemData.key, completed, action)

                                    handleClipGuideline(itemData.key, Direction.Left, completed)
                                }

                                onClipRightTrimRequested: function (completed, action) {
                                    clipsModel.trimRightClip(itemData.key, completed, action)

                                    handleClipGuideline(itemData.key, Direction.Right, completed)
                                }

                                onClipLeftStretchRequested: function (completed, action) {
                                    clipsModel.stretchLeftClip(itemData.key, completed, action)

                                    handleClipGuideline(itemData.key, Direction.Left, completed)
                                }

                                onClipRightStretchRequested: function (completed, action) {
                                    clipsModel.stretchRightClip(itemData.key, completed, action)

                                    handleClipGuideline(itemData.key, Direction.Right, completed)
                                }

                                onStartAutoScroll: {
                                    root.context.startAutoScroll(root.context.mousePositionTime())
                                }

                                onStopAutoScroll: {
                                    root.context.stopAutoScroll()
                                }

                                onClipItemMousePositionChanged: function (xWithinClip, yWithinClip) {
                                    var yWithinTrack = yWithinClip
                                    var xWithinTrack = xWithinClip + itemData.x

                                    trackItemMousePositionChanged(xWithinTrack, yWithinTrack, itemData.key)

                                    // While a clip is being moved, a trim/stretch handle is held, or a fade is dragged, the
                                    // guideline follows the dragged clip edge or fade end (driven by handleClipGuideline
                                    // and handleFadeGuideline), not the cursor — so only snap the guideline to the cursor
                                    // when no such edit is in progress.
                                    const editInProgress = root.moveActive || root.leftTrimPressedButtons || root.rightTrimPressedButtons || root.fadeEditActive
                                    if (!editInProgress) {
                                        let time = root.context.findGuideline(root.context.positionToTime(xWithinTrack, true))
                                        root.updateItemGuideline(time)
                                    }
                                }

                                onRequestSelected: {
                                    clipsModel.selectClip(itemData.key)
                                    root.itemSelectedRequested()
                                }

                                onRequestSelectionReset: {
                                    clipsModel.resetSelectedClips()
                                    root.selectionResetRequested()
                                }

                                onTitleEditStarted: {
                                    clipsModel.selectClip(itemData.key)
                                }

                                onTitleEditAccepted: function (newTitle) {
                                    root.changeClipTitle(itemData.key, newTitle)
                                }

                                onTitleEditCanceled: {
                                    clipsModel.resetSelectedClips()
                                }

                                onSplitterPositionChangeRequested: function (position) {
                                    clipsContainer.updateChannelHeightRatio(position)
                                    clipsContainer.resetTargetHeightRatio()
                                }

                                onFadeEditStarted: function (side) {
                                    clipsModel.startClipFadeEdit(itemData.key, side)
                                    root.fadeEditActive = true
                                    root.clearItemGuideline()
                                }

                                onFadeDurationChangeRequested: function (duration, completed) {
                                    clipsModel.changeClipFade(itemData.key, duration, completed)
                                    root.handleFadeGuideline(itemData.key, completed)
                                }

                                onFadeEditCanceled: {
                                    clipsModel.cancelClipFadeEdit()
                                    root.handleFadeGuideline(itemData.key, true)
                                }

                                onFadeInTypeChangeRequested: function (type) {
                                    clipsModel.changeClipFadeInType(itemData.key, type)
                                }

                                onFadeOutTypeChangeRequested: function (type) {
                                    clipsModel.changeClipFadeOutType(itemData.key, type)
                                }

                                onFadeInLengthEditRequested: {
                                    Qt.callLater(clipsModel.openClipFadeInLengthEdit, itemData.key)
                                }

                                onFadeOutLengthEditRequested: {
                                    Qt.callLater(clipsModel.openClipFadeOutLengthEdit, itemData.key)
                                }

                                onFadeInRemoveRequested: {
                                    clipsModel.removeClipFadeIn(itemData.key)
                                }

                                onFadeOutRemoveRequested: {
                                    clipsModel.removeClipFadeOut(itemData.key)
                                }

                                onPitchChangeRequested: {
                                    Qt.callLater(clipsModel.openClipPitchEdit, itemData.key)
                                }

                                onPitchResetRequested: {
                                    Qt.callLater(clipsModel.resetClipPitch, itemData.key)
                                }

                                onSpeedChangeRequested: {
                                    Qt.callLater(clipsModel.openClipSpeedEdit, itemData.key)
                                }

                                onSpeedResetRequested: {
                                    Qt.callLater(clipsModel.resetClipSpeed, itemData.key)
                                }

                                Connections {
                                    target: itemData
                                    function onContentChanged() {
                                        updateViews()
                                    }
                                }

                                Connections {
                                    target: clipsModel
                                    function onItemContextMenuOpenRequested(key) {
                                        if (key === item.itemData.key) {
                                            item.openContextMenu()
                                        }
                                    }
                                    function onItemDragCancelled(key) {
                                        if (key === item.itemData.key) {
                                            item.cancelDrag()
                                        }
                                    }
                                }

                                Connections {
                                    target: root.container
                                    function onItemContextMenuRequested(itemKey, x, y, modifiers) {
                                        if (itemKey === item.itemData.key) {
                                            const pos = item.mapFromItem(root.canvas, x, y)
                                            item.openContextMenuAt(pos.x, pos.y, modifiers)
                                        }
                                    }
                                }
                            }
                        }
                    }
                }

                ClipPreview {
                    id: previewClip

                    height: parent.height

                    visible: false
                    clipColor: root.trackColor

                    currentClipStyle: clipsModel.clipStyle

                    Connections {
                        target: root

                        function onMovePreviewClip(x, width, title) {
                            if (!previewClip.visible) {
                                previewClip.visible = true
                            }

                            previewClip.x = x

                            if (previewClip.desiredWidth != width) {
                                previewClip.desiredWidth = width
                            }

                            if (previewClip.title != title) {
                                previewClip.title = title
                            }
                        }

                        function onClearPreviewClip() {
                            if (previewClip.visible) {
                                previewClip.visible = false
                            }
                        }
                    }
                }
            }

            // this one is transparent, it's on top of the clips
            // to have extend/reduce selection area handles
            ItemsSelection {
                id: clipsSelection

                visible: root.selectionStartFrequency === root.selectionEndFrequency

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

            TrackSpectralSelectionContainer {
                id: spectralSelectionContainer

                visible: root.isSpectrogramViewVisible
                enabled: !root.splitToolActive

                y: root.headerHeight + (root.isWaveformViewVisible ? prv.viewHeight : 0)
                height: prv.viewHeight
                anchors.left: parent.left
                anchors.right: parent.right
                z: 1

                clip: true

                canvas: root.canvas
                trackId: root.trackId
                trackTitle: root.trackTitle
                sampleRate: root.sampleRate
                selectionInProgress: root.selectionInProgress
                selectionStartPosition: root.context.selectionStartPosition
                selectionEndPosition: root.context.selectionEndPosition
                selectionStartFrequency: root.selectionStartFrequency
                selectionEndFrequency: root.selectionEndFrequency
                selectionStartTime: root.context.selectionStartTime
                selectionEndTime: root.context.selectionEndTime
                channelHeightRatio: channelSplitter.channelHeightRatio
                isStereo: clipsModel.isStereo
                selectionController: root.selectionController

                onSelectionHorizontalResize: function (x1, x2, completed) {
                    root.selectionResize(x1, x2, completed)
                }

                onVerticalDragActiveChanged: {
                    root.verticalSelectionEditInProgress = verticalDragActive
                }

                onMousePositionChanged: function (x, y) {
                    let position = mapToItem(root, Qt.point(x, y))
                    root.trackMousePositionChanged(position.x, position.y)
                }
            }

            //! clip
            ChannelSplitter {
                id: channelSplitter

                anchors.fill: parent
                anchors.topMargin: root.trackViewState.isTrackCollapsed ? 1 : 21
                anchors.bottomMargin: 3

                channelHeightRatio: prv.isMultiView ? 0.5 : root.trackViewState.channelHeightRatio
                color: ui.theme.extra["white_color"]
                opacity: 0.05
                visible: clipsModel.isStereo

                onPositionChangeRequested: function (position) {
                    clipsContainer.updateChannelHeightRatio(position)
                    clipsContainer.resetTargetHeightRatio()
                }
            }
        }
    }

    Connections {
        target: root.container

        function onItemReleaseRequested(itemKey) {
            clipsModel.handleClipRelease(itemKey)
        }

        function onCancelItemDragEditRequested(itemKey) {
            if (clipsModel.cancelItemDragEdit(itemKey)) {
                root.itemDragEditCanceled()
            }
        }

        function onStartAutoScroll() {
            root.context.startAutoScroll(root.context.mousePositionTime())
        }

        function onStopAutoScroll() {
            root.context.stopAutoScroll()
        }
    }

    function handleFadeGuideline(clipKey, completed) {
        if (completed) {
            root.fadeEditActive = false
            root.clearItemGuideline()
        } else {
            updateItemGuideline(clipsModel.findFadeGuideline(clipKey))
        }
    }

    function handleClipGuideline(clipKey, direction, completed) {
        if (clipsModel.containsItem(clipKey)) {
            if (completed) {
                root.clearItemGuideline()
            } else {
                let time = clipsModel.findGuideline(clipKey, direction)
                updateItemGuideline(time)
            }
        }
    }
}
