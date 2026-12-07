import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents
import Muse.GraphicalEffects

import Audacity.ProjectScene
import Audacity.Playback
import Audacity.Spectrogram
import Audacity.UiComponents
import Audacity.Automation

Rectangle {
    id: root

    property alias context: waveView.context
    property alias clipKey: waveView.clipKey
    property alias clipTime: waveView.clipTime
    property alias title: titleLabel.text
    required property bool isAutomationEnabled
    required property bool isWaveformViewVisible
    required property bool isSpectrogramViewVisible
    property int pitch: 0
    property bool isPitchModified: false
    property int speedPercentage: 0
    property bool isSpeedModified: false
    property bool showChannelSplitter: false
    property alias channelHeightRatio: waveChannelSplitter.channelHeightRatio
    property var canvas: null
    required property int headerHeight
    property color clipColor: ui.theme.extra["clip_color_1"]
    property color clipSelectedColor: ui.theme.extra["clip_selected_color_1"]
    property color clipTimeSelectionColor: "transparent"
    property color normalHeaderColor: root.currentClipStyle == ClipStyle.COLORFUL ? root.clipColor : root.classicHeaderColor
    property color selectedHeaderColor: root.currentClipStyle == ClipStyle.COLORFUL ? ui.blendColors(ui.theme.extra["white_color"], root.clipColor, 0.3) : classicHeaderColor
    property color normalHeaderHoveredColor: root.currentClipStyle == ClipStyle.COLORFUL ? ui.blendColors(ui.theme.extra["white_color"], root.clipColor, 0.8) : classicHeaderHoveredColor
    property color selectedHeaderHoveredColor: root.currentClipStyle == ClipStyle.COLORFUL ? ui.blendColors(ui.theme.extra["white_color"], root.clipColor, 0.2) : classicHeaderHoveredColor
    readonly property color classicHeaderColor: ui.theme.extra["classic_clip_header_color"]
    readonly property color classicHeaderHoveredColor: ui.theme.extra["classic_clip_header_hover_color"]
    property int currentClipStyle: ClipStyle.COLORFUL
    property bool isGrouped: false
    property bool isDragGhost: false
    property bool clipSelected: false
    property bool clipMovesWithSelection: false
    property bool clipFocused: false
    property bool isDataSelected: false
    property bool isMultiSelectionActive: false
    property bool multiClipsSelected: root.isMultiSelectionActive && root.clipSelected
    property bool moveActive: false
    property bool isAudible: true
    property bool isLinear: false
    property real dbRange: -60.0
    property var displayBounds: ({
            "min": -1.0,
            "max": 1.0
        })
    property real selectionStart: 0
    property real selectionWidth: 0
    required property bool selectionInProgress
    required property bool selectionEditInProgress
    required property bool verticalSelectionEditInProgress
    property bool enableCursorInteraction: !selectionInProgress && !selectionEditInProgress && !verticalSelectionEditInProgress && !isBrush
    property bool isContrastFocusBorderEnabled: false

    required property real selectionStartFrequency
    required property real selectionEndFrequency
    required property bool spectralSelectionEnabled
    required property var pressedSpectrogram
    required property bool splitToolActive

    property real fadeInDuration: 0
    property real fadeOutDuration: 0
    required property int fadeInType
    required property int fadeOutType

    property real distanceToLeftNeighbor: -1
    property real distanceToRightNeighbor: -1

    property real leftVisibleMargin: 0
    property real rightVisibleMargin: 0

    property bool collapsed: false

    property bool multiSampleEdit: false

    property bool asymmetricStereoHeightsPossible: false

    signal clipStartEditRequested
    signal clipEndEditRequested
    signal cancelClipDragEditRequested
    signal automationPointDragged

    signal clipLeftTrimRequested(bool completed, int action)
    signal clipRightTrimRequested(bool completed, int action)
    signal clipLeftStretchRequested(bool completed, int action)
    signal clipRightStretchRequested(bool completed, int action)

    signal fadeEditStarted(int side)
    signal fadeDurationChangeRequested(real duration, bool completed)
    signal fadeEditCanceled
    signal fadeInTypeChangeRequested(int type)
    signal fadeOutTypeChangeRequested(int type)
    signal fadeInLengthEditRequested
    signal fadeOutLengthEditRequested
    signal fadeInRemoveRequested
    signal fadeOutRemoveRequested

    signal requestSelected
    signal requestSelectionReset
    signal splitterPositionChangeRequested(int position)

    signal pitchChangeRequested
    signal pitchResetRequested

    signal speedChangeRequested
    signal speedResetRequested

    signal titleEditStarted
    signal titleEditAccepted(var newTitle)
    signal titleEditCanceled

    signal startAutoScroll
    signal stopAutoScroll

    // mouse position event is not propagated on overlapping mouse areas
    // so we are handling it manually
    signal clipItemMousePositionChanged(real x, real y)

    property string navigationName: ""
    property NavigationPanel navigationPanel: null
    property int navigationColumn: 0
    readonly property NavigationControl navigation: prv.navigation
    signal navigationActiveChanged(bool active)

    //! While false, e.g. for a clip far outside the view, the parts only needed to interact
    //! with the clip, e.g. its navigation and handles, are not created: each navigation control
    //! registers for accessibility, and every one alive makes creating and destroying others slower.
    //! A clip creates them once it stayed interactive for a moment, as resizing the view, e.g. when
    //! switching workspaces, or scrolling moves many clips through the view only briefly, and
    //! releases them once it stayed not interactive for a while.
    property bool interactive: true
    readonly property bool interactivePartsCreated: prv.interactivePartsCreated
    //! One playback state is shared by the clips of a track
    property bool isPlaying: false
    //! Hovered, or being edited or navigated to
    readonly property bool inUse: prv.isInUse()

    onIsAutomationEnabledChanged: prv.initGainModelIfNeeded()

    onInteractiveChanged: {
        if (interactive) {
            releaseInteractivePartsTimer.stop()
            if (!prv.interactivePartsCreated) {
                interactivePartsTimer.restart()
            }
        } else {
            interactivePartsTimer.stop()
            if (prv.interactivePartsCreated) {
                releaseInteractivePartsTimer.restart()
            }
        }
    }

    onContainsMouseChanged: {
        if (containsMouse) {
            prv.createInteractivePartsIfNeeded(true)
        }
    }

    Timer {
        id: interactivePartsTimer
        interval: 300
        onTriggered: prv.createInteractivePartsIfNeeded()
    }

    Timer {
        id: releaseInteractivePartsTimer
        interval: 2000
        onTriggered: prv.releaseInteractivePartsIfIdle()
    }

    //! NOTE Where the view of the track draws a clip without a border, its ClipItem has none either
    property bool narrow: false

    //! NOTE A translucent clip fades part by part, as the view of the track draws it: a fill below the parts would show through
    readonly property bool translucent: opacity < 1

    radius: narrow ? 0 : 4
    color: translucent ? "transparent" : clipSelected ? clipSelectedColor : clipColor
    border.color: ui.theme.extra["black_color"]
    border.width: narrow || translucent ? 0 : 1
    opacity: root.moveActive && (clipSelected || clipMovesWithSelection) ? 0.5 : isAudible ? 1.0 : 0.45

    //! Whether the clip, with its handles, focus border and cursor, shows on top of the clips nearby.
    //! Told from what the clip is in, not set when that changes: the clip can be created already selected,
    //! and one change must not take back what another one still asks for.
    readonly property bool raised: clipSelected || (moveActive && clipMovesWithSelection) || (Boolean(navigation) && navigation.active) || leftTrimStretchEdgeHover.containsMouse || leftTrimStretchEdgeHover.pressedButtons !== 0 || rightTrimStretchEdgeHover.containsMouse || rightTrimStretchEdgeHover.pressedButtons !== 0

    property int borderWidth: 1
    property bool hover: clipHoverHandler.hovered || root.containsMouse || root.headerHovered || prv.assumedHover
    property bool headerHovered: false
    property var lastSample: undefined
    property bool altPressed: false
    property bool isBrush: waveView.isStemPlot && root.altPressed
    property bool isIsolationMode: false
    property bool containsMouse: false
    property bool automationMouseHoverLetThrough: false
    property alias isNearSample: waveView.isNearSample
    property alias currentChannel: waveView.currentChannel
    property bool leftTrimContainsMouse: false
    property bool rightTrimContainsMouse: false
    property alias leftTrimPressedButtons: leftTrimStretchEdgeHover.pressedButtons
    property alias rightTrimPressedButtons: rightTrimStretchEdgeHover.pressedButtons
    property bool enableFocusBorder: (root.navigation ? root.navigation.highlight : false) || root.clipSelected
    property bool enableDefaultBorder: !isContrastFocusBorderEnabled && enableFocusBorder
    property bool enableContrastBorder: isContrastFocusBorderEnabled && enableFocusBorder

    ClipGainModel {
        id: clipGainModel

        clipKey: root.clipKey
    }

    // for navigating between clips
    Component {
        id: clipNavigationControlComp

        NavigationControl {
            name: root.navigationName
            panel: root.navigationPanel
            column: root.navigationColumn
            enabled: root.enabled && root.visible

            accessible.role: MUAccessible.Button
            accessible.name: qsTrc("projectscene", "Clip: %1").arg(root.title)

            onActiveChanged: function (active) {
                if (active) {
                    root.forceActiveFocus()
                }
                root.navigationActiveChanged(active)
            }

            onTriggered: {
                root.clipNavigationPanel.requestActive()
            }
        }
    }

    Rectangle {
        id: borderRect

        anchors.fill: parent
        color: "transparent"
        border.width: root.enableContrastBorder ? 2 : 1
        border.color: ui.theme.extra["black_color"]
        radius: root.enableContrastBorder ? 0 : 4
        z: root.raised ? 2 : 1
        visible: !root.narrow
    }

    NavigationFocusBorder {
        id: focusBorder

        navigationCtrl: root.navigation

        border.color: ui.theme.fontPrimaryColor
        border.width: 2
        radius: 4

        visible: root.enableDefaultBorder
    }

    NavigationFocusBorder {
        id: contrastFocusBorder

        navigationCtrl: root.navigation

        border.color: ui.theme.extra["white_color"]
        border.width: 2
        radius: 4

        visible: root.enableContrastBorder
    }

    QtObject {
        id: prv

        readonly property int doubleClickInterval: 400
        readonly property int doubleClickMaxDistance: 5

        property bool assumedHover: false
        property bool singleMenuLoaded: false
        property bool multiMenuLoaded: false

        property bool interactivePartsCreated: false
        property bool gainModelInitialized: false

        function initGainModelIfNeeded() {
            if (gainModelInitialized || !root.isAutomationEnabled) {
                return
            }
            gainModelInitialized = true
            clipGainModel.init()
        }
        property NavigationControl navigation: null

        readonly property int handlesY: !root.collapsed ? header.height + 1 : 0
        readonly property var handles: clipHandlesLoader.item
        readonly property int handleHeight: handles ? handles.handleHeight : 0
        readonly property bool handleEditActive: Boolean(handles) && (handles.leftTrimActive || handles.rightTrimActive || handles.leftStretchActive || handles.rightStretchActive)

        function createInteractivePartsIfNeeded(force) {
            if (interactivePartsCreated || !(root.interactive || force)) {
                return
            }
            interactivePartsCreated = true
            navigation = clipNavigationControlComp.createObject(root)
            root.clipNavigationPanel = clipNavigationPanelComp.createObject(root)
        }

        function releaseInteractivePartsIfIdle() {
            if (!interactivePartsCreated || root.interactive || isInUse()) {
                return
            }
            interactivePartsCreated = false
            const panel = root.clipNavigationPanel
            const control = navigation
            root.clipNavigationPanel = null
            navigation = null
            panel.destroy()
            control.destroy()
        }

        function isInUse() {
            return root.hover || root.clipSelected || handleEditActive || menuBtn.isMenuOpened || editLoader.isEditState || (navigation && navigation.active) || (root.clipNavigationPanel && root.clipNavigationPanel.active)
        }

        function requestNavigationActive() {
            createInteractivePartsIfNeeded(true)
            navigation.requestActive()
        }

        function ensureSingleMenuLoaded() {
            if (!singleMenuLoaded) {
                singleClipContextMenuModel.load()
                singleMenuLoaded = true
            }
        }

        function ensureMultiMenuLoaded() {
            if (!multiMenuLoaded) {
                multiClipContextMenuModel.load()
                multiMenuLoaded = true
            }
        }
    }

    // panel for navigating within the clip's items
    property NavigationPanel clipNavigationPanel: null

    Component {
        id: clipNavigationPanelComp

        NavigationPanel {
            name: "ClipNavigationPanel"
            enabled: root.navigation ? root.navigation.active : false
            direction: NavigationPanel.Horizontal
            section: root.navigationPanel ? root.navigationPanel.section : null
            onActiveChanged: function (active) {
                if (active) {
                    root.forceActiveFocus()
                }
            }

            onNavigationEvent: function (event) {
                if (event.type === NavigationEvent.Escape && !prv.handleEditActive) {
                    root.navigation.requestActive()
                }
            }
        }
    }

    onAsymmetricStereoHeightsPossibleChanged: {
        if (!asymmetricStereoHeightsPossible) {
            root.ratioChanged(showChannelSplitter ? 0.5 : 1)
        }
    }

    function editTitle() {
        editLoader.edit(titleLabel.text)
    }

    function acceptEditTitle(newTitle) {
        Qt.callLater(root.titleEditAccepted, newTitle)
    }

    function openContextMenu() {
        prv.requestNavigationActive()

        if (root.multiClipsSelected || root.isGrouped) {
            prv.ensureMultiMenuLoaded()
        } else {
            prv.ensureSingleMenuLoaded()
        }
        menuBtn.toggleMenu(menuBtn)
    }

    function openContextMenuAt(x, y, modifiers) {
        if (!root.enableCursorInteraction) {
            return
        }

        // Activate the control before it is set as parent-control of the context menu, so that the active control is set this clip.
        prv.requestNavigationActive()

        if (root.multiClipsSelected) {
            prv.ensureMultiMenuLoaded()
            if (modifiers & (Qt.ShiftModifier | Qt.ControlModifier)) {
                if (!root.clipSelected) {
                    root.requestSelectionReset()
                }
                root.requestSelected()
            }
            multiClipContextMenuLoader.show(Qt.point(x, y), multiClipContextMenuModel.items)
        } else if (root.isGrouped) {
            prv.ensureMultiMenuLoaded()
            if (!root.clipSelected) {
                root.requestSelectionReset()
            }
            root.requestSelected()
            multiClipContextMenuLoader.show(Qt.point(x, y), multiClipContextMenuModel.items)
        } else {
            prv.ensureSingleMenuLoaded()
            singleClipContextMenuLoader.show(Qt.point(x, y), singleClipContextMenuModel.items)
            root.requestSelected()
        }
    }

    function mousePositionChanged(x, y) {
        clipItemMousePositionChanged(x, y)
        waveView.onWaveViewPositionChanged(x, y - header.height)
    }

    function mousePressAndHold(x, y) {
        root.altPressed ? waveView.smoothLastClickPos(x, y - header.height) : waveView.setLastClickPos(x, y - header.height, x, y - header.height)
        waveView.scheduleRepaint()
    }

    function mouseReleased() {
        waveView.isNearSample = false
        waveView.onWaveViewPositionChanged(lastSample.x, lastSample.y)
    }

    function getSpectrogramHit(y /* relative to tracks canvas */) {
        return spectrogramViewLoader.item ? spectrogramViewLoader.item.getSpectrogramHit(y) : null
    }

    function setLastSample(x, y) {
        lastSample = {
            x: x,
            y: y - header.height
        }
    }

    function setContainsMouse(containsMouse) {
        if (!root.enableCursorInteraction) {
            return
        }

        root.containsMouse = containsMouse || root.automationMouseHoverLetThrough
        if (!root.containsMouse && !root.multiSampleEdit) {
            waveView.isNearSample = false
        }
    }

    function updateViews() {
        waveView.scheduleRepaint()
        if (spectrogramViewLoader.item) {
            spectrogramViewLoader.item.update()
        }
    }

    function cancelDrag() {
        automation.updateCursorOverride(false)
        automation.cancelEdit()
        clipGainModel.cancelDrag()
        tooltip.hide(true)
    }

    // The spectrogram reflects the fades, but isn't otherwise told of their changes
    function updateSpectrogramView() {
        if (spectrogramViewLoader.item) {
            spectrogramViewLoader.item.update()
        }
    }

    onFadeInDurationChanged: updateSpectrogramView()
    onFadeOutDurationChanged: updateSpectrogramView()
    onFadeInTypeChanged: updateSpectrogramView()
    onFadeOutTypeChanged: updateSpectrogramView()

    ClipContextMenuModel {
        id: singleClipContextMenuModel
        clipKey: root.clipKey

        onClipTitleEditRequested: {
            root.editTitle()
        }
    }

    ContextMenuLoader {
        id: singleClipContextMenuLoader

        onHandleMenuItem: function (itemId) {
            singleClipContextMenuModel.handleMenuItem(itemId)
        }
    }

    MultiClipContextMenuModel {
        id: multiClipContextMenuModel
    }

    ContextMenuLoader {
        id: multiClipContextMenuLoader

        onHandleMenuItem: function (itemId) {
            multiClipContextMenuModel.handleMenuItem(itemId)
        }
    }

    Component.onCompleted: {
        prv.initGainModelIfNeeded()
        prv.createInteractivePartsIfNeeded()
    }

    Component.onDestruction: {
        //! NOTE The outer component uses this information to handle the current cursor.
        // It is important to cleanup this state before removing the component
        // to prevent the cursor from being stuck in the wrong state.
        waveView.isNearSample = false
        waveView.isStemPlot = false
        root.leftTrimContainsMouse = false
        root.rightTrimContainsMouse = false
        root.headerHovered = false
    }

    MouseArea {
        id: hoverArea
        anchors.fill: parent

        hoverEnabled: true

        readonly property bool forbidden: (root.isNearSample || root.isIsolationMode) && root.isPlaying
        cursorShape: forbidden ? Qt.ForbiddenCursor : Qt.BlankCursor

        function updateCustomCursor() {
            if (!forbidden) {
                CustomCursorProvider.setCursorShape(hoverArea, ":/images/customCursorShapes/IBeamCursor.png", 26)
            }
        }

        Component.onCompleted: updateCustomCursor()
        onForbiddenChanged: updateCustomCursor()

        acceptedButtons: Qt.NoButton

        visible: root.enableCursorInteraction

        onVisibleChanged: {
            root.setContainsMouse(containsMouse)
        }

        onPositionChanged: function (e) {
            clipItemMousePositionChanged(e.x, e.y)

            // propagate mouse position to the wave view adjusting the y position
            waveView.onWaveViewPositionChanged(e.x, e.y - header.height)
        }

        onContainsMouseChanged: {
            if (!root.visible) {
                return
            }

            root.setContainsMouse(containsMouse)
        }
    }

    HoverHandler {
        id: clipHoverHandler

        enabled: root.enableCursorInteraction

        onHoveredChanged: {
            if (hovered) {
                prv.assumedHover = false
            }
        }
    }

    //! NOTE A clip created under the mouse isn't told that it is hovered until the mouse moves or a frame
    //! passes, and a collapsed clip only shows its header, to drag it by, once hovered. So the clip takes
    //! itself for hovered from the start, until it is told, or for a moment if the mouse is gone by then.
    function assumeHovered() {
        prv.assumedHover = true
        assumedHoverTimer.restart()
    }

    Timer {
        id: assumedHoverTimer
        interval: 200
        onTriggered: prv.assumedHover = false
    }

    // NOTE: hover events from polyline are not visible in MouseArea
    // so we need to handle them manually
    HoverHandler {
        id: passiveHoverHandler

        enabled: root.isAutomationEnabled

        onHoveredChanged: {
            automationMouseHoverLetThrough = hovered
            root.setContainsMouse(hoverArea.containsMouse)
        }
    }

    MouseArea {
        id: leftTrimStretchEdgeHover

        x: distanceToLeftNeighbor >= -0.5 && distanceToLeftNeighbor <= 10 ? root.x - Math.min(distanceToLeftNeighbor / 2, 5) : root.x - 5
        width: distanceToLeftNeighbor >= -0.5 && distanceToLeftNeighbor <= 10 ? 6 + Math.min(distanceToLeftNeighbor / 2, 5) : 11
        z: headerDragArea.z + 1
        y: prv.handlesY
        height: prv.handleHeight

        hoverEnabled: true
        visible: !root.clipSelected && root.enableCursorInteraction

        cursorShape: Qt.BlankCursor

        onContainsMouseChanged: {
            root.leftTrimContainsMouse = containsMouse
        }

        onPressed: function (e) {
            root.clipStartEditRequested()
        }

        onReleased: function (e) {
            if (e.modifiers & (Qt.AltModifier | Qt.MetaModifier)) {
                root.clipLeftStretchRequested(true, ClipBoundaryAction.Shrink)
            } else {
                root.clipLeftTrimRequested(true, ClipBoundaryAction.Shrink)
            }

            root.stopAutoScroll()
            // this needs to be always at the very end
            root.clipEndEditRequested()
        }

        onPositionChanged: function (e) {
            let mousePos = mapToItem(root, e.x, e.y)
            clipItemMousePositionChanged(mousePos.x, mousePos.y)

            if (e.modifiers & (Qt.AltModifier | Qt.MetaModifier)) {
                if (pressed) {
                    root.clipLeftStretchRequested(false, ClipBoundaryAction.Shrink)
                }
            } else {
                if (pressed) {
                    root.clipLeftTrimRequested(false, ClipBoundaryAction.Shrink)
                }
            }
        }

        onCanceled: e => {
            root.cancelClipDragEditRequested()
        }
    }

    MouseArea {
        id: rightTrimStretchEdgeHover

        x: root.width - 6
        z: headerDragArea.z + 1
        width: distanceToRightNeighbor >= -0.5 && distanceToRightNeighbor <= 10 ? 6 + Math.min(distanceToRightNeighbor / 2, 5) : 11
        y: prv.handlesY
        height: prv.handleHeight

        hoverEnabled: true
        visible: !root.clipSelected && root.enableCursorInteraction

        cursorShape: Qt.BlankCursor

        onContainsMouseChanged: {
            root.rightTrimContainsMouse = containsMouse
        }

        onPressed: function (e) {
            root.clipStartEditRequested()
        }

        onReleased: function (e) {
            if (e.modifiers & (Qt.AltModifier | Qt.MetaModifier)) {
                root.clipRightStretchRequested(true, ClipBoundaryAction.Shrink)
            } else {
                root.clipRightTrimRequested(true, ClipBoundaryAction.Shrink)
            }

            root.stopAutoScroll()
            // this needs to be always at the very end
            root.clipEndEditRequested()
        }

        onPositionChanged: function (e) {
            let mousePos = mapToItem(root, e.x, e.y)
            clipItemMousePositionChanged(mousePos.x, mousePos.y)

            if (e.modifiers & (Qt.AltModifier | Qt.MetaModifier)) {
                if (pressed) {
                    root.clipRightStretchRequested(false, ClipBoundaryAction.Shrink)
                }
            } else {
                if (pressed) {
                    root.clipRightTrimRequested(false, ClipBoundaryAction.Shrink)
                }
            }
        }

        onCanceled: e => {
            root.cancelClipDragEditRequested()
        }
    }

    Rectangle {
        id: inner

        // When the layer below is on, it renders this subtree into a texture, and
        // textures have integer sizes: with a fractional width the content gets
        // rescaled to fit, which visibly shimmers while trimming. Keep the layered
        // subtree at an integer size so the texture always maps 1:1.
        x: 0
        y: 0
        width: Math.floor(root.width)
        height: Math.floor(root.height)

        color: "transparent"

        //! NOTE: The header and the waveform round their own corners: the layer
        //! re-renders a clip offscreen whenever it changes, for every clip on
        //! every zoom step. It is still needed to round the spectrogram.
        layer.enabled: root.isSpectrogramViewVisible
        layer.effect: RoundedCornersEffect {
            radius: root.radius
        }

        Rectangle {
            id: header
            anchors.top: parent.top
            anchors.left: parent.left
            anchors.right: parent.right

            height: root.headerHeight
            z: 2

            topLeftRadius: root.radius
            topRightRadius: root.radius

            visible: !root.collapsed || root.hover || menuBtn.isMenuOpened

            Rectangle {
                id: headerSelectionRectangle

                x: waveView.drawnSelectionValid ? waveView.drawnSelectionStart : root.selectionStart
                z: 0 // Ensure this is below the header content
                width: waveView.drawnSelectionValid ? waveView.drawnSelectionEnd - waveView.drawnSelectionStart : Math.min(root.selectionWidth, header.width)

                anchors.top: header.top
                anchors.bottom: header.bottom

                // Rounded only where it reaches the header's corners
                topLeftRadius: x <= 0 ? root.radius : 0
                topRightRadius: x + width >= header.width ? root.radius : 0

                color: root.clipTimeSelectionColor
                visible: root.isDataSelected && currentClipStyle == ClipStyle.COLORFUL
            }

            MouseArea {
                id: headerDragArea
                anchors.fill: parent

                onContainsMouseChanged: {
                    if (!root.visible) {
                        return
                    }

                    root.headerHovered = containsMouse
                }

                // during dragging, the clip is hidden, and do not receive mouse events
                // we need to restore hover state when the clip become visible again
                onVisibleChanged: {
                    root.headerHovered = containsMouse
                }

                visible: root.enableCursorInteraction

                acceptedButtons: Qt.LeftButton
                hoverEnabled: true
                cursorShape: root.splitToolActive ? Qt.ArrowCursor : Qt.OpenHandCursor

                property var lastClickTime: 0
                property point doubleClickStartPosition

                //! IMPORTANT NOTE: clip moving is handled in TracksItemsView (because
                // Clip UI element will be destroyed along with its MouseArea if the clip is moved
                // to the other track and we're gonna loose the ability to handle this MouseArea's events)
                // hence we need to let simple events pass (e.accepted = false). Unfortunately this breaks
                // detecting composed events like doubleClick so we need to take care of it manually.
                onPressed: function (e) {
                    if (root.splitToolActive) {
                        //! NOTE Let the press through so the split tool handles it
                        e.accepted = false
                        return
                    }

                    //! NOTE The clip can have been created under the mouse a moment ago, and not been told
                    //! yet that the mouse is over its header, or where: the press tells both
                    root.headerHovered = true
                    //! NOTE Told again even if it was known: something else can have told otherwise meanwhile
                    root.headerHoveredChanged()
                    root.clipItemMousePositionChanged(e.x, e.y)

                    var currentTime = Date.now()
                    if (currentTime - lastClickTime < prv.doubleClickInterval) {
                        //! NOTE Handle doubleClick logic
                        root.editTitle()
                    } else {
                        //! NOTE Handle singleClick logic
                        if ((!root.multiClipsSelected || (e.modifiers & (Qt.ShiftModifier | Qt.ControlModifier))) && !(root.isDataSelected && isWithinRange(e.x, headerSelectionRectangle.x, headerSelectionRectangle.width))) {
                            root.requestSelected()
                        }

                        lastClickTime = currentTime
                        doubleClickStartPosition = Qt.point(e.x, e.y)
                    }

                    e.accepted = false
                }

                onPositionChanged: function (e) {
                    // Reset double click timer if the mouse has moved,
                    // to prevent rapid clip movement activate title editing
                    if (Math.abs(e.x - doubleClickStartPosition.x) > prv.doubleClickMaxDistance || Math.abs(e.y - doubleClickStartPosition.y) > prv.doubleClickMaxDistance) {
                        lastClickTime = 0
                    }

                    root.clipItemMousePositionChanged(e.x, e.y)

                    e.accepted = false
                }

                onReleased: function (e) {
                    e.accepted = false
                }

                function isWithinRange(val, x, w) {
                    return val >= x && val <= (x + w)
                }
            }

            StyledTextLabel {
                id: titleLabel
                anchors.top: parent.top
                anchors.bottom: parent.bottom
                anchors.left: parent.left
                anchors.right: buttonsRow.left
                anchors.leftMargin: root.leftVisibleMargin + 4
                anchors.rightMargin: 8
                horizontalAlignment: Qt.AlignLeft

                //! NOTE: Text centred in an odd free height starts on half a pixel and is drawn soft: a pixel
                //! of padding puts it on a whole one. TrackClipsView draws the title at the same place.
                topPadding: Math.abs(Math.round(height - contentHeight)) % 2

                Loader {
                    anchors.fill: parent

                    active: prv.interactivePartsCreated

                    sourceComponent: Item {
                        NavigationControl {
                            id: titleEditNavCtrl
                            name: "TitleEditNavCtrl"
                            enabled: root.enabled && root.visible
                            panel: root.clipNavigationPanel
                            column: 3

                            accessible.role: MUAccessible.EditableText
                            accessible.name: qsTrc("projectscene", "Clip name: %1").arg(root.title)
                            accessible.enabled: titleEditNavCtrl.enabled

                            onTriggered: {
                                root.editTitle()
                            }
                        }

                        NavigationFocusBorder {
                            navigationCtrl: titleEditNavCtrl

                            anchors.topMargin: 1
                            anchors.bottomMargin: 0
                            radius: 5
                        }
                    }
                }
            }

            Loader {
                id: editLoader

                anchors.fill: titleLabel

                property bool isEditState: false
                sourceComponent: editLoader.isEditState ? titleEditComp : null

                function edit(text) {
                    root.titleEditStarted()
                    editLoader.isEditState = true
                    editLoader.item.currentText = text
                    editLoader.item.newTitle = text
                    editLoader.item.visible = true
                    editLoader.item.ensureActiveFocus()
                }
            }

            Component {
                id: titleEditComp

                TextInputField {
                    id: titleEdit

                    property string newTitle: ""

                    anchors.fill: parent
                    background.color: header.color
                    background.border.width: 0
                    background.radius: 0
                    inputField.color: titleLabel.color
                    textSidePadding: 0
                    visible: false

                    onTextChanged: function (text) {
                        titleEdit.newTitle = text
                    }

                    onAccepted: {
                        root.acceptEditTitle(titleEdit.newTitle)
                        editLoader.isEditState = false
                    }

                    onEscaped: {
                        editLoader.isEditState = false
                    }

                    onFocusChanged: {
                        if (!titleEdit.focus) {
                            titleEdit.visible = false
                            titleEdit.accepted()
                        }
                    }
                }
            }

            Row {
                id: buttonsRow

                anchors.right: parent.right
                anchors.rightMargin: 4
                anchors.verticalCenter: parent.verticalCenter

                spacing: 2

                //! NOTE Only created on clips whose pitch or speed is modified
                Loader {
                    id: pitchBtn

                    anchors.verticalCenter: parent.verticalCenter

                    active: root.isPitchModified
                    visible: active && header.width > (60 + pitchBtn.implicitWidth + speedBtn.implicitWidth + menuBtn.implicitWidth)

                    sourceComponent: ClipItemPropertyButton {
                        mouseArea.visible: root.enableCursorInteraction

                        text: {
                            let semis = Math.trunc(root.pitch / 100)
                            let cents = Math.abs(root.pitch % 100).toString().padStart(2, "0")
                            return semis + (cents > "00" ? "." + cents : "")
                        }
                        icon: root.pitch > 0 ? IconCode.ARROW_UP : IconCode.ARROW_DOWN
                        textColor: ui.theme.extra["black_color"]
                        iconColor: ui.theme.extra["black_color"]

                        onClicked: function (mouse) {
                            if (mouse.modifiers & Qt.ControlModifier) {
                                root.pitchResetRequested()
                            } else {
                                root.pitchChangeRequested()
                            }
                        }
                    }
                }

                Loader {
                    id: speedBtn

                    anchors.verticalCenter: parent.verticalCenter

                    active: root.isSpeedModified
                    visible: active && header.width > (60 + speedBtn.implicitWidth + menuBtn.implicitWidth)

                    sourceComponent: ClipItemPropertyButton {
                        mouseArea.visible: root.enableCursorInteraction

                        icon: IconCode.CLOCK
                        text: root.speedPercentage + "%"
                        textColor: ui.theme.extra["black_color"]
                        iconColor: ui.theme.extra["black_color"]

                        onClicked: function (mouse) {
                            if (mouse.modifiers & Qt.ControlModifier) {
                                root.speedResetRequested()
                            } else {
                                root.speedChangeRequested()
                            }
                        }
                    }
                }

                MenuButton {
                    id: menuBtn
                    width: 16
                    height: 16
                    anchors.verticalCenter: parent.verticalCenter

                    mouseArea.visible: root.enableCursorInteraction

                    menuModel: (root.multiClipsSelected || root.isGrouped) ? multiClipContextMenuModel : singleClipContextMenuModel

                    accentColor: root.clipColor
                    hoverHitColor: root.clipSelectedColor

                    visible: header.width > (60 + menuBtn.implicitWidth)

                    navigation.name: "ClipMenuBtn"
                    navigation.panel: root.clipNavigationPanel
                    navigation.column: 4
                    navigation.accessible.name: qsTrc("projectscene", "Clip menu")

                    onHandleMenuItem: function (itemId) {
                        Qt.callLater(menuModel.handleMenuItem, itemId)
                    }

                    //! NOTE: Override doClicked function from FlatButton to run clip selection logic before the base
                    //! menu button emits clicked
                    function doClicked(mouse) {
                        prv.requestNavigationActive()

                        if (root.multiClipsSelected || root.isGrouped) {
                            prv.ensureMultiMenuLoaded()
                        } else {
                            prv.ensureSingleMenuLoaded()
                        }

                        if (!root.multiClipsSelected || (mouse.modifiers & (Qt.ShiftModifier | Qt.ControlModifier))) {
                            if (!root.clipSelected) {
                                root.requestSelectionReset()
                            }
                            root.requestSelected()
                        }

                        Qt.callLater(menuBtn.clicked, mouse)
                    }
                }
            }
        }

        ColumnLayout {
            id: viewsColumn

            anchors.top: (!root.collapsed && header.visible) ? header.bottom : parent.top
            anchors.left: parent.left
            anchors.right: parent.right
            anchors.bottom: parent.bottom

            spacing: 0

            WaveView {
                id: waveView
                visible: root.isWaveformViewVisible

                Layout.fillWidth: true
                Layout.fillHeight: true

                channelHeightRatio: showChannelSplitter ? root.channelHeightRatio : 1

                cornerRadius: root.radius
                // Without a header above, the waveform reaches the clip's top corners
                roundTopCorners: root.collapsed || !header.visible
                dragGhost: root.isDragGhost

                clipColor: root.clipColor
                clipSelectedColor: root.clipSelectedColor
                clipSelected: root.clipSelected
                isIsolationMode: root.isIsolationMode
                multiSampleEdit: root.multiSampleEdit
                isBrush: root.isBrush
                isLinear: root.isLinear
                dbRange: root.dbRange
                displayBounds: root.displayBounds

                function onWaveViewPositionChanged(x, y) {
                    if (waveView.isIsolationMode) {
                        waveView.setIsolatedPoint(x, y)
                        waveView.scheduleRepaint()
                    } else if (root.multiSampleEdit && !root.altPressed) {
                        var lastX = root.lastSample.x
                        var lastY = root.lastSample.y
                        waveView.setLastClickPos(lastX, lastY, x, y)
                        waveView.scheduleRepaint()
                    } else {
                        waveView.setLastMousePos(x, y)
                    }
                }

                ChannelSplitter {
                    id: waveChannelSplitter

                    anchors.fill: parent

                    visible: root.showChannelSplitter

                    editable: root.enableCursorInteraction && root.asymmetricStereoHeightsPossible
                    asymmetricStereoHeightsPossible: root.asymmetricStereoHeightsPossible

                    color: ui.theme.extra["black_color"]
                    opacity: 0.10

                    onPositionChangeRequested: function (position) {
                        root.splitterPositionChangeRequested(position)
                    }
                }

                onIsNearSampleChanged: {
                    if (root.isNearSample) {
                        waveView.forceActiveFocus()
                    }
                }

                onIsIsolationModeChanged: {
                    if (waveView.isIsolationMode) {
                        waveView.forceActiveFocus()
                    }
                }

                onIsStemPlotChanged: {
                    if (waveView.isStemPlot && hoverArea.containsMouse) {
                        // force mouse position update will update isNearSample
                        waveView.onWaveViewPositionChanged(hoverArea.mouseX, hoverArea.mouseY - header.height)
                    }
                }

                PolylinePlot {
                    id: automation

                    anchors.fill: waveView
                    anchors.bottomMargin: 1

                    visible: root.isAutomationEnabled

                    lineColor: ui.theme.extra["audio_envelope_line"]
                    lineWidth: 2

                    points: clipGainModel.points

                    standardPointStyle {
                        centerRadius: 5.0
                        centerColor: ui.theme.extra["audio_envelope_point"]

                        centerRadiusHovered: 1.0
                        centerColorHovered: ui.theme.extra["white_color"]

                        middleRingWidthHovered: 2.0
                        middleRingColorHovered: ui.theme.extra["black_color"]

                        outlineWidthHovered: 3.0
                        outlineColorHovered: ui.theme.extra["audio_envelope_point"]
                    }

                    ghostPointStyle {
                        centerRadius: 4.0
                        centerColor: ui.theme.extra["audio_envelope_point"]
                    }

                    defaultValue: clipGainModel.defaultValue

                    // Offset the envelope display to follow the drag preview while its point times remain unchanged.
                    readonly property real timeOffset: waveView.startTime - clipGainModel.clipStartTime
                    xRangeFrom: waveView.itemStartTime - timeOffset
                    xRangeTo: waveView.itemEndTime - timeOffset

                    yRangeFrom: clipGainModel.minValue
                    yRangeTo: clipGainModel.maxValue
                    ySplitNormalized: clipGainModel.ySplitNormalized
                    ySplitValue: clipGainModel.ySplitValue
                    yAxisInverse: false

                    // While dragging, the mouse may go over other items, e.g. fade handles, which would show their own cursor
                    property bool cursorOverridden: false

                    function updateCursorOverride(dragging) {
                        if (dragging && !cursorOverridden) {
                            CustomCursorProvider.overrideStandardCursor(Qt.CrossCursor)
                            cursorOverridden = true
                        } else if (!dragging && cursorOverridden) {
                            CustomCursorProvider.restoreCursor()
                            cursorOverridden = false
                        }
                    }

                    Component.onDestruction: updateCursorOverride(false)

                    onPointMoved: function (index, x, y, completed) {
                        updateCursorOverride(!completed)
                        clipGainModel.setPoint(index, x, y, completed)
                        tooltip.value = gainToDb(y)
                        tooltip.show(true)
                        if (!completed) {
                            root.automationPointDragged()
                        }
                    }

                    onPointAdded: function (x, y, completed) {
                        updateCursorOverride(!completed)
                        clipGainModel.addPoint(x, y, completed)
                    }

                    onPointRemoved: function (index, completed) {
                        clipGainModel.removePoint(index, completed)
                    }

                    onInteractionFinished: function () {
                        updateCursorOverride(false)
                        if (!automation.hasActivePoint) {
                            tooltip.hide(true)
                        }
                    }

                    onActivePointChanged: {
                        if (automation.hasActivePoint) {
                            fake.x = automation.activePointX
                            fake.y = automation.activePointY - (automation.standardPointStyle.centerRadius + 2)
                            tooltip.value = gainToDb(automation.activePointValue)
                            tooltip.show(true)
                        } else {
                            tooltip.hide(true)
                        }
                    }

                    Item {
                        // NOTE: fakeItem for tooltip to follow
                        id: fake

                        height: 1
                        width: 1

                        x: automation.activePointX
                        y: automation.activePointY - (automation.standardPointStyle.centerRadius + 2)

                        enabled: false // so it doesn't steal mouse events

                        ValueTooltip {
                            id: tooltip

                            unitText: "dB"
                            sizingText: "-60.0dB"
                        }
                    }

                    function gainToDb(g) {
                        if (g < 0.001)  // -60 dB
                            return "-∞"

                        let db = 20 * Math.log10(g)
                        return db.toFixed(1)
                    }
                }
            }

            Loader {
                id: spectrogramViewLoader

                active: root.isSpectrogramViewVisible
                visible: active

                Layout.fillWidth: true
                Layout.fillHeight: true

                sourceComponent: ClipSpectrogramView {
                    canvas: root.canvas
                    clipId: root.clipKey.itemId()
                    trackId: root.clipKey.trackId()
                    selectionInProgress: root.selectionInProgress
                    selectionEditInProgress: root.selectionEditInProgress
                    verticalSelectionEditInProgress: root.verticalSelectionEditInProgress
                    spectralSelectionEnabled: root.spectralSelectionEnabled
                    pressedSpectrogram: root.pressedSpectrogram
                    isStereo: root.showChannelSplitter
                    channelHeightRatio: showChannelSplitter ? root.channelHeightRatio : 1

                    timelineIndentWidth: root.canvas.anchors.leftMargin
                    zoom: root.context.zoom
                    frameStartTime: root.context.frameStartTime
                    frameEndTime: root.context.frameEndTime
                    selectionStartTime: root.context.selectionStartTime
                    selectionEndTime: root.context.selectionEndTime
                    selectionStartFrequency: root.selectionStartFrequency
                    selectionEndFrequency: root.selectionEndFrequency
                    clipSelected: root.clipSelected

                    enabled: !root.splitToolActive

                    ChannelSplitter {
                        anchors.fill: parent

                        visible: root.showChannelSplitter

                        channelHeightRatio: parent.channelHeightRatio
                        editable: root.enableCursorInteraction && root.asymmetricStereoHeightsPossible
                        asymmetricStereoHeightsPossible: root.asymmetricStereoHeightsPossible

                        color: ui.theme.extra["black_color"]
                        opacity: 0.10

                        onPositionChangeRequested: function (position) {
                            root.splitterPositionChangeRequested(position)
                        }
                    }
                }
            }
        }

        Loader {
            anchors.horizontalCenter: viewsColumn.horizontalCenter
            anchors.bottom: viewsColumn.bottom
            anchors.bottomMargin: 10

            active: prv.interactivePartsCreated

            sourceComponent: FlatButton {
                id: accessibilitySelectBtn

                navigation.name: "SelectBtn"
                navigation.panel: root.clipNavigationPanel
                navigation.column: 0

                width: 55
                height: 20
                text: !root.clipSelected ? qsTrc("clips", "Select") : qsTrc("clips", "Deselect")
                visible: Boolean(root.clipNavigationPanel) && root.clipNavigationPanel.highlight
                normalColor: ui.theme.extra["accessibility_clip_select_button_color"]

                onClicked: {
                    if (!root.clipSelected) {
                        root.requestSelected()
                    } else {
                        root.requestSelectionReset()
                    }
                }
            }
        }
    }

    onClipSelectedChanged: {
        if (clipSelected) {
            prv.createInteractivePartsIfNeeded(true)
        }
    }

    ClipFades {
        id: fades

        // The fades span the views, below the header
        y: viewsColumn.y
        width: root.width
        height: viewsColumn.height
        clipSelected: root.clipSelected && !root.moveActive
        clipHovered: root.hover
        // The header covers the top of a collapsed clip when shown
        drawingTop: header.visible ? Math.max(0, header.y + header.height - y) : 0
        // Level with the trim and stretch handles, but dropping down with the header of a collapsed clip
        handlesY: prv.handlesY - y + drawingTop

        clipOffset: (waveView.itemStartTime - waveView.startTime) * root.context.zoom
        clipWidth: (waveView.endTime - waveView.startTime) * root.context.zoom

        fadeInWidth: root.fadeInDuration * root.context.zoom
        fadeOutWidth: root.fadeOutDuration * root.context.zoom
        fadeInType: root.fadeInType
        fadeOutType: root.fadeOutType

        onFadeEditStarted: function (side) {
            root.fadeEditStarted(side)
        }

        onFadeWidthChangeRequested: function (width, completed) {
            root.fadeDurationChangeRequested(width / root.context.zoom, completed)
        }

        onFadeEditCanceled: root.fadeEditCanceled()

        onFadeInTypeChangeRequested: function (type) {
            root.fadeInTypeChangeRequested(type)
        }

        onFadeOutTypeChangeRequested: function (type) {
            root.fadeOutTypeChangeRequested(type)
        }

        onFadeInLengthEditRequested: root.fadeInLengthEditRequested()
        onFadeOutLengthEditRequested: root.fadeOutLengthEditRequested()
        onFadeInRemoveRequested: root.fadeInRemoveRequested()
        onFadeOutRemoveRequested: root.fadeOutRemoveRequested()

        onFadeHandlesMousePositionChanged: function (xWithinFadeHandles, yWithinFadeHandles) {
            clipItemMousePositionChanged(xWithinFadeHandles, fades.y + yWithinFadeHandles)
        }
    }

    Loader {
        id: clipHandlesLoader

        // +1 not to overlap with header
        y: prv.handlesY
        width: root.width

        active: prv.interactivePartsCreated
        asynchronous: true

        sourceComponent: Component {
            ClipHandles {
                handlesVisible: root.clipSelected && !root.moveActive
                canvas: root.canvas
                collapsed: root.collapsed
                clipHeight: root.height
                headerHeight: header.height
                altPressed: root.altPressed
                exclusionItem: root.collapsed ? menuBtn : null

                clipNavigationPanel: root.clipNavigationPanel

                onClipHandlesMousePositionChanged: function (xWithinClipHandles, yWithinClipHandles) {
                    var xWithinClipItem = xWithinClipHandles
                    var yWithinClipItem = header.height + 1 + yWithinClipHandles
                    root.clipItemMousePositionChanged(xWithinClipItem, yWithinClipItem)
                }

                onClipStartEditRequested: function () {
                    root.clipStartEditRequested()
                }

                onClipEndEditRequested: function () {
                    root.clipEndEditRequested()
                }

                onCancelClipDragEditRequested: function () {
                    root.cancelClipDragEditRequested()
                }

                onTrimLeftRequested: function (completed, action) {
                    root.clipLeftTrimRequested(completed, action)
                }

                onTrimRightRequested: function (completed, action) {
                    root.clipRightTrimRequested(completed, action)
                }

                onStretchLeftRequested: function (completed, action) {
                    root.clipLeftStretchRequested(completed, action)
                }

                onStretchRightRequested: function (completed, action) {
                    root.clipRightStretchRequested(completed, action)
                }

                onStopAutoScroll: {
                    root.stopAutoScroll()
                }
            }
        }
    }

    state: "NORMAL"
    states: [
        State {
            name: "NORMAL"
            when: !root.clipSelected && !headerDragArea.containsMouse
            PropertyChanges {
                target: header
                color: root.normalHeaderColor
            }
            PropertyChanges {
                target: titleLabel
                color: ui.theme.extra["black_color"]
            }
            PropertyChanges {
                target: menuBtn
                iconColor: ui.theme.extra["black_color"]
            }
        },
        State {
            name: "SELECTED"
            when: root.clipSelected && !headerDragArea.containsMouse
            PropertyChanges {
                target: header
                color: root.selectedHeaderColor
            }
            PropertyChanges {
                target: titleLabel
                color: ui.theme.extra["black_color"]
            }
            PropertyChanges {
                target: menuBtn
                iconColor: ui.theme.extra["black_color"]
            }
        },
        State {
            name: "NORMAL_HEADER_HOVERED"
            when: !root.clipSelected && headerDragArea.containsMouse
            PropertyChanges {
                target: header
                color: root.normalHeaderHoveredColor
            }
            PropertyChanges {
                target: titleLabel
                color: ui.theme.extra["black_color"]
            }
            PropertyChanges {
                target: menuBtn
                iconColor: ui.theme.extra["black_color"]
            }
        },
        State {
            name: "SELECTED_HEADER_HOVERED"
            when: root.clipSelected && headerDragArea.containsMouse
            PropertyChanges {
                target: header
                color: root.selectedHeaderHoveredColor
            }
            PropertyChanges {
                target: titleLabel
                color: ui.theme.extra["black_color"]
            }
            PropertyChanges {
                target: menuBtn
                iconColor: ui.theme.extra["black_color"]
            }
        }
    ]
}
