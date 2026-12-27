/*
 * SPDX-License-Identifier: GPL-3.0-only
 * MuseScore-CLA-applies
 *
 * MuseScore
 * Music Composition & Notation
 *
 * Copyright (C) 2021 MuseScore BVBA and others
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License version 3 as
 * published by the Free Software Foundation.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <https://www.gnu.org/licenses/>.
 */
import QtQuick
import QtQuick.Controls

import Muse.Ui
import Muse.UiComponents
import Muse.Dock

import Audacity.AppShell
import Audacity.ProjectScene
import Audacity.Playback
import Audacity.TrackEdit
import Audacity.Video
import Audacity.MacroManager

DockPage {
    id: root

    objectName: "ProjectPage"
    uri: "audacity://project"

    property var topToolKeyNavSec

    property ProjectPageModel pageModel: ProjectPageModel {}
    property Item tracksArea: null

    signal externalDropAreaEntered(var drop)
    signal externalDropAreaExited
    signal externalDropAreaDropped(var drop)

    //! Backs the video panel's "..." menu. Declared here rather than inside
    //! VideoPanel because DockPanel takes its content as a Component, so an
    //! id declared in there is not reachable from the dock that needs it.
    VideoPanelMenuModel {
        id: videoPanelMenuModel

        onKeepUndockedChanged: videoPanelDocking.schedule()

        Component.onCompleted: {
            videoPanelMenuModel.load()
        }
    }

    Timer {
        id: videoPanelDocking

        property bool wasFloating: false
        property bool undocking: false

        signal placementRequested(bool isFirst)

        interval: 0

        function schedule() {
            videoPanelDocking.restart()
        }

        onTriggered: {
            if (!videoPanel.inited || !videoPanel.isOpen()) {
                videoPanelDocking.wasFloating = false
                return
            }

            if (videoPanel.floating || !videoPanelMenuModel.keepUndocked) {
                videoPanelDocking.wasFloating = videoPanel.floating
                const isFirst = videoPanelMenuModel.keepUndocked && !videoPanelMenuModel.undockedOnce
                if (videoPanel.floating && (videoPanelDocking.undocking || isFirst)) {
                    videoPanelMenuModel.undockedOnce = true
                    videoPanelDocking.placementRequested(isFirst)
                }
                videoPanelDocking.undocking = false
                return
            }

            if (videoPanelDocking.wasFloating) {
                videoPanelDocking.wasFloating = false
                videoPanelMenuModel.keepUndocked = false
                return
            }

            videoPanelDocking.undocking = true
            videoPanel.setFloating(true)
        }
    }

    TrackNavigationModel {
        id: tracksNavModel

        Component.onCompleted: {
            tracksNavModel.init(keynavCentralPanelSec)
        }
    }

    property NavigationSection playbackToolBarKeyNavSec: NavigationSection {
        id: keynavSec
        name: "PlaybackSection"
        enabled: root.visible
        order: 2
    }

    property NavigationSection effectsKeyNavSec: NavigationSection {
        name: "EffectsSection"
        enabled: root.visible && tracksPanel.showEffectsSection
        order: playbackToolBarKeyNavSec.order + 1
    }

    property NavigationPanel effectsKeyNavPanel: NavigationPanel {
        name: "EffectsPanel"
        section: root.effectsKeyNavSec
        enabled: root.visible && tracksPanel.showEffectsSection
        direction: NavigationPanel.Vertical
        order: 0

        accessible.name: qsTrc("appshell", "Real-time effects panel")
    }

    property NavigationSection addNewTrackKeyNavSec: NavigationSection {
        name: "AddNewTrackSection"
        enabled: root.visible
        order: effectsKeyNavSec.order + 1
    }

    property NavigationSection timelineKeyNavSec: NavigationSection {
        name: "TimelineSection"
        enabled: root.visible
        order: addNewTrackKeyNavSec.order + 1
    }

    property NavigationSection keynavTopPanelSec: NavigationSection {
        name: "NavigationTopPanel"
        enabled: root.visible
        order: timelineKeyNavSec.order + 1
    }

    property NavigationSection keynavLeftPanelSec: NavigationSection {
        name: "NavigationLeftPanel"
        enabled: root.visible
        order: keynavTopPanelSec.order + 1
    }

    property NavigationSection keynavCentralPanelSec: NavigationSection {
        name: "TrackViewSection"
        enabled: root.visible
        order: keynavLeftPanelSec.order + 1
    }

    property NavigationSection keynavRightPanelSec: NavigationSection {
        name: "NavigationRightPanel"
        enabled: root.visible
        order: keynavCentralPanelSec.order + 1
    }

    property NavigationSection keynavBottomPanelSec: NavigationSection {
        name: "NavigationBottomPanel"
        enabled: root.visible
        order: keynavRightPanelSec.order + 1
    }

    function navigationPanelSec(location) {
        switch (location) {
        case Location.Top:
            return keynavTopPanelSec
        case Location.Left:
            return keynavLeftPanelSec
        case Location.Right:
            return keynavRightPanelSec
        case Location.Bottom:
            return keynavBottomPanelSec
        }

        return null
    }

    onInited: {
        Qt.callLater(pageModel.init)

        tracksNavModel.activateDefaultNavigation()
    }

    readonly property int verticalPanelDefaultWidth: 281

    readonly property int horizontalPanelMinHeight: 100
    readonly property int horizontalPanelMaxHeight: 520

    readonly property string verticalPanelsGroup: "VERTICAL_PANELS"
    readonly property string horizontalPanelsGroup: "HORIZONTAL_PANELS"
    readonly property string toolPanelsGroup: "TOOL_PANELS"

    readonly property var verticalPanelDropDestinations: [
        {
            "dock": root.centralDock,
            "dropLocation": Location.Left,
            "dropDistance": root.verticalPanelDefaultWidth
        },
        {
            "dock": root.centralDock,
            "dropLocation": Location.Right,
            "dropDistance": root.verticalPanelDefaultWidth
        }
    ]

    readonly property var horizontalPanelDropDestinations: [root.panelTopDropDestination, root.panelBottomDropDestination]

    mainToolBars: [
        DockToolBar {
            id: projectToolBar

            objectName: pageModel.projectToolBarName()
            title: qsTrc("appshell", "Project toolbar")

            floatable: false
            closable: false
            resizable: false
            separatorsVisible: false

            alignment: DockToolBarAlignment.Center
            contentBottomPadding: 2

            compactPriorityOrder: 2

            ProjectToolBar {
                isCompactMode: projectToolBar.isCompact

                navigationPanel.section: root.topToolKeyNavSec
                navigationPanel.order: 2
            }
        },
        DockToolBar {
            id: workspacesToolBar

            objectName: pageModel.workspacesToolBarName()
            title: qsTrc("appshell", "Workspaces toolbar")

            floatable: false
            closable: false
            resizable: false
            separatorsVisible: false

            alignment: DockToolBarAlignment.Right
            contentBottomPadding: 2

            compactPriorityOrder: 1

            WorkspacesToolBar {
                isCompactMode: workspacesToolBar.isCompact

                navigationPanel.section: root.topToolKeyNavSec
                navigationPanel.order: 3
            }
        },
        DockToolBar {
            id: undoRedoToolBar

            objectName: pageModel.undoRedoToolBarName()
            title: qsTrc("appshell", "Undo/redo toolbar")

            floatable: false
            closable: false
            resizable: false
            separatorsVisible: false

            alignment: DockToolBarAlignment.Right
            contentBottomPadding: 2

            UndoRedoToolBar {
                navigationPanel.section: root.topToolKeyNavSec
                navigationPanel.order: 4
            }
        }
    ]

    toolBars: [
        DockToolBar {
            id: playbackToolBar

            objectName: pageModel.playbackToolBarName()
            title: qsTrc("appshell", "Play toolbar")

            dropDestinations: [root.toolBarTopDropDestination, root.toolBarBottomDropDestination]

            minimumWidth: 300
            thickness: 48 /* see PlaybackToolBar rowHeight */
            resizable: true

            PlaybackToolBar {
                id: playbackToolBarContent

                floating: playbackToolBar.floating
                onFloatingChanged: {
                    //! HACK: When docking and undocking we recalculate
                    //        the toolbar's content size and it looks ugly for the user.
                    //        Let's hide the content, delayedly relayout the window and show the content.
                    relayout()
                }

                maximumWidth: playbackToolBar.width - 30 /* grip button */
                maximumHeight: playbackToolBar.height

                onHeightChanged: {
                    if (!playbackToolBar.inited) {
                        return
                    }

                    playbackToolBar.thickness = height
                }

                onRelayoutRequested: {
                    relayout()
                }

                navigationPanel.section: root.playbackToolBarKeyNavSec
                navigationPanel.order: 1

                function relayout() {
                    playbackToolBarRelayoutTimer.start()
                }

                Timer {
                    id: playbackToolBarRelayoutTimer
                    interval: 20
                    onTriggered: {
                        root.layoutRequested()
                        playbackToolBarContent.visible = true
                    }
                }
            }
        }
    ]

    panels: [
        DockPanel {
            id: tracksPanel

            readonly property int effectsSectionWidth: 240
            property bool showEffectsSection: false
            property int titleBarHeight: 39

            property int panelWidth: root.verticalPanelDefaultWidth + (showEffectsSection ? effectsSectionWidth : 0)

            signal add(type: int)

            objectName: pageModel.tracksPanelName()
            title: qsTrc("appshell", "Tracks")

            closable: false
            floatable: false

            width: panelWidth
            minimumWidth: panelWidth
            maximumWidth: panelWidth

            minimumHeight: 83

            groupName: root.verticalPanelsGroup

            location: Location.Left

            Column {
                anchors.fill: parent
                spacing: 0

                Component.onCompleted: {
                    tracksNavModel.fallbackNavigationControl = trackstitleBarItem.addTrackNavigation
                }

                TracksTitleBar {
                    id: trackstitleBarItem

                    navigation.section: root.addNewTrackKeyNavSec
                    effectsNavigationPanel: root.effectsKeyNavPanel

                    effectsSectionWidth: tracksPanel.effectsSectionWidth
                    showEffectsSection: tracksPanel.showEffectsSection

                    height: tracksPanel.titleBarHeight
                    width: parent.width

                    onAddRequested: function (type) {
                        tracksPanel.add(type)
                    }

                    onEffectsSectionCloseRequested: {
                        tracksPanel.showEffectsSection = false
                    }
                }

                TracksPanel {
                    id: tracksPanelContent

                    width: parent.width
                    height: parent.height - trackstitleBarItem.height

                    navigationPanels: tracksNavModel.trackItemPanels
                    headerNavigationPanels: tracksNavModel.trackHeaderPanels
                    effectsNavigationPanel: root.effectsKeyNavPanel
                    effectsSectionWidth: tracksPanel.effectsSectionWidth

                    onOpenEffectsRequested: {
                        tracksPanel.showEffectsSection = true
                    }

                    onShowEffectsSectionChanged: {
                        tracksPanel.showEffectsSection = showEffectsSection
                    }

                    onPanelActive: function (trackId) {
                        tracksNavModel.moveFocusTo(trackId)
                    }

                    DropArea {
                        anchors.fill: parent

                        onEntered: function (drop) {
                            root.externalDropAreaEntered(drop)
                        }

                        onExited: {
                            root.externalDropAreaExited()
                        }

                        onDropped: function (drop) {
                            root.externalDropAreaDropped(drop)
                        }
                    }

                    Connections {
                        target: tracksPanel

                        function onAdd(type) {
                            tracksPanelContent.tracksModel.addTrack(type)
                        }

                        function onShowEffectsSectionChanged() {
                            tracksPanelContent.showEffectsSection = tracksPanel.showEffectsSection
                        }
                    }
                }
            }
        },
        DockPanel {
            id: playbackMeterPanel

            objectName: pageModel.playbackMeterPanelName()
            title: qsTrc("appshell", "Playback meter")

            navigationSection: root.navigationPanelSec(playbackMeterPanel.location)

            closable: false
            floatable: false

            width: 56
            minimumWidth: 56
            maximumWidth: 56

            location: Location.Right

            visible: false

            PlaybackMeterPanel {
                navigationSection: playbackMeterPanel.navigationSection
                navigationOrderStart: playbackMeterPanel.contentNavigationPanelOrderStart
            }
        },
        DockPanel {
            id: macroManagerPanel

            readonly property int panelWidth: root.verticalPanelDefaultWidth
            readonly property int floatingMaximumWidth: 16777215

            objectName: pageModel.macroManagerPanelName()
            title: qsTrc("appshell", "Macro manager")

            navigationSection: root.navigationPanelSec(macroManagerPanel.location)

            titleBar: Component {
                MacroManagerTitleBar {
                    title: macroManagerPanel.title
                }
            }

            floatable: true

            width: panelWidth
            minimumWidth: panelWidth
            maximumWidth: floating ? floatingMaximumWidth : panelWidth

            groupName: root.toolPanelsGroup
            location: Location.Right

            visible: false

            dropDestinations: [
                {
                    "dock": tracksPanel,
                    "dropLocation": Location.Left
                },
                {
                    "dock": root.centralDock,
                    "dropLocation": Location.Right,
                    "dropDistance": root.verticalPanelDefaultWidth
                }
            ]

            MacroManagerPanel {
                navigationSection: macroManagerPanel.navigationSection
                navigationOrderStart: macroManagerPanel.contentNavigationPanelOrderStart
            }
        },
        DockPanel {
            id: historyPanel

            objectName: root.pageModel.historyPanelName()
            title: qsTrc("appshell", "History")

            navigationSection: root.navigationPanelSec(historyPanel.location)

            width: root.verticalPanelDefaultWidth
            minimumWidth: root.verticalPanelDefaultWidth
            maximumWidth: root.verticalPanelDefaultWidth

            groupName: root.toolPanelsGroup
            location: Location.Right

            //! NOTE: hidden by default
            visible: false

            dropDestinations: root.verticalPanelDropDestinations

            HistoryPanel {
                navigationSection: historyPanel.navigationSection
                navigationOrderStart: historyPanel.contentNavigationPanelOrderStart
            }
        },
        DockPanel {
            id: videoPanel

            objectName: root.pageModel.videoPanelName()
            title: qsTrc("appshell", "Video")

            navigationSection: root.navigationPanelSec(videoPanel.location)

            //! NOTE: unlike the history panel this one is resizable, since how
            //! large the picture is matters to whoever is watching it. The
            //! minimum is deliberately well below the starting width - binding
            //! it to verticalPanelDefaultWidth, as the fixed-width panels do,
            //! meant the panel could be grown but never shrunk, so dragging it
            //! narrower snapped straight back.
            width: root.verticalPanelDefaultWidth
            minimumWidth: 160

            //! A floor so it stays usable when docked as a horizontal strip.
            //! Deliberately no maximumHeight: no other panel sets one, and a
            //! cap applies in every orientation - dropped beside the timeline
            //! it stopped the panel filling the column, so it landed short and
            //! had to be dragged to fit. The declared "location" cannot be used
            //! to apply it only when horizontal: nothing updates that property
            //! when the user moves the dock.
            minimumHeight: 120

            contextMenuModel: videoPanelMenuModel

            groupName: videoPanelMenuModel.keepUndocked ? "" : root.toolPanelsGroup
            location: Location.Right

            //! NOTE: hidden by default
            visible: false

            //! Unlike the other panels this one can also be dropped above or
            //! below the tracks, not only beside them. Where the picture wants
            //! to be depends on the edit, and a wide short strip over the
            //! timeline is a reasonable place for it.
            dropDestinations: videoPanelMenuModel.keepUndocked ? [] : root.verticalPanelDropDestinations.concat(root.horizontalPanelDropDestinations)

            onFloatingChanged: videoPanelDocking.schedule()
            onVisibleChanged: videoPanelDocking.schedule()
            onInitedChanged: videoPanelDocking.schedule()

            VideoPanel {
                id: videoPanelContent

                navigationSection: videoPanel.navigationSection
                navigationOrderStart: videoPanel.contentNavigationPanelOrderStart

                Connections {
                    target: videoPanelMenuModel

                    function onFullScreenToggleRequested() {
                        videoPanelContent.toggleFullScreen()
                    }
                }

                Connections {
                    target: videoPanelDocking

                    function onPlacementRequested(isFirst) {
                        videoPanelContent.placeUndockedWindow(root.tracksArea, isFirst)
                    }
                }
            }
        }
    ]

    central: TracksItemsView {
        id: tracksItemsView

        navPanels: tracksNavModel.viewItemPanels
        rulerNavPanels: tracksNavModel.rulerPanels
        navDefaultControl: tracksNavModel.defaultNavigationControl

        timelineNavigationSection: root.timelineKeyNavSec

        Component.onCompleted: {
            root.tracksArea = tracksItemsView
        }

        Binding {
            target: tracksNavModel
            property: "trackViewItem"
            value: tracksItemsView.tracksAreaItem
        }

        Connections {
            target: root

            function onExternalDropAreaEntered(drop) {
                tracksItemsView.externalDropAreaEntered(drop)
            }

            function onExternalDropAreaExited() {
                tracksItemsView.externalDropAreaExited()
            }

            function onExternalDropAreaDropped(drop) {
                tracksItemsView.externalDropAreaDropped(drop)
            }
        }
    }

    statusBar: DockStatusBar {
        objectName: pageModel.statusBarName()

        property int thickness: 40

        height: thickness
        minimumHeight: thickness
        maximumHeight: thickness

        navigationSection: content.navigationSection

        ProjectStatusBar {
            id: content
        }
    }
}
