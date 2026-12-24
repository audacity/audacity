/*
* Audacity: A Digital Audio Editor
*/
import QtQuick 2.15

import Muse.Ui 1.0
import Muse.UiComponents

import Audacity.Playback 1.0
import Audacity.Record 1.0
import Audacity.ProjectScene 1.0
import Audacity.Video 1.0
import Audacity.UiComponents 1.0

import "internal"

Item {
    id: root

    property bool floating: false

    property int maximumWidth: 0
    property int maximumHeight: 0

    property alias navigationPanel: view.navigationPanel

    width: {
        let contentWidth = view.width + prv.customizeButtonSpaceWidth
        return maximumWidth > 0 ? Math.max(contentWidth, maximumWidth) : contentWidth
    }
    height: view.height

    signal relayoutRequested

    QtObject {
        id: prv

        property int customizeButtonSpaceWidth: 8 /* spacing */ + customizeButton.width + customizeButton.anchors.rightMargin
    }

    //! Exists only to read the thumbnail size the user chose. init() is
    //! deliberately not called - that wires up the video service, which this
    //! instance has no use for; the size is a setting and the model
    //! subscribes to it in its constructor.
    VideoPanelModel {
        id: videoSizeModel

        onToolbarHeightChanged: {
            root.relayoutRequested()
        }
    }

    StyledToolBarView {
        id: view

        navigationPanel.name: "PlaybackToolBar"
        navigationPanel.accessible.name: qsTrc("projectscene", "Playback toolbar")

        anchors.verticalCenter: parent.verticalCenter

        spacing: 2

        //! The row grows to fit the video thumbnail when that item is in the
        //! toolbar, and returns to its usual height when it is switched off in
        //! "Customize toolbar". Read from a model of its own rather than from
        //! the loaded delegate, which would be a binding loop.
        rowHeight: {
            var base = isMultiline ? 32 : 48
            if (!toolBarModel.hasVideoItem) {
                return base
            }
            return Math.max(base, videoSizeModel.toolbarHeight + 4)
        }
        topPadding: isMultiline ? 8 : 0
        bottomPadding: isMultiline ? 8 : 0

        useSpacersAsSeparators: true
        maximumWidth: root.maximumWidth - prv.customizeButtonSpaceWidth

        model: PlaybackToolBarModel {
            id: toolBarModel

            onItemsChanged: {
                root.relayoutRequested()
            }
        }

        sourceComponentCallback: function (type) {
            switch (type) {
            case PlaybackToolBarModel.PLAYBACK_CONTROL:
                return controlComp
            case PlaybackToolBarModel.PLAYBACK_LEVEL:
                return playbackLevelComp
            case PlaybackToolBarModel.PLAYBACK_TIME:
                return playbackTimeComp
            case PlaybackToolBarModel.PLAYBACK_BPM:
                return playbackBPMComp
            case PlaybackToolBarModel.PLAYBACK_SPEED:
                return playbackSpeedComp
            case PlaybackToolBarModel.PLAYBACK_TIME_SIGNATURE:
                return playbackTimeSignatureComp
            case PlaybackToolBarModel.RECORD_LEVEL:
                return recordLevelComp
            case PlaybackToolBarModel.PROJECT_CONTROL:
                return projectControlComp
            case PlaybackToolBarModel.SNAP:
                return snapComp
            case PlaybackToolBarModel.VIDEO:
                return videoComp
            }

            return null
        }

        //! Not a button: it shows the frame at the playhead, sized by the
        //! toolbar's own height and by the video's aspect ratio so it never
        //! stretches. The dockable panel remains the place to actually watch.
        Component {
            id: videoComp

            VideoToolBar {
                // Both follow the size chosen from the item's own right-click
                // menu; neither reads its own value back, so there is no cycle.
                height: implicitHeight
                width: implicitWidth
            }
        }

        Component {
            id: controlComp

            StyledToolBarItem {
                width: 28
                height: width

                backgroundRadius: 2

                iconFont: ui.theme.iconsFont
                iconColor: Boolean(itemData) ? itemData.iconColor : ui.theme.fontPrimaryColor
                accentColor: Boolean(itemData) ? itemData.backgroundColor : ui.theme.buttonColor
                accentButton: Boolean(itemData) ? itemData.selected : false
            }
        }

        Component {
            id: projectControlComp

            StyledToolBarItem {
                width: 28
                height: width

                backgroundRadius: 2

                iconFont: ui.theme.iconsFont
            }
        }

        Component {
            id: playbackLevelComp

            PlaybackLevel {
                id: playbackLevel

                property var itemData: null

                width: Boolean(itemData) ? Math.max(288, Math.min(itemData.meterSize, view.maximumWidth)) : 288
                height: 28

                backgroundRadius: 2

                volumeLevel: Boolean(itemData) ? itemData.level : 0
                leftCurrentVolumePressure: Boolean(itemData) ? itemData.leftChannelPressure : -145
                leftCurrentRMS: Boolean(itemData) ? itemData.leftChannelRMS : -145
                rightCurrentVolumePressure: Boolean(itemData) ? itemData.rightChannelPressure : -145
                rightCurrentRMS: Boolean(itemData) ? itemData.rightChannelRMS : -145
                isPlaying: Boolean(itemData) ? itemData.isPlaying : false

                enabled: Boolean(itemData) ? itemData.enabled : false

                onVolumeLevelChangeRequested: function (level) {
                    if (itemData) {
                        itemData.level = level
                    }
                }

                onWidthChangeRequested: function (x, y) {
                    let toolbarViewPosition = mapToItem(view, x, y)

                    if (toolbarViewPosition.x > view.maximumWidth) {
                        // Do not allow the component to exceed the maximum width of the toolbar view
                        return
                    }

                    if (itemData) {
                        itemData.meterSize = Math.max(288, x)
                    }
                }
            }
        }

        Component {
            id: playbackTimeComp

            Timecode {
                property var itemData: null

                height: 28

                accessibleName: qsTrc("projectscene", "Playback position:")

                appearance: Timecode.Appearance.Clock

                value: Boolean(itemData) ? itemData.currentValue : 0

                mode: TimecodeModeSelector.TimePoint

                sampleRate: Boolean(itemData) ? itemData.sampleRate : 0
                tempo: Boolean(itemData) ? itemData.tempo : 0
                upperTimeSignature: Boolean(itemData) ? itemData.upperTimeSignature : -1
                lowerTimeSignature: Boolean(itemData) ? itemData.lowerTimeSignature : -1

                currentFormat: Boolean(itemData) ? itemData.currentFormat : -1

                enabled: Boolean(itemData) ? itemData.enabled : false

                onValueChangeRequested: function (newValue) {
                    if (!Boolean(itemData)) {
                        return
                    }

                    itemData.currentValue = newValue
                }

                onCurrentFormatChanged: {
                    if (!Boolean(itemData)) {
                        return
                    }

                    itemData.currentFormat = currentFormat
                }
            }
        }

        Component {
            id: playbackBPMComp

            BPM {
                property var itemData: null

                value: Boolean(itemData) ? itemData.currentValue : 0

                enabled: Boolean(itemData) ? itemData.enabled : false

                onValueChangeRequested: function (newValue) {
                    if (!Boolean(itemData)) {
                        return
                    }

                    itemData.currentValue = newValue
                }
            }
        }

        Component {
            id: playbackSpeedComp

            PlaybackSpeed {
                property var itemData: null

                minValue: Boolean(itemData) ? itemData.minPercent : 0
                maxValue: Boolean(itemData) ? itemData.maxPercent : 100
                value: Boolean(itemData) ? itemData.percent : 100
                preservePitch: Boolean(itemData) ? itemData.preservePitch : false

                enabled: Boolean(itemData) ? itemData.enabled : false

                onValueChangeRequested: function (newValue) {
                    if (!Boolean(itemData)) {
                        return
                    }

                    itemData.percent = newValue
                }

                onPreservePitchChangeRequested: function (preserve) {
                    if (Boolean(itemData)) {
                        itemData.preservePitch = preserve
                    }
                }

                onStepUpRequested: {
                    if (Boolean(itemData)) {
                        itemData.stepUp()
                    }
                }

                onStepDownRequested: {
                    if (Boolean(itemData)) {
                        itemData.stepDown()
                    }
                }
            }
        }

        Component {
            id: playbackTimeSignatureComp

            TimeSignature {
                property var itemData: null

                upper: Boolean(itemData) ? itemData.upper : 0
                lower: Boolean(itemData) ? itemData.lower : 0

                enabled: Boolean(itemData) ? itemData.enabled : false

                onUpperChangeRequested: function (newValue) {
                    if (!Boolean(itemData)) {
                        return
                    }

                    itemData.upper = newValue
                }

                onLowerChangeRequested: function (newValue) {
                    if (!Boolean(itemData)) {
                        return
                    }

                    itemData.lower = newValue
                }
            }
        }

        Component {
            id: recordLevelComp

            RecordLevel {
                property var itemData: null

                width: 28
                height: width

                backgroundRadius: 2

                meterStyle: Boolean(itemData) ? itemData.meterStyle : PlaybackMeterStyle.Default

                icon: Boolean(itemData) ? itemData.icon : IconCode.NONE
                iconFont: ui.theme.iconsFont

                toolTipTitle: Boolean(itemData) ? itemData.title : ""
                toolTipDescription: Boolean(itemData) ? itemData.description : ""

                volumeLevel: Boolean(itemData) ? itemData.level : 0
                leftCurrentVolumePressure: Boolean(itemData) ? itemData.leftChannelPressure : 0
                leftCurrentRMS: Boolean(itemData) ? itemData.leftChannelRMS : -145
                rightCurrentVolumePressure: Boolean(itemData) ? itemData.rightChannelPressure : 0
                rightCurrentRMS: Boolean(itemData) ? itemData.rightChannelRMS : -145

                recordingChannelsCount: Boolean(itemData) ? itemData.recordingChannelsCount : 0

                isInputMonitoringOn: Boolean(itemData) ? itemData.isInputMonitoringOn : false
                isMicMeteringOn: Boolean(itemData) ? itemData.isMicMeteringOn : false

                enabled: Boolean(itemData) ? itemData.enabled : false

                onVolumeLevelChangeRequested: function (level) {
                    if (itemData) {
                        itemData.level = level
                    }
                }

                onIsInputMonitoringOnChangeRequested: function (enable) {
                    if (itemData) {
                        itemData.isInputMonitoringOn = enable
                    }
                }

                onIsMicMeteringOnChangeRequested: function (enable) {
                    if (itemData) {
                        itemData.isMicMeteringOn = enable
                    }
                }

                onIsPopupOpened: function (opened) {
                    if (itemData) {
                        itemData.listenMainAudioInput(opened)
                    }
                }
            }
        }

        Component {
            id: snapComp

            DropdownWithTitle {
                property var itemData: null

                width: 143
                height: 28

                //: Noun: label of the snapping control in the playback toolbar
                title: qsTrc("projectscene", "Snap")
                toggleAccessibleName: qsTrc("projectscene", "Snapping")
                dropdownAccessibleName: qsTrc("projectscene", "Snap to")

                current: Boolean(itemData) ? itemData.currentValue : ""
                model: Boolean(itemData) ? itemData.availableSnapTypes : null

                isOptionEnabled: Boolean(itemData) ? itemData.isSnapEnabled : false

                enabled: Boolean(itemData) ? itemData.enabled : false

                onIsOptionEnableChangeRequested: function (enabled) {
                    itemData.isSnapEnabled = enabled
                }

                onHandleMenuItem: function (itemId) {
                    itemData.handleMenuItem(itemId)
                }
            }
        }
    }

    FlatButton {
        id: customizeButton

        anchors.right: parent.right
        anchors.rightMargin: 12
        anchors.bottom: parent.bottom
        anchors.bottomMargin: 10

        width: 28
        height: width

        icon: IconCode.SETTINGS_COG
        iconFont: ui.theme.iconsFont
        //: Tooltip of the toolbar customization button
        toolTipTitle: qsTrc("projectscene", "Customize toolbar")
        toolTipDescription: qsTrc("projectscene", "Show/hide toolbar buttons")

        enabled: view.model.isEnabled

        navigation.panel: root.navigationPanel
        navigation.order: 10000
        navigation.accessible.name: qsTrc("projectscene", "Customize toolbar")

        onClicked: {
            customizePopup.toggleOpened()
        }

        PlaybackToolBarCustomisePopup {
            id: customizePopup

            anchorItem: !root.floating ? ui.rootItem : null
        }
    }
}
