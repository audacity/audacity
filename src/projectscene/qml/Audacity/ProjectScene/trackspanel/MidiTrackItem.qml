import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

import "audio"

TrackItem {
    id: root

    signal openPianoRollRequested

    headerTrailingControlsComponent: Component {
        RowLayout {
            opacity: root.collapsed ? 1 : 0
            visible: opacity !== 0

            spacing: 4

            FlatToggleButton {
                Layout.preferredWidth: 20
                Layout.preferredHeight: 20

                icon: IconCode.MUTE
                checked: Boolean(root.item) ? root.item.muted : false
                navigation.enabled: !root.collapsed
                onToggled: {
                    if (Boolean(root.item)) {
                        root.item.muted = !checked
                    }
                }
            }

            FlatToggleButton {
                Layout.preferredWidth: 20
                Layout.preferredHeight: 20

                icon: IconCode.SOLO
                checked: Boolean(root.item) ? root.item.solo : false
                navigation.enabled: !root.collapsed
                onToggled: {
                    if (Boolean(root.item)) {
                        root.item.solo = !checked
                    }
                }
            }
        }
    }

    extraControlsComponent: Component {
        ColumnLayout {
            spacing: 4

            RowLayout {
                id: controlsRow

                Layout.fillWidth: true
                spacing: 8

                opacity: root.collapsed ? 0 : 1
                visible: opacity !== 0

                PanKnob {
                    id: panKnob
                    value: Boolean(root.item) ? root.item.pan : 0
                    navigation.panel: root.headerNavigationPanel
                    navigation.order: root.extraControlsNavigationStart
                    navigation.enabled: !root.collapsed

                    onNewPanRequested: function (newValue, completed) {
                        if (Boolean(root.item)) {
                            root.item.setPan(newValue, completed)
                        }
                    }
                }

                VolumeSlider {
                    id: volumeSlider
                    value: Boolean(root.item) ? root.item.volumeLevel : 0
                    navigation.panel: root.headerNavigationPanel
                    navigation.order: panKnob.navigation.order + 1
                    navigation.enabled: !root.collapsed

                    onNewVolumeRequested: function (newValue, completed) {
                        if (Boolean(root.item)) {
                            root.item.setVolumeLevel(newValue, completed)
                        }
                    }
                }

                FlatToggleButton {
                    id: muteButton
                    Layout.preferredWidth: 20
                    Layout.preferredHeight: 20
                    icon: IconCode.MUTE
                    checked: Boolean(root.item) ? root.item.muted : false
                    navigation.panel: root.headerNavigationPanel
                    navigation.order: volumeSlider.navigation.order + 1
                    navigation.enabled: !root.collapsed
                    navigation.accessible.name: qsTrc("projectscene", "Mute")
                    onToggled: {
                        if (Boolean(root.item)) {
                            root.item.muted = !checked
                        }
                    }
                }

                FlatToggleButton {
                    id: soloButton
                    Layout.preferredWidth: 20
                    Layout.preferredHeight: 20
                    icon: IconCode.SOLO
                    checked: Boolean(root.item) ? root.item.solo : false
                    navigation.panel: root.headerNavigationPanel
                    navigation.order: muteButton.navigation.order + 1
                    navigation.enabled: !root.collapsed
                    navigation.accessible.name: qsTrc("projectscene", "Solo")
                    onToggled: {
                        if (Boolean(root.item)) {
                            root.item.solo = !checked
                        }
                    }
                }
            }

            FlatButton {
                id: pianoRollButton

                Layout.fillWidth: true
                Layout.preferredHeight: 24

                text: qsTrc("projectscene", "Piano roll")
                toolTipDescription: qsTrc("projectscene", "Opens bottom piano roll panel")

                opacity: controlsRow.visible && root.height > root.mapFromItem(this, 0, height + bottomSeparatorHeight).y ? 1 : 0
                visible: opacity !== 0

                navigation.panel: root.headerNavigationPanel
                navigation.order: volumeSlider.navigation.order + 3
                navigation.enabled: opacity !== 0

                onClicked: {
                    if (Boolean(root.item)) {
                        root.item.openPianoRoll()
                    }
                    root.openPianoRollRequested()
                }
            }

            FlatButton {
                id: instrumentButton

                Layout.fillWidth: true
                Layout.preferredHeight: 24

                buttonType: FlatButton.Horizontal
                margins: 8
                minWidth: 24

                text: Boolean(root.item) ? root.item.instrumentName : qsTrc("projectscene", "Instrument")
                toolTipDescription: qsTrc("projectscene", "Select software instrument: %1").arg(text)

                orientation: Qt.Horizontal

                contentItem: Component {
                    Row {
                        spacing: 6
                        width: implicitWidth

                        Rectangle {
                            width: 8
                            height: 8
                            radius: 4
                            color: Boolean(root.item) ? root.item.instrumentColor : "transparent"
                            border.width: 1
                            border.color: ui.theme.strokeColor
                            anchors.verticalCenter: parent.verticalCenter
                        }

                        StyledTextLabel {
                            text: instrumentButton.text
                            font: instrumentButton.textFont
                            elide: Text.ElideRight
                            anchors.verticalCenter: parent.verticalCenter
                        }
                    }
                }

                opacity: controlsRow.visible && root.height > root.mapFromItem(this, 0, height + bottomSeparatorHeight).y ? 1 : 0
                visible: opacity !== 0

                navigation.panel: root.headerNavigationPanel
                navigation.order: pianoRollButton.navigation.order + 1
                navigation.enabled: opacity !== 0

                onClicked: {
                    if (!Boolean(root.item)) {
                        return
                    }
                    instrumentMenuModel.load()
                    const p = instrumentButton.mapToItem(instrumentMenuLoader.parent, 0, instrumentButton.height + 2)
                    instrumentMenuLoader.show(Qt.point(p.x, p.y), instrumentMenuModel.items)
                }

                Component.onCompleted: {
                    root.extraControlsNavigationEnd = Qt.binding(function () {
                        return instrumentButton.navigation.order
                    })
                }
            }
        }
    }

    InstrumentMenuModel {
        id: instrumentMenuModel
        trackItem: root.item
    }

    ContextMenuLoader {
        id: instrumentMenuLoader

        onHandleMenuItem: function (itemId) {
            instrumentMenuModel.handleMenuItem(itemId)
        }
    }
}
