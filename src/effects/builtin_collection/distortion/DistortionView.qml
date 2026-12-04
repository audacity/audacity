import QtQuick
import QtQuick.Layouts

import Muse.UiComponents

import Audacity.Effects
import Audacity.BuiltinEffects
import Audacity.BuiltinEffectsCollection

BuiltinEffectBase {
    id: root

    //: Title of the Distortion effect dialog
    property string title: qsTrc("effects/distortion", "Distortion")
    property bool isApplyAllowed: true

    width: prv.contentWidth
    implicitHeight: column.implicitHeight

    builtinEffectModel: DistortionViewModelFactory.createModel(root, root.instanceId)
    property alias distortion: root.builtinEffectModel

    numNavigationPanels: 2

    property NavigationPanel typeNavigationPanel: NavigationPanel {
        name: "DistortionType"
        enabled: root.enabled && root.visible
        direction: NavigationPanel.Horizontal
        section: root.dialogView ? root.dialogView.navigationSection : null
        order: 1
    }

    property NavigationPanel knobsNavigationPanel: NavigationPanel {
        name: "DistortionKnobs"
        enabled: root.enabled && root.visible
        direction: NavigationPanel.Horizontal
        section: root.dialogView ? root.dialogView.navigationSection : null
        order: 2
    }

    QtObject {
        id: prv

        readonly property int contentWidth: 560
        readonly property int narrowRowSpacing: 16
        readonly property int rowSpacing: 24
        readonly property int columnSpacing: 32
        readonly property int cardRadius: 4
        readonly property int knobRadius: 24
    }

    ColumnLayout {
        id: column

        width: parent.width
        spacing: prv.rowSpacing

        RowLayout {
            Layout.fillWidth: true

            spacing: prv.narrowRowSpacing

            StyledTextLabel {
                //: Label of the Distortion effect dropdown that selects the kind of distortion
                text: qsTrc("effects/distortion", "Distortion type")
            }

            StyledDropdown {
                Layout.fillWidth: true

                navigation.panel: root.typeNavigationPanel
                navigation.order: 0
                //: Accessible name of the Distortion effect dropdown that selects the kind of distortion
                navigation.accessible.name: qsTrc("effects/distortion", "Distortion type")

                model: distortion.types
                currentIndex: distortion.type

                onActivated: function (index, value) {
                    distortion.type = index
                    distortion.commitSettings()
                }
            }
        }

        CheckBox {
            id: dcBlock

            readonly property var settingModel: DistortionSettingModelFactory.createModel(root, root.instanceId, "DC Block")

            Component.onCompleted: {
                dcBlock.settingModel.init()
            }

            navigation.panel: root.typeNavigationPanel
            navigation.order: 1

            enabled: distortion.dcBlockUsed

            text: dcBlock.settingModel.title
            checked: dcBlock.settingModel.value === 1
            onClicked: {
                dcBlock.settingModel.value = dcBlock.settingModel.value === 1 ? 0 : 1
                dcBlock.settingModel.commitSettings()
            }
        }

        RoundedRectangle {
            Layout.fillWidth: true
            Layout.preferredHeight: knobsRow.implicitHeight + 2 * prv.columnSpacing

            color: ui.theme.backgroundSecondaryColor

            border.color: ui.theme.strokeColor
            border.width: 1

            radius: prv.cardRadius

            RowLayout {
                id: knobsRow

                anchors.left: parent.left
                anchors.right: parent.right
                anchors.top: parent.top
                anchors.leftMargin: prv.rowSpacing
                anchors.rightMargin: prv.rowSpacing
                anchors.topMargin: prv.columnSpacing

                spacing: 0

                Repeater {
                    model: distortion.knobs

                    delegate: SettingKnob {
                        required property var modelData
                        required property int index

                        Layout.fillWidth: true
                        Layout.preferredWidth: 1

                        navigationPanel: root.knobsNavigationPanel
                        navigationOrder: index

                        isVertical: true
                        radius: prv.knobRadius
                        model: modelData
                    }
                }
            }
        }
    }
}
