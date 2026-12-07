import QtQuick
import QtQuick.Layouts

import Muse.UiComponents

import Audacity.Effects
import Audacity.BuiltinEffects
import Audacity.BuiltinEffectsCollection

BuiltinEffectBase {
    id: root

    //: Title of the Wahwah effect dialog
    property string title: qsTrc("effects/wahwah", "Wahwah")
    property bool isApplyAllowed: true

    implicitWidth: column.implicitWidth
    implicitHeight: column.implicitHeight + prv.focusBorderSpace

    builtinEffectModel: BuiltinEffectModelFactory.createModel(root, root.instanceId)
    numNavigationPanels: 2

    property NavigationPanel mainNavigationPanel: NavigationPanel {
        name: "WahWahMain"
        enabled: root.enabled && root.visible
        direction: NavigationPanel.Horizontal
        section: root.dialogView ? root.dialogView.navigationSection : null
        order: 1
    }

    property NavigationPanel secondaryNavigationPanel: NavigationPanel {
        name: "WahWahSecondary"
        enabled: root.enabled && root.visible
        direction: NavigationPanel.Horizontal
        section: root.dialogView ? root.dialogView.navigationSection : null
        order: 2
    }

    QtObject {
        id: prv

        readonly property int narrowRowSpacing: 16
        readonly property int rowSpacing: 24
        readonly property int columnSpacing: 32
        readonly property int cardRadius: 4
        readonly property int knobRadius: 24
        readonly property real focusBorderSpace: ui.theme.navCtrlBorderWidth
    }

    ColumnLayout {
        id: column

        width: parent.width
        spacing: prv.rowSpacing

        RoundedRectangle {
            Layout.fillWidth: true
            Layout.preferredWidth: mainRow.implicitWidth + 2 * prv.rowSpacing
            Layout.preferredHeight: mainRow.implicitHeight + 2 * prv.columnSpacing

            color: ui.theme.backgroundSecondaryColor

            border.color: ui.theme.strokeColor
            border.width: 1

            radius: prv.cardRadius

            RowLayout {
                id: mainRow

                anchors.centerIn: parent

                spacing: prv.columnSpacing

                Repeater {
                    model: ["Depth", "Resonance", "Offset"]

                    delegate: SettingKnob {
                        required property string modelData
                        required property int index

                        navigationPanel: root.mainNavigationPanel
                        navigationOrder: index

                        isVertical: true
                        radius: prv.knobRadius
                        model: WahWahSettingModelFactory.createModel(root, root.instanceId, modelData)
                    }
                }
            }
        }

        RowLayout {
            Layout.fillWidth: true

            spacing: prv.rowSpacing

            ColumnLayout {
                Layout.fillWidth: true

                spacing: prv.narrowRowSpacing

                Repeater {
                    model: ["Freq", "Phase"]

                    delegate: SettingKnob {
                        required property string modelData
                        required property int index

                        Layout.fillWidth: true

                        navigationPanel: root.secondaryNavigationPanel
                        navigationOrder: index

                        model: WahWahSettingModelFactory.createModel(root, root.instanceId, modelData)
                    }
                }
            }

            SeparatorLine {}

            SettingKnob {
                Layout.fillWidth: true
                Layout.alignment: Qt.AlignTop

                navigationPanel: root.secondaryNavigationPanel
                navigationOrder: 2

                model: WahWahSettingModelFactory.createModel(root, root.instanceId, "Gain")
            }
        }
    }
}
