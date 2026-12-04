/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick

import Muse.UiComponents

import Audacity.Effects
import Audacity.BuiltinEffects
import Audacity.BuiltinEffectsCollection

import "../dynamics/compressor"

BuiltinEffectBase {
    id: root

    //: Title of the Legacy Compressor effect dialog
    property string title: qsTrc("effects/legacycompressor", "Legacy Compressor")
    property bool isApplyAllowed: true

    width: rootColumn.width
    implicitHeight: rootColumn.height

    builtinEffectModel: {
        var model = LegacyCompressorViewModelFactory.createModel(root, root.instanceId)
        model.onCompressionCurveChanged.connect(compressionCurve.requestPaint)
        return model
    }

    numNavigationPanels: 3

    property NavigationPanel leftGridNavigationPanel: NavigationPanel {
        name: "LegacyCompressorLeftGrid"
        enabled: root.enabled && root.visible
        direction: NavigationPanel.Horizontal
        section: root.dialogView ? root.dialogView.navigationSection : null
        order: 1
    }

    property NavigationPanel rightGridNavigationPanel: NavigationPanel {
        name: "LegacyCompressorRightGrid"
        enabled: root.enabled && root.visible
        direction: NavigationPanel.Horizontal
        section: root.dialogView ? root.dialogView.navigationSection : null
        order: 2
    }

    property NavigationPanel optionsNavigationPanel: NavigationPanel {
        name: "LegacyCompressorOptions"
        enabled: root.enabled && root.visible
        direction: NavigationPanel.Horizontal
        section: root.dialogView ? root.dialogView.navigationSection : null
        order: 3
    }

    QtObject {
        id: prv

        readonly property int cardPadding: 16
        readonly property int cardRadius: 4
        readonly property int columnSpacing: 16
        readonly property int spacing: 24
        readonly property int curveWidth: 352
        readonly property int curveMinDb: -60
        readonly property int curveStepDb: 12
    }

    Column {
        id: rootColumn

        spacing: prv.columnSpacing

        Rectangle {
            width: row.width
            height: row.height

            radius: prv.cardRadius

            color: ui.theme.backgroundSecondaryColor
            border.color: ui.theme.strokeColor

            Row {
                id: row

                padding: prv.cardPadding
                spacing: prv.spacing

                Grid {
                    id: leftGrid

                    columns: 1
                    spacing: prv.spacing
                    horizontalItemAlignment: Grid.AlignHCenter

                    Repeater {
                        model: ["AttackTime", "ReleaseTime"]

                        delegate: SettingKnob {
                            required property string modelData
                            required property int index

                            navigationPanel: root.leftGridNavigationPanel
                            navigationOrder: index

                            isVertical: true
                            knobFirst: false
                            model: LegacyCompressorSettingModelFactory.createModel(root, root.instanceId, modelData)
                        }
                    }
                }

                Rectangle {
                    width: 1
                    height: leftGrid.height
                    color: ui.theme.strokeColor
                }

                Grid {
                    id: rightGrid

                    columns: 2
                    spacing: prv.spacing
                    horizontalItemAlignment: Grid.AlignHCenter

                    Repeater {
                        model: ["Threshold", "Ratio", "NoiseFloor"]

                        delegate: SettingKnob {
                            required property string modelData
                            required property int index

                            navigationPanel: root.rightGridNavigationPanel
                            navigationOrder: index

                            isVertical: true
                            knobFirst: false
                            model: {
                                var model = LegacyCompressorSettingModelFactory.createModel(root, root.instanceId, modelData)
                                model.onValueChanged.connect(compressionCurve.requestPaint)
                                return model
                            }
                        }
                    }
                }

                CompressionCurve {
                    id: compressionCurve

                    width: prv.curveWidth
                    height: leftGrid.height

                    min: prv.curveMinDb
                    step: prv.curveStepDb
                    model: root.builtinEffectModel
                }
            }
        }

        Row {
            spacing: prv.spacing

            Repeater {
                model: ["Normalize", "UsePeak"]

                delegate: CheckBox {
                    id: option

                    required property string modelData
                    required property int index

                    readonly property var settingModel: LegacyCompressorSettingModelFactory.createModel(root, root.instanceId, modelData)

                    Component.onCompleted: {
                        option.settingModel.init()
                    }

                    navigation.panel: root.optionsNavigationPanel
                    navigation.order: option.index

                    text: option.settingModel.title
                    checked: option.settingModel.value === 1
                    onClicked: {
                        option.settingModel.value = option.settingModel.value === 1 ? 0 : 1
                        option.settingModel.commitSettings()
                    }
                }
            }
        }
    }
}
