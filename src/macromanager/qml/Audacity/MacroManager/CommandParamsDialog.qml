/*
* Audacity: A Digital Audio Editor
*/
pragma ComponentBehavior: Bound

import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.MacroManager

import "internal"

StyledDialogView {
    id: root

    property string command: ""
    property var params: ({})

    contentWidth: prv.contentWidth
    margins: prv.margins

    QtObject {
        id: prv

        readonly property int contentWidth: 358
        readonly property int margins: 16
        readonly property int rowsSpacing: 12
        readonly property int columnsSpacing: 16
        readonly property int halfWidth: (contentWidth - columnsSpacing) / 2
        readonly property int itemSpacing: 8
        readonly property int buttonsTopMargin: 32
        readonly property int buttonWidth: 64
        readonly property int buttonHeight: 28
        readonly property int buttonsNavigationOrder: 1000

        function confirm() {
            root.ret = {
                errcode: 0,
                value: paramsModel.params()
            }
            root.hide()
        }
    }

    CommandParamsModel {
        id: paramsModel
    }

    Component.onCompleted: {
        paramsModel.load(root.command, root.params)
    }

    ColumnLayout {
        id: content

        width: parent.width

        spacing: 0

        GridLayout {
            Layout.fillWidth: true

            columns: 2
            columnSpacing: prv.columnsSpacing
            rowSpacing: prv.rowsSpacing

            Repeater {
                model: paramsModel

                delegate: RowLayout {
                    id: row

                    required property int index
                    required property string key
                    required property string description
                    required property int type
                    required property var min
                    required property var max
                    required property var value
                    required property var options
                    required property bool optional
                    required property bool included
                    required property bool halfWidth
                    required property int decimals

                    property NavigationPanel navigationPanel: NavigationPanel {
                        name: "CommandParam" + row.index
                        direction: NavigationPanel.Horizontal
                        section: root.navigationSection
                        order: row.index + 1
                        accessible.name: row.description.length > 0 ? row.description : row.key
                    }

                    Layout.columnSpan: row.halfWidth ? 1 : 2
                    Layout.preferredWidth: row.halfWidth ? prv.halfWidth : prv.contentWidth

                    spacing: prv.itemSpacing

                    CheckBox {
                        id: includedCheckBox

                        Layout.alignment: Qt.AlignTop

                        visible: row.optional
                        checked: row.included

                        navigation.panel: row.navigationPanel
                        navigation.order: 0
                        navigation.enabled: visible
                        navigation.accessible.name: row.description.length > 0 ? row.description : row.key

                        onClicked: {
                            paramsModel.setIncluded(row.index, !checked)
                        }
                    }

                    CommandParamControl {
                        Layout.fillWidth: true

                        enabled: row.included

                        type: row.type
                        label: row.description.length > 0 ? row.description : row.key
                        value: row.value
                        minValue: row.min
                        maxValue: row.max
                        options: row.options
                        decimals: row.decimals

                        navigationPanel: row.navigationPanel
                        navigationOrderStart: includedCheckBox.navigation.order + 1

                        onValueEdited: function (newValue) {
                            paramsModel.setValue(row.index, newValue)
                        }
                    }
                }
            }
        }

        ButtonBox {
            id: buttons

            Layout.fillWidth: true
            Layout.topMargin: prv.buttonsTopMargin

            navigationPanel.section: root.navigationSection
            navigationPanel.order: prv.buttonsNavigationOrder

            FlatButton {
                Layout.preferredWidth: prv.buttonWidth
                Layout.preferredHeight: prv.buttonHeight

                text: qsTrc("global", "Cancel")
                buttonRole: ButtonBoxModel.RejectRole
                buttonId: ButtonBoxModel.Cancel

                onClicked: {
                    root.reject()
                }
            }

            FlatButton {
                Layout.preferredWidth: prv.buttonWidth
                Layout.preferredHeight: prv.buttonHeight

                text: qsTrc("macromanager", "Confirm")
                buttonRole: ButtonBoxModel.AcceptRole
                buttonId: ButtonBoxModel.CustomButton + 1
                accentButton: true

                onClicked: {
                    prv.confirm()
                }
            }
        }
    }
}
