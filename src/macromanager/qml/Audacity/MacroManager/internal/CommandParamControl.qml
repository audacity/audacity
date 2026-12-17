/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.UiComponents
import Audacity.MacroManager

Item {
    id: root

    property int type: CommandParamsModel.String
    property string label: ""
    property var value: null
    property var minValue: null
    property var maxValue: null
    property var options: []

    property NavigationPanel navigationPanel: null
    property int navigationOrderStart: 0

    signal valueEdited(var newValue)

    implicitHeight: column.implicitHeight

    QtObject {
        id: prv

        readonly property int labelSpacing: 6
        readonly property int fieldWidth: 200
        readonly property int textFieldWidth: 358
        readonly property int pathFieldWidth: 260
        readonly property int filePickerSpacing: 8
        // The timecode formatter rounds each value to a sample. This rate gives samples that are smaller than 1 ms, thus the rounding does not change the milliseconds.
        readonly property double timecodeSampleRate: 44100
        readonly property bool isToggle: root.type === CommandParamsModel.Boolean
        readonly property bool isFile: root.type === CommandParamsModel.FilePath
        readonly property bool isText: root.type === CommandParamsModel.String || root.type === CommandParamsModel.Array
    }

    ColumnLayout {
        id: column

        anchors.left: parent.left
        anchors.right: parent.right

        spacing: prv.labelSpacing

        StyledTextLabel {
            Layout.fillWidth: true

            visible: !prv.isToggle

            text: root.label
            horizontalAlignment: Text.AlignLeft
            wrapMode: Text.WordWrap
        }

        Loader {
            Layout.fillWidth: prv.isToggle
            Layout.preferredWidth: prv.isToggle || prv.isFile ? -1 : prv.isText ? prv.textFieldWidth : prv.fieldWidth

            sourceComponent: {
                switch (root.type) {
                case CommandParamsModel.Boolean:
                    return toggleControl
                case CommandParamsModel.Enum:
                case CommandParamsModel.Choice:
                    return dropdownControl
                case CommandParamsModel.Integer:
                case CommandParamsModel.Float:
                    return numericControl
                case CommandParamsModel.Time:
                    return timeControl
                case CommandParamsModel.FilePath:
                    return fileControl
                default:
                    return textControl
                }
            }
        }
    }

    Component {
        id: toggleControl

        CheckBox {
            navigation.panel: root.navigationPanel
            navigation.order: root.navigationOrderStart
            navigation.accessible.name: root.label

            text: root.label
            checked: root.value

            onClicked: {
                root.valueEdited(!checked)
            }
        }
    }

    Component {
        id: dropdownControl

        StyledDropdown {
            id: dropdown

            navigation.panel: root.navigationPanel
            navigation.order: root.navigationOrderStart
            navigation.accessible.name: root.label + (dropdown.displayText ? ": " + dropdown.displayText : "")

            model: root.options
            currentIndex: dropdown.indexOfValue(root.value)

            onActivated: function (index, value) {
                root.valueEdited(value)
            }
        }
    }

    Component {
        id: numericControl

        IncrementalPropertyControl {
            navigation.panel: root.navigationPanel
            navigation.order: root.navigationOrderStart
            navigation.accessible.name: root.label

            currentValue: root.value
            minValue: root.minValue
            maxValue: root.maxValue
            decimals: root.type === CommandParamsModel.Float ? 2 : 0
            step: 1

            onValueEdited: function (newValue) {
                root.valueEdited(newValue)
            }
        }
    }

    Component {
        id: timeControl

        RowLayout {
            spacing: 0

            Timecode {
                Layout.alignment: Qt.AlignVCenter

                navigation.panel: root.navigationPanel
                navigation.order: root.navigationOrderStart
                accessibleName: root.label + ": "

                value: root.value
                mode: TimecodeModeSelector.TimePoint
                currentFormatStr: qsTrc("uicomponents", "hh:mm:ss + milliseconds")
                sampleRate: prv.timecodeSampleRate
                showMenu: false

                onValueChangeRequested: function (newValue) {
                    root.valueEdited(newValue)
                }
            }

            Item {
                Layout.fillWidth: true
            }
        }
    }

    Component {
        id: fileControl

        FilePicker {
            navigation: root.navigationPanel
            navigationRowOrderStart: root.navigationOrderStart
            pathFieldTitle: root.label
            pathFieldWidth: prv.pathFieldWidth
            spacing: prv.filePickerSpacing

            buttonType: FlatButton.Horizontal
            buttonOrientation: Qt.Horizontal

            path: root.value
            pickerType: FilePicker.PickerType.File

            onPathEdited: function (newPath) {
                root.valueEdited(newPath)
            }
        }
    }

    Component {
        id: textControl

        TextInputField {
            id: textField

            navigation.panel: root.navigationPanel
            navigation.order: root.navigationOrderStart
            navigation.accessible.name: root.label + ": " + (textField.currentText || "")

            currentText: root.value

            onTextChanged: function (newTextValue) {
                root.valueEdited(newTextValue)
            }
        }
    }
}
