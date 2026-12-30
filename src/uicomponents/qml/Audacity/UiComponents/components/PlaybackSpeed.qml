/*
* Audacity: A Digital Audio Editor
*/
import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.UiComponents

import "internal"

Item {
    id: root

    property alias value: speedModel.value
    property alias minValue: speedModel.minValue
    property alias maxValue: speedModel.maxValue
    property alias navigation: optionsButton.navigation
    property bool preservePitch: false

    signal valueChangeRequested(var newValue)
    signal preservePitchChangeRequested(bool preserve)
    signal stepUpRequested
    signal stepDownRequested

    implicitWidth: row.implicitWidth
    implicitHeight: numericView.implicitHeight

    width: implicitWidth
    height: implicitHeight

    function editWholeValue() {
        speedModel.currentEditedFieldIndex = -1
        editorLoader.active = true
    }

    PlaybackSpeedModel {
        id: speedModel

        onValueChanged: {
            root.valueChangeRequested(value)
        }
    }

    onEnabledChanged: {
        if (!enabled) {
            optionsPopup.close()
        }
    }

    RowLayout {
        id: row

        anchors.fill: parent

        spacing: 1

        FlatButton {
            id: optionsButton

            Layout.fillHeight: true

            z: navigation.highlight ? 1 : 0

            margins: 6

            navigation.name: "PlaybackSpeedOptionsButton"
            //: Screen reader name for the Speed button, which opens the option to preserve pitch at different playback speeds.
            navigation.accessible.name: qsTrc("au/uicomponents", "Playback speed options")

            contentItem: Row {
                spacing: 4

                StyledTextLabel {
                    anchors.verticalCenter: parent.verticalCenter

                    //: Short button label beside the playback speed percentage on the toolbar.
                    text: qsTrc("au/uicomponents", "Speed")
                    font: ui.theme.tabBoldFont
                    color: ui.theme.fontSecondaryColor
                    opacity: 0.75
                }

                StyledIconLabel {
                    anchors.verticalCenter: parent.verticalCenter

                    iconCode: IconCode.SMALL_ARROW_DOWN
                    color: ui.theme.fontSecondaryColor
                }
            }

            backgroundItem: RoundedRectangle {
                id: optionsButtonBackground

                topLeftRadius: 3
                bottomLeftRadius: 3

                color: ui.theme.backgroundQuarternaryColor

                DualFocusBorder {
                    navigationCtrl: optionsButton.navigation
                }

                states: [
                    State {
                        name: "PRESSED"
                        when: optionsButton.mouseArea.pressed

                        PropertyChanges {
                            target: optionsButtonBackground
                            opacity: ui.theme.buttonOpacityHit
                        }
                    },
                    State {
                        name: "HOVERED"
                        when: optionsButton.mouseArea.containsMouse && !optionsButton.mouseArea.pressed

                        PropertyChanges {
                            target: optionsButtonBackground
                            opacity: ui.theme.buttonOpacityHover
                        }
                    }
                ]
            }

            onClicked: function (mouse) {
                if (optionsPopup.isOpened) {
                    optionsPopup.close()
                } else {
                    optionsPopup.open()
                }
            }

            PlaybackSpeedPopup {
                id: optionsPopup

                preservePitch: root.preservePitch

                onPreservePitchChangeRequested: function (preserve) {
                    root.preservePitchChangeRequested(preserve)
                }
            }
        }

        NumericView {
            id: numericView

            Layout.fillHeight: true

            showMenu: false
            backgroundLeftRadius: 0
            //: Screen reader label for the speed display and input field. The display adds the percentage, for example 100%.
            accessibleName: qsTrc("au/uicomponents", "Playback speed") + " "

            model: speedModel

            navigation.panel: optionsButton.navigation.panel
            navigation.row: optionsButton.navigation.row
            navigation.column: optionsButton.navigation.column + 1

            onFieldDoubleClicked: {
                root.editWholeValue()
            }

            ColumnLayout {
                id: arrows

                Layout.preferredWidth: 16
                Layout.preferredHeight: numericView.height

                spacing: 1

                ArrowButton {
                    id: upButton

                    Layout.fillWidth: true
                    Layout.fillHeight: true

                    isDown: false
                    bottomRightRadius: 0

                    navigation.name: "PlaybackSpeedArrowUpButton"
                    navigation.panel: numericView.navigation.panel
                    navigation.row: numericView.navigation.row
                    navigation.column: numericView.navigationColumnEnd + 1
                    //: Screen reader name for the up arrow button. It selects the next higher playback speed preset.
                    navigation.accessible.name: qsTrc("au/uicomponents", "Increase playback speed")

                    onClicked: function (mouse) {
                        root.stepUpRequested()
                    }
                }

                ArrowButton {
                    Layout.fillWidth: true
                    Layout.fillHeight: true
                    Layout.alignment: Qt.AlignBottom

                    isDown: true
                    topRightRadius: 0

                    navigation.name: "PlaybackSpeedArrowDownButton"
                    navigation.panel: numericView.navigation.panel
                    navigation.row: numericView.navigation.row
                    navigation.column: upButton.navigation.column + 1
                    //: Screen reader name for the down arrow button. It selects the next lower playback speed preset.
                    navigation.accessible.name: qsTrc("au/uicomponents", "Decrease playback speed")

                    onClicked: function (mouse) {
                        root.stepDownRequested()
                    }
                }
            }
        }
    }

    Loader {
        id: editorLoader

        anchors.left: parent.left
        anchors.leftMargin: numericView.x + numericView.fieldsX
        anchors.top: parent.top
        anchors.bottom: parent.bottom
        width: numericView.editableFieldsWidth

        active: false

        sourceComponent: TextInputField {
            id: editor

            property bool discard: false
            property string editedText: currentText

            currentText: Math.round(speedModel.value).toString()

            maximumLength: 3
            textSidePadding: 0
            textHorizontalAlignment: Qt.AlignHCenter

            background.color: "#C3DCFD"
            background.border.width: 0
            background.radius: 0

            inputField.color: "#000000"
            inputField.selectionColor: ui.theme.accentColor
            inputField.selectedTextColor: "#FFFFFF"
            inputField.font: Qt.font({
                family: ui.theme.tabBoldFont.family,
                pixelSize: ui.theme.tabBoldFont.pixelSize
            })

            validator: IntInputValidator {
                top: speedModel.maxValue
                bottom: 0
            }

            navigation.panel: numericView.navigation.panel
            navigation.row: numericView.navigation.row
            navigation.column: numericView.navigation.column
            navigation.accessible.name: qsTrc("au/uicomponents", "Playback speed")

            Component.onCompleted: {
                ensureActiveFocus()
            }

            onTextEdited: function (newTextValue) {
                editedText = newTextValue
            }

            onEscaped: {
                discard = true
            }

            onActiveFocusChanged: {
                if (activeFocus) {
                    Qt.callLater(function () {
                        inputField.selectAll()
                    })
                    return
                }

                const percent = parseInt(editedText)
                if (!discard && !isNaN(percent)) {
                    root.valueChangeRequested(Math.max(speedModel.minValue, Math.min(percent, speedModel.maxValue)))
                }

                Qt.callLater(function () {
                    editorLoader.active = false
                })
            }
        }
    }
}
