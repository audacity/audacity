/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

StyledDialogView {
    id: root

    property var trackId: -1

    title: qsTrc("projectscene", "Generate custom tone")
    contentWidth: 480
    contentHeight: 540
    closeOnEscape: true

    CustomToneModel {
        id: toneModel
    }

    QtObject {
        id: prv

        readonly property var sliderRows: [
            { label: qsTrc("projectscene", "2nd harmonic"), prop: "harmonic2", from: 0.0, to: 1.0, step: 0.01 },
            { label: qsTrc("projectscene", "3rd harmonic"), prop: "harmonic3", from: 0.0, to: 1.0, step: 0.01 },
            { label: qsTrc("projectscene", "4th harmonic"), prop: "harmonic4", from: 0.0, to: 1.0, step: 0.01 },
            { label: qsTrc("projectscene", "Attack (s)"), prop: "attack", from: 0.002, to: 0.35, step: 0.002 },
            { label: qsTrc("projectscene", "Sustain"), prop: "sustain", from: 0.05, to: 1.0, step: 0.01 },
            { label: qsTrc("projectscene", "Release (s)"), prop: "release", from: 0.01, to: 0.4, step: 0.005 },
            { label: qsTrc("projectscene", "Vibrato"), prop: "vibrato", from: 0.0, to: 1.0, step: 0.01 },
            { label: qsTrc("projectscene", "Chorus width"), prop: "unison", from: 0.0, to: 1.0, step: 0.01 }
        ]
    }

    ColumnLayout {
        anchors.fill: parent
        anchors.margins: 14
        spacing: 8

        RowLayout {
            Layout.fillWidth: true
            spacing: 8

            StyledTextLabel {
                Layout.preferredWidth: 92
                text: qsTrc("projectscene", "Name:")
            }

            TextInputField {
                Layout.fillWidth: true
                Layout.preferredHeight: 28
                currentText: toneModel.name
                onCurrentTextChanged: toneModel.name = currentText
            }

            // Color swatch picker shortcut (cycles palette on click)
            Rectangle {
                width: 26
                height: 26
                radius: 13
                color: toneModel.colorHex
                border.color: ui.theme.strokeColor
                border.width: 1

                MouseArea {
                    anchors.fill: parent
                    onClicked: {
                        const colors = ["#61d9a4", "#5b8ff9", "#f6bd16", "#e8684a", "#7262fd", "#ff9d4d", "#6dc8ec", "#f08bb4"]
                        const cur = colors.indexOf(toneModel.colorHex)
                        toneModel.colorHex = colors[(cur + 1) % colors.length]
                    }
                }
            }
        }

        Repeater {
            model: prv.sliderRows

            RowLayout {
                required property var modelData

                Layout.fillWidth: true
                spacing: 8

                StyledTextLabel {
                    Layout.preferredWidth: 92
                    text: modelData.label
                }

                StyledSlider {
                    Layout.fillWidth: true
                    from: modelData.from
                    to: modelData.to
                    stepSize: modelData.step
                    value: Number(toneModel[modelData.prop])
                    onMoved: toneModel[modelData.prop] = value
                }

                StyledTextLabel {
                    Layout.preferredWidth: 40
                    horizontalAlignment: Text.AlignRight
                    text: Number(toneModel[modelData.prop]).toFixed(2)
                }
            }
        }

        StyledTextLabel {
            color: ui.theme.fontSecondaryColor
            wrapMode: Text.WordWrap
            Layout.fillWidth: true
            text: qsTrc("projectscene", "Custom tones are synthesized procedurally and saved to your instruments folder. Use Generate random to discover new timbres and Audition to preview them.")
        }

        Item { Layout.fillHeight: true }

        RowLayout {
            Layout.fillWidth: true
            spacing: 8

            FlatButton {
                text: qsTrc("projectscene", "Generate random")
                buttonType: FlatButton.Horizontal
                minWidth: 24
                onClicked: toneModel.randomize()
            }

            FlatButton {
                text: qsTrc("projectscene", "Audition")
                buttonType: FlatButton.Horizontal
                minWidth: 24
                onClicked: toneModel.audition()
            }

            Item { Layout.fillWidth: true }

            FlatButton {
                text: qsTrc("projectscene", "Cancel")
                buttonType: FlatButton.Horizontal
                minWidth: 24
                onClicked: root.close()
            }

            FlatButton {
                text: qsTrc("projectscene", "Save & use")
                accentButton: true
                buttonType: FlatButton.Horizontal
                minWidth: 24
                onClicked: if (toneModel.saveAndApply(Number(root.trackId))) root.close()
            }
        }
    }
}
