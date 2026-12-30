/*
* Audacity: A Digital Audio Editor
*/
import QtQuick 2.15
import QtQuick.Controls 2.15
import QtQuick.Layouts 1.15

import Muse.Ui 1.0
import Muse.UiComponents

import Audacity.UiComponents 1.0

RowLayout {
    id: root

    property var model: null

    property bool showMenu: true
    property int backgroundLeftRadius: 3
    property Border border: Border {}
    property int arrowSpacing: 1
    property color textColor: ui.theme.fontSecondaryColor
    property color backgroundColor: ui.theme.backgroundQuarternaryColor

    property NavigationControl navigation: NavigationControl {
        property bool triggerLocked: false

        name: "NumericViewItem"
        enabled: root.enabled && root.visible

        accessible.role: MUAccessible.Information
        accessible.name: accessibleName + (model ? model.valueString : "")

        onTriggered: {
            if (triggerLocked) {
                return
            }

            prv.isFieldsNavigationEnabled = true

            var item = repeater.itemAt(0)
            if (item) {
                root.model.currentEditedFieldIndex = 0
            }
        }
    }
    property alias navigationColumnEnd: menuBtn.navigation.column
    property alias navigationRow: menuBtn.navigation.row

    property string accessibleName: ""

    property string title: ""
    readonly property real fieldsX: row.x
    readonly property real editableFieldsWidth: {
        let result = 0
        for (let i = 0; i < repeater.count; ++i) {
            const field = repeater.itemAt(i)
            if (field && field.isEditable) {
                result += field.width
            }
        }
        return result
    }

    signal valueChangeRequested(var newValue)
    signal valueEditingFinished
    signal fieldDoubleClicked

    spacing: root.arrowSpacing

    Component.onCompleted: {
        root.model.visualItem = root
    }

    Connections {
        target: root.model
        function onValueChanged() {
            root.valueChangeRequested(value)
        }

        function onEditingFinished() {
            root.navigation.triggerLocked = true
            root.navigation.requestActive()
            root.navigation.triggerLocked = false

            prv.isFieldsNavigationEnabled = false

            root.valueEditingFinished()
        }
    }

    QtObject {
        id: prv

        property bool isFieldsNavigationEnabled: false
    }

    RoundedRectangle {
        Layout.preferredWidth: contentItem.width
        Layout.fillHeight: true

        implicitHeight: 28

        z: root.navigation.highlight ? 1 : 0

        topLeftRadius: root.backgroundLeftRadius
        bottomLeftRadius: root.backgroundLeftRadius

        border: root.border
        color: root.backgroundColor

        Item {
            id: contentItem

            property int margin: 6
            property int titleSpacing: 4

            width: row.x + row.width + margin
            height: parent.height

            StyledTextLabel {
                id: titleLabel

                anchors.left: parent.left
                anchors.leftMargin: parent.margin
                anchors.verticalCenter: parent.verticalCenter

                visible: root.title.length > 0

                text: root.title
                font: ui.theme.tabBoldFont
                color: root.textColor
                opacity: 0.75 * (root.enabled ? 1.0 : ui.theme.itemOpacityDisabled)
            }

            Row {
                id: row

                anchors.left: titleLabel.visible ? titleLabel.right : parent.left
                anchors.leftMargin: titleLabel.visible ? parent.titleSpacing : parent.margin
                anchors.top: parent.top
                anchors.bottom: parent.bottom

                spacing: 0

                Repeater {
                    id: repeater

                    model: root.model

                    delegate: NumericField {
                        height: row.height
                        value: symbol

                        isSelected: model.index !== -1 && model.index === root.model.currentEditedFieldIndex

                        isEditable: editable

                        color: root.textColor
                        enabled: root.enabled

                        navigation.panel: root.navigation.panel
                        navigation.enabled: prv.isFieldsNavigationEnabled
                        navigation.row: root.navigation.row
                        navigation.column: root.navigation.column + 1 + model.index

                        navigation.onNavigationEvent: function (event) {
                            if (event.type === NavigationEvent.Escape) {
                                prv.isFieldsNavigationEnabled = false

                                root.navigation.navigationEvent(event)
                                event.accepted = true
                            }
                        }

                        onIsSelectedChanged: {
                            if (isSelected && !navigation.active) {
                                navigation.requestActive()
                            }
                        }

                        onClicked: {
                            root.model.currentEditedFieldIndex = model.index
                        }

                        onDoubleClicked: {
                            root.fieldDoubleClicked()
                        }
                    }
                }

                StyledTextLabel {
                    id: unitLabel

                    visible: !isEmpty
                    height: row.height
                    width: Math.max(implicitWidth, Math.ceil(unitMetrics.advanceWidth) + leftPadding)
                    leftPadding: 3
                    horizontalAlignment: Text.AlignLeft

                    text: root.model ? root.model.unit : ""
                    font: ui.theme.tabBoldFont
                    color: root.textColor
                    opacity: 0.75 * (root.enabled ? 1.0 : ui.theme.itemOpacityDisabled)

                    TextMetrics {
                        id: unitMetrics
                        font: unitLabel.font
                        text: root.model ? root.model.unitAtZero : ""
                    }
                }
            }
        }

        DualFocusBorder {
            navigationCtrl: root.navigation
            outerColor: root.textColor
            radius: root.backgroundLeftRadius
        }
    }

    ArrowMenuButton {
        id: menuBtn

        Layout.preferredWidth: 16
        Layout.fillHeight: true

        menuModel: root.model.availableFormats

        border: root.border
        backgroundColor: root.backgroundColor
        iconColor: root.textColor
        visible: root.showMenu

        navigation.panel: root.navigation.panel
        navigation.row: root.navigation.row
        navigation.column: root.navigation.column + 1 + repeater.count + 1

        onHandleMenuItem: function (itemId) {
            root.model.currentFormat = parseInt(itemId)
        }
    }
}
