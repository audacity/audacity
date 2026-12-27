/*
* Audacity: A Digital Audio Editor
*/
import QtQuick
import QtQuick.Window

import Muse.UiComponents

import Audacity.Video

Window {
    id: root

    required property var panelScreen

    signal closeRequested

    screen: Qt.application.screens.find(s => s.virtualX === panelScreen.virtualX && s.virtualY === panelScreen.virtualY) ?? null
    x: panelScreen.virtualX
    y: panelScreen.virtualY
    width: panelScreen.width
    height: panelScreen.height
    flags: Qt.Window | Qt.FramelessWindowHint
    color: "black"
    title: qsTrc("video", "Video")

    Component.onCompleted: {
        root.showFullScreen()
        root.requestActivate()
    }

    onClosing: root.closeRequested()

    VideoSurfaceItem {
        id: surface

        anchors.fill: parent
        focus: true

        Keys.onShortcutOverride: event => event.accepted = event.key === Qt.Key_Escape
        Keys.onEscapePressed: root.closeRequested()

        StyledTextLabel {
            anchors.centerIn: parent
            visible: surface.outOfRange
            text: qsTrc("video", "No video at this position")
            color: "white"
        }

        MouseArea {
            anchors.fill: parent
            onDoubleClicked: root.closeRequested()
        }
    }
}
