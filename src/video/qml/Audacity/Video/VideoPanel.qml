/*
* Audacity: A Digital Audio Editor
*/
import QtQuick
import QtQuick.Layouts
import QtQuick.Window

import Muse.Ui
import Muse.UiComponents

import Audacity.Video

Item {
    id: root

    property alias navigationSection: navPanel.section
    property alias navigationOrderStart: navPanel.order

    function placeUndockedWindow(area, isFirst) {
        const window = root.Window.window
        if (window && (isFirst || window.height >= area.height)) {
            placementTimer.area = area
            placementTimer.settledCount = 0
            placementTimer.restart()
            placementTimeout.restart()
        }
    }

    function fittedPictureSize(maxWidth, maxHeight) {
        const height = Math.min(maxHeight, maxWidth / model.videoAspect)
        return Qt.size(height * model.videoAspect, height)
    }

    function toggleFullScreen() {
        fullScreenLoader.active = !fullScreenLoader.active && model.hasVideo
    }

    function setUndockedWindowHidden(hidden) {
        const window = root.Window.window
        if (window && window.transientParent) {
            window.opacity = hidden ? 0 : 1
            window.flags = hidden ? window.flags | Qt.WindowTransparentForInput : window.flags & ~Qt.WindowTransparentForInput
        }
    }

    //! Every readout in the bottom row is a number that changes many times a
    //! second, and in a proportional face each digit is a different width, so
    //! the row twitches continuously. A fixed-pitch face fixes that.
    //!
    //! QML's font type takes one family name and offers no fallback list, and
    //! no single monospace family exists on all three platforms, so the first
    //! one actually installed is picked here. The bare "monospace" at the end
    //! is the fontconfig alias, which resolves on Linux and costs nothing
    //! where it does not.
    readonly property string monoFamily: {
        var candidates = ["Menlo", "Consolas", "DejaVu Sans Mono", "Liberation Mono", "Courier New"]
        var available = Qt.fontFamilies()
        for (var i = 0; i < candidates.length; ++i) {
            if (available.indexOf(candidates[i]) !== -1) {
                return candidates[i]
            }
        }
        return "monospace"
    }

    NavigationPanel {
        id: navPanel
        name: "VideoPanel"
        direction: NavigationPanel.Vertical
        enabled: root.enabled && root.visible
    }

    VideoPanelModel {
        id: model

        onStateChanged: {
            if (!model.hasVideo) {
                fullScreenLoader.active = false
            }
        }
    }

    onVisibleChanged: {
        if (!root.visible) {
            fullScreenLoader.active = false
        }
    }

    Timer {
        id: placementTimer

        property Item area: null
        property int settledCount: 0

        interval: 50
        repeat: true
        triggeredOnStart: true

        onTriggered: {
            const window = root.Window.window
            if (!window || !root.visible) {
                placementTimer.stop()
                return
            }

            const picture = root.fittedPictureSize(400, 300)
            const width = Math.round(picture.width + window.width - surface.width)
            const height = Math.round(picture.height + window.height - surface.height)
            const corner = area.mapToGlobal(area.width, 0)
            const x = Math.round(corner.x - width)
            const y = Math.round(corner.y)

            if (window.x === x && window.y === y && window.width === width && window.height === height) {
                if (++settledCount >= 6) {
                    placementTimer.stop()
                }
                return
            }

            settledCount = 0
            window.x = x
            window.y = y
            window.width = width
            window.height = height
        }
    }

    Timer {
        id: placementTimeout

        interval: 1500
        onTriggered: placementTimer.stop()
    }

    Loader {
        id: fullScreenLoader

        active: false
        onActiveChanged: root.setUndockedWindowHidden(fullScreenLoader.active)

        sourceComponent: VideoFullScreenWindow {
            panelScreen: root.Screen

            onCloseRequested: fullScreenLoader.active = false
        }
    }

    Component.onCompleted: {
        model.init()
    }

    ColumnLayout {
        anchors.fill: parent
        anchors.margins: 8
        spacing: 8

        VideoSurfaceItem {
            id: surface

            Layout.fillWidth: true
            Layout.fillHeight: true

            MouseArea {
                anchors.fill: parent
                enabled: model.hasVideo
                onDoubleClicked: root.toggleFullScreen()
            }

            StyledTextLabel {
                anchors.centerIn: parent
                width: parent.width - 24
                visible: !surface.hasFrame
                text: surface.outOfRange ? qsTrc("video", "No video at this position") : model.statusText
                horizontalAlignment: Text.AlignHCenter
                wrapMode: Text.WordWrap
            }
        }

        StyledTextLabel {
            Layout.fillWidth: true
            visible: model.sourceMismatch
            text: model.warningText
            wrapMode: Text.WordWrap
            horizontalAlignment: Text.AlignLeft
        }

        RowLayout {
            Layout.fillWidth: true
            Layout.minimumWidth: 0
            spacing: 8
            clip: true

            //! The frame on screen and how far it is from the playhead. The
            //! drift is the only place a sync error becomes a number the user
            //! can quote, so it leads the row rather than trailing it.
            //!
            //! Monospaced and with each field at a fixed width, because these
            //! digits change many times a second and a proportional font makes
            //! the whole row twitch as they do.
            RowLayout {
                spacing: 8
                visible: model.hasVideo && surface.hasFrame

                //! Every field here is a number that changes many times a
                //! second. In a proportional face each digit is a different
                //! width, so the text reflows on every frame and the whole row
                //! twitches. A fixed-pitch face is the fix; the style hint is
                //! what makes it resolve to one on every platform rather than
                //! only where a family literally named "Monospace" exists.
                StyledTextLabel {
                    id: timecodeLabel

                    text: surface.frameTimecode
                    font.family: root.monoFamily
                    font.pixelSize: ui.theme.bodyFont.pixelSize + 2
                    font.bold: true
                    horizontalAlignment: Text.AlignLeft
                }

                StyledTextLabel {
                    visible: root.width >= 260
                    text: qsTrc("video", "frame %1").arg(surface.frameNumber)
                    font.family: root.monoFamily
                    opacity: 0.6
                    horizontalAlignment: Text.AlignLeft
                }

                StyledTextLabel {
                    visible: root.width >= 260 && Math.abs(surface.driftMs) >= 1
                    text: qsTrc("video", "%1 ms").arg(surface.driftMs > 0 ? "+" + surface.driftMs : surface.driftMs)
                    font.family: root.monoFamily
                    opacity: 0.6
                    horizontalAlignment: Text.AlignLeft
                }

                //! Only shown when it is not zero, so the common case stays
                //! uncluttered and a shifted one is impossible to miss.
                StyledTextLabel {
                    visible: model.offsetText.length > 0
                    text: qsTrc("video", "offset %1").arg(model.offsetText)
                    font.family: root.monoFamily
                    opacity: 0.6
                    horizontalAlignment: Text.AlignLeft
                }
            }

            StyledTextLabel {
                text: model.hasVideo && !surface.hasFrame ? model.statusText : ""
                opacity: 0.7
                elide: Text.ElideRight
                Layout.fillWidth: true
                horizontalAlignment: Text.AlignLeft
            }

            Item {
                Layout.fillWidth: true
            }

            //! Which file is on screen matters far less than where in it we
            //! are, so it sits at the far end and stays quiet.
            StyledTextLabel {
                Layout.fillWidth: true
                Layout.minimumWidth: 0
                Layout.maximumWidth: root.width * 0.4
                horizontalAlignment: Text.AlignRight
                text: model.hasVideo ? model.sourceName : ""
                opacity: 0.45
                elide: Text.ElideMiddle
            }

            //! Attaching lives in the title bar's "..." menu, not here. The
            //! only button left is the one for a condition the user cannot be
            //! expected to guess their way out of.
            FlatButton {
                text: qsTrc("video", "Get FFmpeg…")
                visible: model.needsFFmpeg
                navigation.panel: navPanel
                navigation.order: 1
                onClicked: model.openFFmpegPreferences()
            }
        }
    }
}
