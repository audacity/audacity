import QtQuick
import QtQuick.Layouts

import Muse.Ui
import Muse.UiComponents

import Audacity.ProjectScene

StyledPopupView {
    id: root
    objectName: "AddNewTrackPanel"

    contentWidth: trackTypeOpts.width
    contentHeight: trackTypeOpts.height

    property alias popupAnchorItem: root.anchorItem

    signal createTrack(type: int)

    NavigationPanel {
        id: navPanel
        name: "AddNewTrackPopup"
        enabled: root.isOpened
        direction: NavigationPanel.Horizontal
        section: root.navigationSection
    }

    onOpened: {
        Qt.callLater(function () {
            root.repositionWindowIfNeed()
        })
        navPanel.requestActive()
    }

    RowLayout {
        id: trackTypeOpts

        spacing: 10

        Repeater {
            model: [
                {
                    type: TrackType.MONO,
                    icon: IconCode.CIRCLE,
                    text: qsTrc("projectscene", "Mono"),
                    enabled: true
                },
                {
                    type: TrackType.STEREO,
                    icon: IconCode.TWO_CIRCLES,
                    text: qsTrc("projectscene", "Stereo"),
                    enabled: true
                },
                {
                    type: TrackType.LABEL,
                    icon: IconCode.LOOP_IN,
                    text: qsTrc("projectscene", "Label"),
                    enabled: true
                },
                {
                    type: TrackType.MIDI,
                    icon: IconCode.MUSIC_NOTES,
                    text: qsTrc("projectscene", "MIDI"),
                    enabled: true
                }
            ]

            FlatButton {
                Layout.preferredWidth: 80
                Layout.preferredHeight: 72
                Layout.fillHeight: true
                Layout.margins: 2

                navigation.name: "TrackType" + index
                navigation.panel: navPanel
                navigation.column: index

                accentButton: false
                enabled: modelData.enabled
                icon: modelData.icon
                text: modelData.text
                onClicked: {
                    createTrack(modelData.type)
                    root.close()
                }
            }
        }
    }
}
