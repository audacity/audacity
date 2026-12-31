/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick

import Muse.Ui
import Muse.UiComponents

import Audacity.UiComponents

BaseSection {
    id: root

    //: Preferences section for audio playback at speeds above or below normal.
    title: qsTrc("preferences", "Play-at-speed")

    property var playbackPreferencesModel: null

    CheckBox {
        width: parent.width

        text: qsTrc("preferences", "Preserve pitch when playing at speed")

        checked: playbackPreferencesModel.preservePitchAtSpeed

        navigation.name: "PreservePitchAtSpeedCheckBox"
        navigation.panel: root.navigation
        navigation.order: 1

        onClicked: {
            playbackPreferencesModel.setPreservePitchAtSpeed(!checked)
        }
    }
}
