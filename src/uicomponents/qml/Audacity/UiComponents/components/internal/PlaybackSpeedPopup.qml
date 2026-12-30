/*
* Audacity: A Digital Audio Editor
*/
import QtQuick

import Muse.Ui
import Muse.UiComponents

StyledPopupView {
    id: root

    property bool preservePitch: false

    signal preservePitchChangeRequested(bool preserve)

    margins: 12

    contentWidth: preservePitchCheckBox.implicitWidth
    contentHeight: preservePitchCheckBox.implicitHeight

    NavigationPanel {
        id: navPanel
        name: "PlaybackSpeedPopup"
        enabled: root.isOpened
        direction: NavigationPanel.Horizontal
        section: root.navigationSection
    }

    CheckBox {
        id: preservePitchCheckBox

        //: Checkbox in the Speed menu and Preferences. When selected, the pitch stays the same during faster or slower playback.
        text: qsTrc("preferences", "Preserve pitch when playing at speed")

        checked: root.preservePitch

        navigation.name: "PreservePitchAtSpeedCheckBox"
        navigation.panel: navPanel
        navigation.order: 1

        onClicked: {
            root.preservePitchChangeRequested(!checked)
        }
    }
}
