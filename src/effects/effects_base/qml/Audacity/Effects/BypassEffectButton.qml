import QtQuick

import Muse.Ui
import Muse.UiComponents

FlatButton {
    id: root

    property int size: 24

    width: size
    height: size
    icon: IconCode.BYPASS
    iconColor: accentButton ? ui.theme.extra["white_color"] : ui.theme.fontPrimaryColor
    iconFont: ui.theme.toolbarIconsFont
    //: Tooltip of the effect power button
    toolTipTitle: qsTrc("effects", "Bypass effect")
}
