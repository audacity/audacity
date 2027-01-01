/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick 2.15

import Muse.Ui 1.0
import Muse.UiComponents
import Audacity.AppShell

Page {
    id: root

    extraButtonTitle: prv.dontTurnOnButtonText
    extraButtonAccent: false

    property string activeButtonTitle: ""
    property int navigationStartRow: 2
    property NavigationSection navigationSection: null
    property NavigationPanel navigationPanel: NavigationPanel {
        name: "ContentPanel"
        enabled: root.enabled && root.visible
        section: root.navigationSection
        order: root.navigationStartRow
        direction: NavigationPanel.Vertical
    }

    QtObject {
        id: prv

        readonly property int columnSpacing: 24
        readonly property int titleTextSpacing: 8
        readonly property int contentMargins: 24
        readonly property int contentTextSpacing: 8

        //: Link to the General page in Preferences in the Getting Started dialog.
        readonly property string preferencesLink: "<a href=\"preferences\">%1</a>".arg(qsTrc("appshell/gettingstarted", "Preferences > General"))
        readonly property string preferencesUrl: "audacity://preferences?currentPageId=general"

        //: Heading for notifications about new versions of Audacity in the Getting Started dialog.
        readonly property string updatesTitleText: qsTrc("appshell/gettingstarted", "App updates")
        //: This message describes an update notification inside Audacity in the Getting Started dialog.
        readonly property string updatesBodyText1: qsTrc("appshell/gettingstarted", "Audacity notifies you in-app when a new version is available to download.")
        //: %1 links to Preferences > General. "This" refers to update notifications or crash reports in the Getting Started dialog.
        readonly property string updatesBodyText2: qsTrc("appshell/gettingstarted", "You can turn this off anytime in %1.").arg(prv.preferencesLink)

        //: Heading for automatic crash reporting in the Getting Started dialog.
        readonly property string crashReportsTitleText: qsTrc("appshell/gettingstarted", "Crash reports")
        //: This message explains why Audacity sends a report after a crash in the Getting Started dialog.
        readonly property string crashReportsBodyText1: qsTrc("appshell/gettingstarted", "Audacity automatically sends crash reports to help us improve product quality.")
        //: %1 links to Preferences > General. "This" refers to update notifications or crash reports in the Getting Started dialog.
        readonly property string crashReportsBodyText2: qsTrc("appshell/gettingstarted", "You can turn this off anytime in %1.").arg(prv.preferencesLink)

        //: Heading for the choice to share anonymous information about how often people use Audacity in the Getting Started dialog.
        readonly property string usageInfoTitleText: qsTrc("appshell/gettingstarted", "Usage info")
        readonly property string privacyPolicyUrl: "https://www.audacityteam.org/legal/privacy-notice/"
        //: This button completes setup with anonymous usage sharing off. It leaves update and crash report settings unchanged.
        readonly property string dontTurnOnButtonText: qsTrc("appshell/gettingstarted", "Don’t turn on")
    }

    AppUpdateUsageInfoPageModel {
        id: model
    }

    onExtraButtonClicked: {
        const disableUUID = false
        model.setSendAnonymousUsageInfo(disableUUID)
    }

    onNextButtonClicked: {
        const enableUUID = true
        model.setSendAnonymousUsageInfo(enableUUID)
    }

    function readInfo() {
        accessibleInfo.readInfo()
    }

    function resetFocus() {
        accessibleInfo.resetFocus()
    }

    AccessibleItem {
        id: accessibleInfo

        accessibleParent: root.navigationPanel.accessible
        visualItem: root
        role: MUAccessible.Button

        //: Screen readers announce the updates and usage information page. %1 is the active button label in the Getting Started dialog.
        name: qsTrc("appshell/gettingstarted", "UpdatesUsage. %1").arg(root.activeButtonTitle)

        function readInfo() {
            accessibleInfo.ignored = false
            accessibleInfo.focused = true
        }

        function resetFocus() {
            accessibleInfo.ignored = true
            accessibleInfo.focused = false
        }
    }

    StyledFlickable {
        anchors.fill: parent
        contentHeight: sections.implicitHeight + 2 * prv.contentMargins

        Column {
            id: sections

            anchors.top: parent.top
            anchors.left: parent.left
            anchors.right: parent.right
            anchors.margins: prv.contentMargins
            spacing: prv.columnSpacing

            Column {
                id: updatesColumn

                width: parent.width

                spacing: prv.titleTextSpacing

                StyledTextLabel {
                    text: prv.updatesTitleText
                    font: ui.theme.largeBodyBoldFont
                }

                Column {
                    width: parent.width
                    spacing: prv.contentTextSpacing

                    StyledTextLabel {
                        width: parent.width
                        horizontalAlignment: Text.AlignLeft
                        wrapMode: Text.Wrap

                        text: prv.updatesBodyText1
                    }

                    Text {
                        width: parent.width
                        horizontalAlignment: Text.AlignLeft
                        wrapMode: Text.Wrap

                        color: ui.theme.fontPrimaryColor
                        linkColor: ui.theme.linkColor
                        font: ui.theme.bodyFont

                        text: prv.updatesBodyText2

                        onLinkActivated: function (link) {
                            api.launcher.open(prv.preferencesUrl)
                        }

                        MouseArea {
                            anchors.fill: parent
                            acceptedButtons: Qt.NoButton
                            cursorShape: parent.hoveredLink ? Qt.PointingHandCursor : Qt.ArrowCursor
                        }
                    }
                }
            }

            Column {
                id: crashReportsColumn

                width: parent.width

                spacing: prv.titleTextSpacing

                StyledTextLabel {
                    text: prv.crashReportsTitleText
                    font: ui.theme.largeBodyBoldFont
                }

                Column {
                    width: parent.width
                    spacing: prv.contentTextSpacing

                    StyledTextLabel {
                        width: parent.width
                        horizontalAlignment: Text.AlignLeft
                        wrapMode: Text.Wrap

                        text: prv.crashReportsBodyText1
                    }

                    Text {
                        width: parent.width
                        horizontalAlignment: Text.AlignLeft
                        wrapMode: Text.Wrap

                        color: ui.theme.fontPrimaryColor
                        linkColor: ui.theme.linkColor
                        font: ui.theme.bodyFont

                        text: prv.crashReportsBodyText2

                        onLinkActivated: function (link) {
                            api.launcher.open(prv.preferencesUrl)
                        }

                        MouseArea {
                            anchors.fill: parent
                            acceptedButtons: Qt.NoButton
                            cursorShape: parent.hoveredLink ? Qt.PointingHandCursor : Qt.ArrowCursor
                        }
                    }
                }
            }

            Column {
                id: usageInfoColumn

                width: parent.width

                spacing: prv.titleTextSpacing

                StyledTextLabel {
                    text: prv.usageInfoTitleText
                    font: ui.theme.largeBodyBoldFont
                }

                UsageInfoDescription {
                    width: parent.width
                    privacyPolicyUrl: prv.privacyPolicyUrl
                }
            }
        }
    }
}
