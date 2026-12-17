/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick

import Muse.UiComponents

StyledTextLabel {
    id: root

    required property string privacyPolicyUrl

    horizontalAlignment: Text.AlignLeft
    wrapMode: Text.Wrap
    //: UUID means universally unique identifier. %1 is the privacy policy URL. Keep the HTML link around the translated link text.
    text: qsTrc("appshell/usageinfo", "To help us understand how often people use Audacity, we generate a random ID (UUID) for each installation. This UUID does not contain any personally identifiable information. If you've enabled this in an earlier version of Audacity, we'll use the same ID instead of creating a new one. Want to know more? Check out our <a href=\"%1\">privacy policy</a>.").arg(root.privacyPolicyUrl)
}
