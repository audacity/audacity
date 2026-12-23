import QtQuick

import Audacity.ProjectScene

TrackItemsContainer {
    id: root

    property color trackColor: ui.theme.accentColor

    // Read-only note overview on the timeline. Editing happens in the bottom piano roll panel.
    contentComponent: Component {
        MidiTrackPreview {
            id: preview

            anchors.fill: parent
            anchors.bottomMargin: root.bottomSeparatorHeight

            trackId: Number(root.trackId)
            trackColor: root.trackColor

            startTime: root.context ? root.context.frameStartTime : 0
            pixelsPerSecond: (root.context && root.context.zoom > 0) ? root.context.zoom : 100

            Component.onCompleted: init()
        }
    }

    onInitRequired: {
        if (contentItem) {
            contentItem.init()
        }
    }
}
