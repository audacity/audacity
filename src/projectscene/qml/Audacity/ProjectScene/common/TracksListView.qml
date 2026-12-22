/*
* Audacity: A Digital Audio Editor
*/
import QtQuick
import QtQuick.Controls

import Muse.UiComponents

import Audacity.ProjectScene

StyledListView {
    id: root

    required property TracksViewStateModel tracksViewState

    readonly property int listHeaderHeight: 2

    property real lockedVerticalScrollPosition
    property bool verticalScrollLocked: root.tracksViewState.tracksVerticalScrollLocked

    interactive: false

    ScrollBar.vertical: null

    header: Rectangle {
        height: root.listHeaderHeight
        width: parent.width
        color: "transparent"
    }

    footer: Item {
        height: root.tracksViewState.tracksVerticalScrollPadding
    }

    onVerticalScrollLockedChanged: {
        lockedVerticalScrollPosition = contentY
    }

    onContentYChanged: {
        if (verticalScrollLocked) {
            contentY = lockedVerticalScrollPosition
        } else if (!prv.applyingTracksVerticalOffset) {
            root.tracksViewState.changeTracksVerticalOffset(Math.round(verticalOffset()))
        }
    }

    // The list moves its origin when tracks above the view change height
    onOriginYChanged: {
        if (!verticalScrollLocked && !prv.applyingTracksVerticalOffset) {
            root.tracksViewState.changeTracksVerticalOffset(Math.round(verticalOffset()))
        }
    }

    QtObject {
        id: prv

        property bool applyingTracksVerticalOffset: false

        // The list only estimates where the tracks it has not created are, and each list of the tracks
        // estimates differently: the offset is counted from a track that is there and the heights above it
        function referenceTrackIndex() {
            const index = root.indexAt(0, root.contentY)
            if (index >= 0) {
                return index
            }

            const first = root.itemAtIndex(0)
            if (first && root.contentY < first.y) {
                return 0
            }
            return root.itemAtIndex(root.count - 1) ? root.count - 1 : -1
        }

        function trackTop(index) {
            return root.listHeaderHeight + root.tracksViewState.tracksHeightAbove(index)
        }

        function contentYOf(offset) {
            const index = Math.min(root.tracksViewState.trackIndexAtHeight(offset - root.listHeaderHeight), root.count - 1)
            if (index < 0) {
                return offset + root.originY
            }

            if (!root.itemAtIndex(index)) {
                root.positionViewAtIndex(index, ListView.Beginning)
            }
            const item = root.itemAtIndex(index)
            return item ? item.y + offset - trackTop(index) : offset + root.originY
        }
    }

    function verticalOffset() {
        const index = prv.referenceTrackIndex()
        if (index < 0) {
            return contentY - originY
        }
        return prv.trackTop(index) + contentY - itemAtIndex(index).y
    }

    // The lists of the tracks share the offset: one that told its own while taking the offset of another
    // could have them correct each other without end
    function applyTracksVerticalOffset() {
        if (prv.applyingTracksVerticalOffset) {
            return
        }

        prv.applyingTracksVerticalOffset = true
        const offset = root.tracksViewState.tracksVerticalOffset
        if (Math.round(verticalOffset()) !== offset) {
            contentY = prv.contentYOf(offset)
        }
        prv.applyingTracksVerticalOffset = false
    }

    function scrollVerticallyBy(delta) {
        const offset = verticalOffset()
        const scrollHeight = prv.trackTop(count) + root.tracksViewState.tracksVerticalScrollPadding
        const maxOffset = Math.max(scrollHeight - height, offset)
        contentY += Math.max(Math.min(offset + delta, maxOffset), 0) - offset
    }

    Connections {
        target: root.tracksViewState

        function onTracksVerticalOffsetChanged() {
            root.applyTracksVerticalOffset()
        }
    }

    function ensureVerticallyVisible(item) {
        const itemViewY = item.mapToItem(root.contentItem, Qt.point(0, 0)).y
        const offset = verticalOffset()
        root.tracksViewState.ensureVerticallyVisible(offset, height, offset + itemViewY - contentY, item.height)
    }
}
