/*
* Audacity: A Digital Audio Editor
*/
pragma Singleton

import QtQuick 2.15

import Muse.Ui 1.0
import Muse.UiComponents

QtObject {
    readonly property color clippedColor: ui.theme.extra["meter_clipped_color"]
    readonly property color noClippedColor: ui.theme.extra["meter_background_color"]
    //! Follows the accent color unless the theme sets a color for the bar
    readonly property color barColor: ui.theme.extra["meter_bar_color"] ?? ui.theme.accentColor
    readonly property color rmsColor: barColor
    readonly property color rmsOverlayColor: ui.theme.extra["meter_rms_overlay_color"]
    readonly property color defaultColor: barColor
    readonly property color gradientColorGreen: ui.theme.extra["meter_gradient_green_color"]
    readonly property color gradientColorYellow: ui.theme.extra["meter_gradient_yellow_color"]
    readonly property color gradientColorRed: ui.theme.extra["meter_clipped_color"]
    readonly property color meterBackgroundColor: ui.theme.extra["meter_background_color"]
    readonly property real meterStrokeWidth: ui.theme.borderWidth
    readonly property color meterStrokeColor: ui.theme.extra["meter_stroke_color"]
    readonly property color maxPeakMarkerColor: ui.theme.extra["meter_max_peak_marker_color"]
}
