/*
 * Audacity: A Digital Audio Editor
 */
import QtQuick

//! Stands in for the panel's "..." menu model. DockPanelView only asks it for
//! a row count, and none is offered, so the menu keeps its built-in items.
QtObject {
    property bool keepUndocked: false
    property bool undockedOnce: true

    signal fullScreenToggleRequested

    function load() {
    }
}
