/*
 * Audacity: A Digital Audio Editor
 *
 * Transport helpers for playback scenarios: commands, state and polling waits. The playhead is
 * polled until it passes a point or a timeout elapses, so stream start-up latency and the sleep
 * granularity do not matter.
 */

var u = require("TestUtils.js")
var Playback = require("Audacity.Playback")

var POLL_MS = 100

function playing()  { return Playback.isPlaying }
function position() { return Playback.position }
function state()    { return "playing: " + playing() + ", playhead at " + position().toFixed(2) }

// Poll until the predicate holds or the timeout elapses
function waitFor(predicate, timeoutMs) {
    for (var waited = 0; waited < timeoutMs; waited += POLL_MS) {
        if (predicate()) return true
        u.sleep(POLL_MS)
    }
    return predicate()
}

module.exports = {
    POLL_MS: POLL_MS,

    // Commands
    seek: function (time, triggerPlay) {
        u.run("command://playback/seek?seekTime=" + time + "&triggerPlay=" + (triggerPlay ? "true" : "false"))
    },
    togglePlay:    function () { u.run("command://playback/toggle-play-pause") },
    pause:         function () { u.run("command://playback/pause") },
    stop:          function () { u.run("command://playback/stop") },
    toggleLoop:    function () { u.run("command://playback/toggle-loop-region") },
    playSelection: function () { u.run("command://playback/play-selection") },

    // State
    playing: playing,
    position: position,
    state: state,

    // Waits
    waitFor: waitFor,
    waitForPlayheadPast: function (label, time, timeoutMs) {
        if (!waitFor(function () { return playing() && position() >= time }, timeoutMs))
            u.fail(label + ": the playhead did not pass " + time + " within " + timeoutMs + " ms (" + state() + ")")
    },
    waitForPlayheadBefore: function (label, time, timeoutMs) {
        if (!waitFor(function () { return playing() && position() < time }, timeoutMs))
            u.fail(label + ": the playhead did not come back before " + time + " within " + timeoutMs + " ms (" + state() + ")")
    },
    waitForPlayheadBetween: function (label, from, to, timeoutMs) {
        if (!waitFor(function () { return playing() && position() >= from && position() < to }, timeoutMs))
            u.fail(label + ": the playhead was not seen in [" + from + ", " + to + ") within " + timeoutMs + " ms (" + state() + ")")
    },
    waitForStop: function (label, timeoutMs) {
        if (!waitFor(function () { return !playing() }, timeoutMs))
            u.fail(label + ": playback did not stop within " + timeoutMs + " ms (" + state() + ")")
    },
    // Wait for playback to stop, failing the moment the invariant breaks while it still plays
    waitForStopWhile: function (label, invariant, timeoutMs) {
        for (var waited = 0; waited < timeoutMs; waited += POLL_MS) {
            if (!playing()) return
            if (!invariant()) u.fail(label + ": broke the invariant while playing (" + state() + ")")
            u.sleep(POLL_MS)
        }
        if (playing()) u.fail(label + ": playback did not stop within " + timeoutMs + " ms (" + state() + ")")
    },

    // Checks
    expectPlayheadAt: function (label, time) {
        var p = position()
        if (Math.abs(p - time) > 0.05) u.fail(label + ": expected the playhead at " + time + ", got " + p.toFixed(2))
    },
    expectCursorAt: function (label, time) {
        u.approx(Playback.cursor, time, label + ": cursor")
    }
}
