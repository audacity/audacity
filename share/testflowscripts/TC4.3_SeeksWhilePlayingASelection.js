/*
 * Audacity: A Digital Audio Editor
 *
 * TC4.3: Seeks while playing a selection (PR #12755)
 *
 * The selection {0.5, 1.5} of a 4 s clip is played with "play selection". The selection bounds
 * that playback for as long as it runs, wherever the playhead is seeked meanwhile (like a loop
 * region keeps looping wherever a seek lands inside it):
 *   - a seek at or before the selection end (inside it, or before its start) plays on to the
 *     selection end and stops there, the playhead staying there
 *   - a seek past the selection end runs on to the playable end, then back to the cursor
 *   - seeked past the end and then back inside, playback stops at the selection end again
 *   - the same from the paused state, which restarts the stream
 *   - the same with a loop region active, where the selection plays as a one-shot range
 *
 * The playhead is polled until it passes a point or a timeout elapses, so stream
 * start-up latency and the sleep granularity do not matter.
 */

var Home = require("steps/Home.js")
var Create = require("steps/Create.js")
var u = require("steps/TestUtils.js")
var Playback = require("Audacity.Playback")

var CLIP_END = 4.0
var SEL_START = 0.5
var SEL_END = 1.5
var LOOP_START = 2.5
var LOOP_END = 3.0
var POLL_MS = 100

function seek(time, triggerPlay) {
    u.run("command://playback/seek?seekTime=" + time + "&triggerPlay=" + (triggerPlay ? "true" : "false"))
}
function pause()         { u.run("command://playback/pause") }
function stop()          { u.run("command://playback/stop") }
function toggleLoop()    { u.run("command://playback/toggle-loop-region") }
function playSelection() { u.run("command://playback/play-selection") }

function playing() { return Playback.isPlaying }
function pos()     { return Playback.position }
function state()   { return "playing: " + playing() + ", playhead at " + pos().toFixed(2) }

// Poll until the predicate holds or the timeout elapses
function waitFor(predicate, timeoutMs) {
    for (var waited = 0; waited < timeoutMs; waited += POLL_MS) {
        if (predicate()) return true
        u.sleep(POLL_MS)
    }
    return predicate()
}
function waitForPlayheadPast(label, time, timeoutMs) {
    if (!waitFor(function () { return playing() && pos() >= time }, timeoutMs))
        u.fail(label + ": the playhead did not pass " + time + " within " + timeoutMs + " ms (" + state() + ")")
}
function waitForPlayheadBetween(label, from, to, timeoutMs) {
    if (!waitFor(function () { return playing() && pos() >= from && pos() < to }, timeoutMs))
        u.fail(label + ": the playhead was not seen in [" + from + ", " + to + ") within " + timeoutMs + " ms (" + state() + ")")
}
// Wait for playback to stop, failing the moment the invariant breaks while it still plays
function waitForStopWhile(label, invariant, timeoutMs) {
    for (var waited = 0; waited < timeoutMs; waited += POLL_MS) {
        if (!playing()) return
        if (!invariant()) u.fail(label + ": broke the invariant while playing (" + state() + ")")
        u.sleep(POLL_MS)
    }
    if (playing()) u.fail(label + ": playback did not stop within " + timeoutMs + " ms (" + state() + ")")
}
function expectPlayheadAt(label, time) {
    var p = pos()
    if (Math.abs(p - time) > 0.05) u.fail(label + ": expected the playhead at " + time + ", got " + p.toFixed(2))
}
function expectCursorAt(label, time) {
    u.approx(Playback.cursor, time, label + ": cursor")
}
function withinTheSelection() { return pos() < SEL_END + 0.1 }
function pastTheSelection()   { return pos() >= SEL_END }

// Start playing the selection and let the playhead get inside it
function startPlayingTheSelection() {
    u.select(SEL_START, SEL_END)
    playSelection()
    waitForPlayheadPast("into the selection", SEL_START + 0.2, 4000)
}
// From the seek inside the selection: plays on to the selection end and stays there
function expectToEndAtTheSelectionEnd(label) {
    waitForPlayheadBetween(label + ": after the seek", SEL_START - 0.4, SEL_END, 2500)
    waitForStopWhile(label + ": to the selection end", withinTheSelection, 3000)
    expectPlayheadAt(label + ": after the stop", SEL_END)
}

var testCase = {
    name: "TC4.3: Seeks while playing a selection",
    description: "A played selection bounds its playback until it stops, wherever the playhead is seeked: at or before its end playback stops at the selection end; past it, it runs on to the playable end until a seek back; also from the paused state and with a loop region active.",
    steps: [
        u.step("Create a project with a 4 s clip", function () {
            u.run("command://project/close")
            Home.goToHome()
            //! NOTE: one project/new, as the Home tile dispatches: triggering the tile itself fires it twice,
            //! and the second new project opens at a random later time, in the middle of a step
            u.run("command://project/new")
            u.sleep(2000)
            Create.newMonoTrack()
            u.selectTrack(0)
            u.select(0, CLIP_END)
            u.effect("Effect_Audacity_Audacity_Chirp_Built-in Effect: Chirp", { StartFreq: 440, EndFreq: 880, StartAmp: 0.8, EndAmp: 0.1 })
            u.sleep(500)
            u.approx(u.totalTime(), CLIP_END, "project end")
            if (Playback.loopRegion.active) u.fail("looping should be off")
        }),
        u.step("Seek inside the played selection: stops at the selection end, the playhead stays there", function () {
            startPlayingTheSelection()
            seek(1.0, true)
            expectToEndAtTheSelectionEnd("inside")
            expectCursorAt("after the stop", 1.0)
        }),
        u.step("Seek before the played selection: runs into it and stops at the selection end", function () {
            startPlayingTheSelection()
            seek(0.2, true)
            waitForPlayheadBetween("after the seek", 0.2, SEL_START, 1500)
            expectToEndAtTheSelectionEnd("before the start")
            expectCursorAt("after the stop", 0.2)
        }),
        u.step("Seek past the played selection: runs on to the playable end, then back to the cursor", function () {
            startPlayingTheSelection()
            seek(3.0, true)
            waitForPlayheadPast("after the seek", 3.0, 1500)
            waitForStopWhile("to the playable end", pastTheSelection, 2500)
            expectPlayheadAt("after the stop", 3.0)
            expectCursorAt("after the stop", 3.0)
        }),
        u.step("Seek past the played selection, then back inside: stops at the selection end again", function () {
            startPlayingTheSelection()
            seek(3.0, true)
            waitForPlayheadPast("after the seek past", 3.0, 1500)
            seek(1.0, true)
            expectToEndAtTheSelectionEnd("back inside")
        }),
        u.step("Paused inside the played selection, seek inside: restarts and stops at the selection end", function () {
            startPlayingTheSelection()
            pause()
            u.sleep(300)
            if (playing()) u.fail("pause: playback should be paused")
            seek(1.0, true)
            expectToEndAtTheSelectionEnd("paused, inside")
        }),
        u.step("Paused, seek past the played selection, then back inside while playing: stops at the selection end", function () {
            startPlayingTheSelection()
            pause()
            u.sleep(300)
            seek(3.0, true)
            waitForPlayheadPast("after the seek past", 3.0, 2500)
            seek(1.0, true)
            expectToEndAtTheSelectionEnd("paused then back inside")
        }),
        u.step("Loop region active: seek inside the played selection restarts the rest of it and stops at the selection end", function () {
            u.select(LOOP_START, LOOP_END)
            u.run("command://playback/set-loop-region-to-selection")
            u.sleep(300)
            if (!Playback.loopRegion.active) u.fail("looping should be on")
            startPlayingTheSelection()
            seek(1.0, true)
            expectToEndAtTheSelectionEnd("loop on, inside")
        }),
        u.step("Loop region active: seek past the played selection (loops), then back inside: stops at the selection end", function () {
            startPlayingTheSelection()
            seek(2.0, true)
            waitForPlayheadPast("into the loop region", LOOP_START + 0.1, 3000)
            seek(1.0, true)
            expectToEndAtTheSelectionEnd("loop on, back inside")
            toggleLoop()
        })
    ]
}

function main() {
    api.testflow.runTestCase(testCase)
}
