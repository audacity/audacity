/*
 * Audacity: A Digital Audio Editor
 *
 * TC4.4: Play selection reaching past the clip end (PR #12755)
 *
 * The selection {3.5, 5.0} reaches past a 4 s clip:
 *   - "play selection" plays it past the clip end to the selection end, where the playhead stays
 *   - a normal play from the same cursor still stops at the clip end and returns to the cursor
 *   - a seek inside the played selection, past the clip end, plays on to the selection end
 *   - a seek beyond the selection end stops with the playhead there
 *   - a selection lying entirely past the clip end plays (silence) to its end
 *
 * The playhead is polled until it passes a point or a timeout elapses, so stream
 * start-up latency and the sleep granularity do not matter.
 */

var Home = require("steps/Home.js")
var Create = require("steps/Create.js")
var u = require("steps/TestUtils.js")
var Playback = require("Audacity.Playback")

var CLIP_END = 4.0
var SEL_START = 3.5
var SEL_END = 5.0
var POLL_MS = 100

function seek(time, triggerPlay) {
    u.run("command://playback/seek?seekTime=" + time + "&triggerPlay=" + (triggerPlay ? "true" : "false"))
}
function togglePlay()    { u.run("command://playback/toggle-play-pause") }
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
function waitForStop(label, timeoutMs) {
    if (!waitFor(function () { return !playing() }, timeoutMs))
        u.fail(label + ": playback did not stop within " + timeoutMs + " ms (" + state() + ")")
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
function notPastTheSelection() { return pos() < SEL_END + 0.1 }
function notPastTheClip()      { return pos() < CLIP_END + 0.1 }

// Start playing the selection and let the playhead get inside it (the playhead may still sit
// past the selection from the previous step until the stream reports its first position)
function startPlayingTheSelection() {
    u.select(SEL_START, SEL_END)
    playSelection()
    waitForPlayheadBetween("into the selection", SEL_START + 0.1, CLIP_END, 4000)
}

var testCase = {
    name: "TC4.4: Play selection reaching past the clip end",
    description: "Play selection plays a selection to its end even past the last clip, the playhead staying there; a normal play still stops at the clip end; seeks inside the played selection past the clip end play on to the selection end, beyond it they stop.",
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
        u.step("Play the selection reaching past the clip end: plays past the clip end to the selection end, the playhead stays there", function () {
            startPlayingTheSelection()
            waitForPlayheadPast("past the clip end", CLIP_END + 0.2, 3000)
            waitForStopWhile("to the selection end", notPastTheSelection, 3000)
            expectPlayheadAt("after the stop", SEL_END)
        }),
        u.step("Normal play from the same cursor: stops at the clip end and returns to the cursor", function () {
            seek(SEL_START, false)
            togglePlay()
            waitForPlayheadPast("from the cursor", SEL_START + 0.2, 3000)
            waitForStopWhile("at the clip end", notPastTheClip, 3000)
            expectPlayheadAt("after the stop", SEL_START)
            expectCursorAt("after the stop", SEL_START)
        }),
        u.step("Seek inside the played selection, past the clip end: plays on to the selection end", function () {
            startPlayingTheSelection()
            seek(4.5, true)
            waitForPlayheadPast("after the seek", 4.5, 2000)
            waitForStopWhile("to the selection end", notPastTheSelection, 2500)
            expectPlayheadAt("after the stop", SEL_END)
        }),
        u.step("Seek beyond the end of the played selection: stops with the playhead there", function () {
            startPlayingTheSelection()
            seek(5.5, true)
            waitForStop("beyond the selection end", 1500)
            expectPlayheadAt("beyond the selection end", 5.5)
        }),
        u.step("Play a selection lying entirely past the clip end: plays it to its end", function () {
            u.select(4.5, SEL_END)
            playSelection()
            waitForPlayheadBetween("into the selection", 4.5, SEL_END, 4000)
            waitForStopWhile("to the selection end", notPastTheSelection, 2500)
            expectPlayheadAt("after the stop", SEL_END)
            u.select(0, 0)
        })
    ]
}

function main() {
    api.testflow.runTestCase(testCase)
}
