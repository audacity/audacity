/*
 * Audacity: A Digital Audio Editor
 *
 * TC4.2: Seeks past the loop region end (issues #13028, #13021, #13035, #12171; PR #12755)
 *
 * A loop region {1.0, 2.0} inside a 4 s clip. A seek within the playable range continues
 * (or starts) playback from the seek time, whatever the state:
 *   - while looping, a seek past the loop region runs on to the playable end, then stops
 *     and returns the playhead to the cursor; so does Play with the cursor after the loop
 *   - stopped or paused, a seek past the loop region plays from there
 *   - from past the loop region, a seek back into it loops again
 *   - playing a selection, a seek past its end runs on to the playable end
 *   - a seek beyond the playable end stops with the playhead there
 *   - a seek just past the loop region end runs on, it does not snap back to the loop start
 *   - a seek exactly onto the loop region end keeps looping, every time
 *   - turning looping off mid-play runs on to the playable end, playhead inside or past the loop
 *
 * The playhead is polled until it passes a point or a timeout elapses, so stream
 * start-up latency and the sleep granularity do not matter.
 */

var Home = require("steps/Home.js")
var Create = require("steps/Create.js")
var u = require("steps/TestUtils.js")
var Playback = require("Audacity.Playback")

var CLIP_END = 4.0
var LOOP_START = 1.0
var LOOP_END = 2.0
var POLL_MS = 100

function seek(time, triggerPlay) {
    u.run("command://playback/seek?seekTime=" + time + "&triggerPlay=" + (triggerPlay ? "true" : "false"))
}
function togglePlay()    { u.run("command://playback/toggle-play-pause") }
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
function waitForPlayheadBefore(label, time, timeoutMs) {
    if (!waitFor(function () { return playing() && pos() < time }, timeoutMs))
        u.fail(label + ": the playhead did not come back before " + time + " within " + timeoutMs + " ms (" + state() + ")")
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
function pastTheLoopRegion() { return pos() >= LOOP_END }

var testCase = {
    name: "TC4.2: Seeks past the loop region end",
    description: "A seek within the playable range continues or starts playback from the seek time: past the loop region it runs on to the playable end; stopped, paused, from a selection, beyond the end and just past the loop end are covered too.",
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
        }),
        u.step("Set a loop region inside the clip", function () {
            u.select(LOOP_START, LOOP_END)
            u.run("command://playback/set-loop-region-to-selection")
            u.sleep(300)
            var loop = Playback.loopRegion
            u.approx(loop.start, LOOP_START, "loop region start")
            u.approx(loop.end, LOOP_END, "loop region end")
            if (!loop.active) u.fail("looping should be on")
            u.select(0, 0)
            seek(0, false)
        }),
        u.step("Seek past the loop region while looping: runs on to the playable end, then back to the cursor", function () {
            togglePlay()
            waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            seek(3.0, true)
            waitForPlayheadPast("after the seek", 3.0, 1500)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", 3.0)
            expectCursorAt("after the stop", 3.0)
        }),
        u.step("Play with the cursor after the loop region: runs on to the playable end, then back to the cursor", function () {
            togglePlay()
            waitForPlayheadPast("from the cursor", 3.2, 3000)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", 3.0)
        }),
        u.step("Seek past the loop region while stopped: plays from there", function () {
            seek(2.5, true)
            waitForPlayheadPast("from the seek", 2.7, 3000)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 3000)
            expectPlayheadAt("after the stop", 2.5)
        }),
        u.step("Seek past the loop region while paused: plays from there", function () {
            seek(0, false)
            togglePlay()
            waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            pause()
            u.sleep(300)
            if (playing()) u.fail("pause: playback should be paused")
            seek(3.0, true)
            waitForPlayheadPast("after the seek", 3.0, 3000)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", 3.0)
        }),
        u.step("Seek back into the loop region from past it: loops again", function () {
            seek(2.5, true)
            waitForPlayheadPast("from past the loop region", 2.7, 3000)
            seek(1.2, true)
            waitForPlayheadBetween("after the seek", 1.2, LOOP_END, 1500)
            waitForPlayheadPast("to the loop region end", LOOP_END - 0.2, 2000)
            waitForPlayheadBefore("wrapped to the loop region start", LOOP_START + 0.5, 2000)
            stop()
        }),
        u.step("Seek past the end of a played selection (looping off): runs on to the playable end", function () {
            toggleLoop()
            u.select(0.5, 1.5)
            playSelection()
            waitForPlayheadPast("into the selection", 0.7, 4000)
            seek(3.0, true)
            waitForPlayheadPast("after the seek", 3.0, 2000)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", 3.0)
            u.select(0, 0)
        }),
        u.step("Seek past the end of a played selection (looping on): restarts from there", function () {
            toggleLoop()
            u.select(0.5, 1.5)
            playSelection()
            waitForPlayheadPast("into the selection", 0.7, 4000)
            seek(3.0, true)
            waitForPlayheadPast("after the seek", 3.0, 2000)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", 3.0)
            u.select(0, 0)
        }),
        u.step("Seek beyond the playable end while playing: stops with the playhead there", function () {
            seek(0, false)
            togglePlay()
            waitForPlayheadPast("from the start", 0.3, 3000)
            seek(5.0, true)
            waitForStop("beyond the playable end", 1500)
            expectPlayheadAt("beyond the playable end", 5.0)
        }),
        u.step("Seek just past the loop region end while looping: runs on, no snap back to the loop start", function () {
            seek(0, false)
            togglePlay()
            waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            seek(LOOP_END + 0.2, true)
            waitForPlayheadPast("just past the loop region end", LOOP_END + 0.3, 1500)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", LOOP_END + 0.2)
        }),
        u.step("Seek exactly onto the loop region end while looping: keeps looping, every time", function () {
            seek(0, false)
            togglePlay()
            waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            //! NOTE: repeated: a seek that lands late by one position tick leaves the loop region and
            //! turns looping off, but only when a position update slips in before the audio callback
            for (var i = 0; i < 5; i++) {
                var label = "seek onto the loop end (" + (i + 1) + ")"
                seek(LOOP_END, true)
                u.sleep(300)
                var sawTheLoopStart = false
                for (var waited = 0; waited < 1300; waited += POLL_MS) {
                    if (!playing() || pos() >= LOOP_END + 0.05) u.fail(label + ": left the loop region (" + state() + ")")
                    if (pos() < LOOP_START + 0.5) sawTheLoopStart = true
                    u.sleep(POLL_MS)
                }
                if (!sawTheLoopStart) u.fail(label + ": did not wrap to the loop region start (" + state() + ")")
            }
            stop()
        }),
        u.step("Turn looping off with the playhead inside the loop region: runs on to the playable end, back to the cursor", function () {
            seek(0, false)
            togglePlay()
            waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            toggleLoop()
            waitForPlayheadPast("past the loop region end", LOOP_END + 0.2, 2000)
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", 0)
            toggleLoop()
            u.sleep(300)
            if (!Playback.loopRegion.active) u.fail("looping should be on again")
        }),
        u.step("Turn looping off with the playhead past the loop region: keeps playing to the playable end", function () {
            seek(0, false)
            togglePlay()
            waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            seek(2.5, true)
            waitForPlayheadPast("past the loop region", 2.6, 2000)
            toggleLoop()
            u.sleep(300)
            if (!playing()) u.fail("looping off past the loop region: playback stopped (" + state() + ")")
            waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            expectPlayheadAt("after the stop", 2.5)
            toggleLoop()
            u.sleep(300)
            if (!Playback.loopRegion.active) u.fail("looping should be on again")
        })
    ]
}

function main() {
    api.testflow.runTestCase(testCase)
}
