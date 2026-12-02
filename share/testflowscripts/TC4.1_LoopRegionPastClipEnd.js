/*
 * Audacity: A Digital Audio Editor
 *
 * TC4.1: Loop region past the clip end (issues #12683, #12171, #11477; PR #12755)
 *
 * A loop region {1.5, 3.0} reaches past a 2 s clip. Playback must:
 *   - run through the clip end into the loop region and keep looping
 *   - when looping is turned off mid-loop, run on to the loop region end, then stop
 *     and return the playhead to the cursor
 *   - land where a seek before the loop region asks, then enter the loop region again
 *
 * The playhead is polled until it passes a point or a timeout elapses, so stream
 * start-up latency and the sleep granularity do not matter.
 */

var Home = require("steps/Home.js")
var Create = require("steps/Create.js")
var u = require("steps/TestUtils.js")
var Playback = require("Audacity.Playback")

var CLIP_END = 2.0
var LOOP_START = 1.5
var LOOP_END = 3.0
var POLL_MS = 100

function seek(time, triggerPlay) {
    u.run("command://playback/seek?seekTime=" + time + "&triggerPlay=" + (triggerPlay ? "true" : "false"))
}
function togglePlay() { u.run("command://playback/toggle-play-pause") }
function stop()       { u.run("command://playback/stop") }
function toggleLoop() { u.run("command://playback/toggle-loop-region") }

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
function waitForStop(label, timeoutMs) {
    if (!waitFor(function () { return !playing() }, timeoutMs))
        u.fail(label + ": playback did not stop within " + timeoutMs + " ms (" + state() + ")")
}
function expectPlayheadAt(label, time) {
    var p = pos()
    if (Math.abs(p - time) > 0.05) u.fail(label + ": expected the playhead at " + time + ", got " + p.toFixed(2))
}

var testCase = {
    name: "TC4.1: Loop region past the clip end",
    description: "Playback runs into a loop region past the last clip and keeps looping; turning looping off ends at the loop region end; a seek may leave the loop region.",
    steps: [
        u.step("Create a project with a 2 s clip", function () {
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
        u.step("Set a loop region reaching past the clip end", function () {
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
        u.step("Play from the start: through the clip end into the loop region, and keep looping", function () {
            togglePlay()
            waitForPlayheadPast("into the loop region", CLIP_END + 0.2, 6000)
            waitForPlayheadPast("to the loop region end", LOOP_END - 0.3, 3000)
            waitForPlayheadBefore("wrapped to the loop region start", LOOP_START + 0.5, 3000)
        }),
        u.step("Turn looping off mid-loop: playback runs to the loop region end, then returns to the cursor", function () {
            toggleLoop()
            waitForPlayheadPast("past the clip end with looping off", CLIP_END + 0.2, 3000)
            waitForStop("at the loop region end", 4000)
            expectPlayheadAt("after the stop", 0)
            u.approx(Playback.cursor, 0, "cursor")
        }),
        u.step("Seek before the loop region while looping lands there, then enters the loop region again", function () {
            toggleLoop()
            seek(0, false)
            togglePlay()
            waitForPlayheadPast("into the loop region", CLIP_END + 0.2, 6000)
            seek(0.5, true)
            waitForPlayheadBefore("after the seek", LOOP_START - 0.1, 1500)
            var landed = pos()
            if (landed < 0.5 - 0.05) u.fail("after the seek: expected the playhead at or after 0.5, got " + landed.toFixed(2))
            waitForPlayheadPast("back into the loop region", LOOP_START + 0.2, 3000)
            waitForPlayheadPast("to the loop region end again", LOOP_END - 0.3, 3000)
            waitForPlayheadBefore("looping again", LOOP_START + 0.5, 3000)
            stop()
        })
    ]
}

function main() {
    api.testflow.runTestCase(testCase)
}
