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
var T = require("steps/Transport.js")
var Playback = require("Audacity.Playback")

var CLIP_END = 4.0
var LOOP_START = 1.0
var LOOP_END = 2.0

function pastTheLoopRegion() { return T.position() >= LOOP_END }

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
            T.seek(0, false)
        }),
        u.step("Seek past the loop region while looping: runs on to the playable end, then back to the cursor", function () {
            T.togglePlay()
            T.waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            T.seek(3.0, true)
            T.waitForPlayheadPast("after the seek", 3.0, 1500)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", 3.0)
            T.expectCursorAt("after the stop", 3.0)
        }),
        u.step("Play with the cursor after the loop region: runs on to the playable end, then back to the cursor", function () {
            T.togglePlay()
            T.waitForPlayheadPast("from the cursor", 3.2, 3000)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", 3.0)
        }),
        u.step("Seek past the loop region while stopped: plays from there", function () {
            T.seek(2.5, true)
            T.waitForPlayheadPast("from the seek", 2.7, 3000)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 3000)
            T.expectPlayheadAt("after the stop", 2.5)
        }),
        u.step("Seek past the loop region while paused: plays from there", function () {
            T.seek(0, false)
            T.togglePlay()
            T.waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            T.pause()
            u.sleep(300)
            if (T.playing()) u.fail("pause: playback should be paused")
            T.seek(3.0, true)
            T.waitForPlayheadPast("after the seek", 3.0, 3000)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", 3.0)
        }),
        u.step("Seek back into the loop region from past it: loops again", function () {
            T.seek(2.5, true)
            T.waitForPlayheadPast("from past the loop region", 2.7, 3000)
            T.seek(1.2, true)
            T.waitForPlayheadBetween("after the seek", 1.2, LOOP_END, 1500)
            T.waitForPlayheadPast("to the loop region end", LOOP_END - 0.2, 2000)
            T.waitForPlayheadBefore("wrapped to the loop region start", LOOP_START + 0.5, 2000)
            T.stop()
        }),
        u.step("Seek past the end of a played selection (looping off): runs on to the playable end", function () {
            T.toggleLoop()
            u.select(0.5, 1.5)
            T.playSelection()
            T.waitForPlayheadPast("into the selection", 0.7, 4000)
            T.seek(3.0, true)
            T.waitForPlayheadPast("after the seek", 3.0, 2000)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", 3.0)
            u.select(0, 0)
        }),
        u.step("Seek past the end of a played selection (looping on): restarts from there", function () {
            T.toggleLoop()
            u.select(0.5, 1.5)
            T.playSelection()
            T.waitForPlayheadPast("into the selection", 0.7, 4000)
            T.seek(3.0, true)
            T.waitForPlayheadPast("after the seek", 3.0, 2000)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", 3.0)
            u.select(0, 0)
        }),
        u.step("Seek beyond the playable end while playing: stops with the playhead there", function () {
            T.seek(0, false)
            T.togglePlay()
            T.waitForPlayheadPast("from the start", 0.3, 3000)
            T.seek(5.0, true)
            T.waitForStop("beyond the playable end", 1500)
            T.expectPlayheadAt("beyond the playable end", 5.0)
        }),
        u.step("Seek just past the loop region end while looping: runs on, no snap back to the loop start", function () {
            T.seek(0, false)
            T.togglePlay()
            T.waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            T.seek(LOOP_END + 0.2, true)
            T.waitForPlayheadPast("just past the loop region end", LOOP_END + 0.3, 1500)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", LOOP_END + 0.2)
        }),
        u.step("Seek exactly onto the loop region end while looping: keeps looping, every time", function () {
            T.seek(0, false)
            T.togglePlay()
            T.waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            //! NOTE: repeated: a seek that lands late by one position tick leaves the loop region and
            //! turns looping off, but only when a position update slips in before the audio callback
            for (var i = 0; i < 5; i++) {
                var label = "seek onto the loop end (" + (i + 1) + ")"
                T.seek(LOOP_END, true)
                u.sleep(300)
                var sawTheLoopStart = false
                for (var waited = 0; waited < 1300; waited += T.POLL_MS) {
                    if (!T.playing() || T.position() >= LOOP_END + 0.05) u.fail(label + ": left the loop region (" + T.state() + ")")
                    if (T.position() < LOOP_START + 0.5) sawTheLoopStart = true
                    u.sleep(T.POLL_MS)
                }
                if (!sawTheLoopStart) u.fail(label + ": did not wrap to the loop region start (" + T.state() + ")")
            }
            T.stop()
        }),
        u.step("Turn looping off with the playhead inside the loop region: runs on to the playable end, back to the cursor", function () {
            T.seek(0, false)
            T.togglePlay()
            T.waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            T.toggleLoop()
            T.waitForPlayheadPast("past the loop region end", LOOP_END + 0.2, 2000)
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", 0)
            T.toggleLoop()
            u.sleep(300)
            if (!Playback.loopRegion.active) u.fail("looping should be on again")
        }),
        u.step("Turn looping off with the playhead past the loop region: keeps playing to the playable end", function () {
            T.seek(0, false)
            T.togglePlay()
            T.waitForPlayheadPast("into the loop region", LOOP_START + 0.2, 6000)
            T.seek(2.5, true)
            T.waitForPlayheadPast("past the loop region", 2.6, 2000)
            T.toggleLoop()
            u.sleep(300)
            if (!T.playing()) u.fail("looping off past the loop region: playback stopped (" + T.state() + ")")
            T.waitForStopWhile("to the playable end", pastTheLoopRegion, 2500)
            T.expectPlayheadAt("after the stop", 2.5)
            T.toggleLoop()
            u.sleep(300)
            if (!Playback.loopRegion.active) u.fail("looping should be on again")
        })
    ]
}

function main() {
    api.testflow.runTestCase(testCase)
}
