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
var T = require("steps/Transport.js")
var Playback = require("Audacity.Playback")

var CLIP_END = 4.0
var SEL_START = 3.5
var SEL_END = 5.0

function notPastTheSelection() { return T.position() < SEL_END + 0.1 }
function notPastTheClip()      { return T.position() < CLIP_END + 0.1 }

// Start playing the selection and let the playhead get inside it (the playhead may still sit
// past the selection from the previous step until the stream reports its first position)
function startPlayingTheSelection() {
    u.select(SEL_START, SEL_END)
    T.playSelection()
    T.waitForPlayheadBetween("into the selection", SEL_START + 0.1, CLIP_END, 4000)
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
            T.waitForPlayheadPast("past the clip end", CLIP_END + 0.2, 3000)
            T.waitForStopWhile("to the selection end", notPastTheSelection, 3000)
            T.expectPlayheadAt("after the stop", SEL_END)
        }),
        u.step("Normal play from the same cursor: stops at the clip end and returns to the cursor", function () {
            T.seek(SEL_START, false)
            T.togglePlay()
            T.waitForPlayheadPast("from the cursor", SEL_START + 0.2, 3000)
            T.waitForStopWhile("at the clip end", notPastTheClip, 3000)
            T.expectPlayheadAt("after the stop", SEL_START)
            T.expectCursorAt("after the stop", SEL_START)
        }),
        u.step("Seek inside the played selection, past the clip end: plays on to the selection end", function () {
            startPlayingTheSelection()
            T.seek(4.5, true)
            T.waitForPlayheadPast("after the seek", 4.5, 2000)
            T.waitForStopWhile("to the selection end", notPastTheSelection, 2500)
            T.expectPlayheadAt("after the stop", SEL_END)
        }),
        u.step("Seek beyond the end of the played selection: stops with the playhead there", function () {
            startPlayingTheSelection()
            T.seek(5.5, true)
            T.waitForStop("beyond the selection end", 1500)
            T.expectPlayheadAt("beyond the selection end", 5.5)
        }),
        u.step("Play a selection lying entirely past the clip end: plays it to its end", function () {
            u.select(4.5, SEL_END)
            T.playSelection()
            T.waitForPlayheadBetween("into the selection", 4.5, SEL_END, 4000)
            T.waitForStopWhile("to the selection end", notPastTheSelection, 2500)
            T.expectPlayheadAt("after the stop", SEL_END)
            u.select(0, 0)
        })
    ]
}

function main() {
    api.testflow.runTestCase(testCase)
}
