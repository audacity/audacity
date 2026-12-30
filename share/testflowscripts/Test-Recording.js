var Home = require("steps/Home.js");
var Project = require("Audacity.Project");
var u = require("steps/TestUtils.js");

// AudioIO::DrainRecordBuffers waits for mMinCaptureSecsToCopy during recording.
const MIN_REGULAR_TRANSFER_MS = 200;
const PAUSE_DELAYS_MS = [50, 100, 150];

function clipDuration(trackIndex) {
    if (trackIndex >= Project.trackCount()) {
        return 0;
    }
    const clip = Project.clipsOnTrack(trackIndex)[0];
    return clip ? clip.end - clip.start : 0;
}

function recordAndStop(pauseDelayMs) {
    const recordedTrackIndex = Project.trackCount();
    u.run("command://record/on-new-track");

    // Wait for the first transfer so that Audacity has applied the latency correction.
    for (var waited = 0; waited < 5000; waited += 10) {
        if (clipDuration(recordedTrackIndex) > 0) {
            break;
        }
        u.sleep(10);
    }

    // Pause capture and let any regular transfer finish before we measure the clip.
    u.sleep(pauseDelayMs);
    u.run("command://record/pause");
    u.sleep(300);

    const beforeStop = clipDuration(recordedTrackIndex);
    u.run("command://record/stop");

    // Allow recording finalization and project notifications to complete.
    u.sleep(750);

    const afterStop = clipDuration(recordedTrackIndex);
    api.log.info(
        "Pause delay = " +
            pauseDelayMs +
            " ms, clip duration before stop = " +
            beforeStop.toFixed(6) +
            " s, after stop = " +
            afterStop.toFixed(6) +
            " s",
    );

    if (!(beforeStop > 0)) {
        u.fail("No audio appeared during recording");
    }
    if (!(afterStop >= beforeStop)) {
        u.fail("The clip lost audio when recording stopped");
    }

    return Math.round((afterStop - beforeStop) * 1000);
}

var testCase = {
    name: "TC3.1: Recording final capture-buffer drain",
    description:
        "Checks that Audacity adds the last partial buffer to the clip when recording stops",

    steps: [
        {
            name: "Create a clean project",
            func: function () {
                u.run("command://project/close");
                u.sleep(300);

                Home.goToHome();
                u.sleep(300);

                Home.createNewProject();
                u.sleep(1000);
            },
        },

        {
            name: "Check the final capture buffer",
            func: function () {
                // A pause can coincide with a regular transfer and leave the buffer empty.
                var sawPartialBuffer = false;
                for (var i = 0; i < PAUSE_DELAYS_MS.length; ++i) {
                    const addedMs = recordAndStop(PAUSE_DELAYS_MS[i]);
                    if (addedMs > 0 && addedMs < MIN_REGULAR_TRANSFER_MS) {
                        sawPartialBuffer = true;
                    }
                }
                if (!sawPartialBuffer) {
                    u.fail("No trial added a partial capture buffer when recording stopped");
                }
            },
        },
    ],
};

function main() {
    api.testflow.setInterval(250);
    api.testflow.runTestCase(testCase);
}
