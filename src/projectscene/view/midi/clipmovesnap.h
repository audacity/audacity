/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <algorithm>
#include <cmath>
#include <vector>

namespace au::projectscene {

struct ClipMoveSnapResult
{
    double dt = 0.0;           //!< Effective time offset (seconds) for moving clip(s)
    double guidelineTime = -1.0; //!< Snap guideline time in seconds, or -1.0 when not snapped
};

//! Pure magnetic snap + hysteresis state machine for clip dragging.
//! Item-to-item edge snapping always applies (like audio clips with Snap off); grid snapping
//! is applied additionally when snapToGrid is enabled and no neighbor edge is nearby.
struct ClipMoveSnapper
{
    bool stuck = false;
    double targetDt = 0.0;
    double anchorRawDt = 0.0;
    double guidelineTime = -1.0;
    double lastReleasedGuideline = -1e18;
    int cooldownEvents = 0;

    void reset()
    {
        stuck = false;
        targetDt = 0.0;
        anchorRawDt = 0.0;
        guidelineTime = -1.0;
        lastReleasedGuideline = -1e18;
        cooldownEvents = 0;
    }

    ClipMoveSnapResult update(double rawInputDt, double minStart, double movingDur,
                              const std::vector<double>& candidates, double pixelsPerSecond,
                              bool snapToGrid, double gridStepSec)
    {
        const double pps = std::max(1.0, pixelsPerSecond);
        const double tolSec = 5.0 / pps;      //!< 5px snap catch radius
        const double resistSec = 12.0 / pps;  //!< ~12px cursor push past snapped edge to break free

        const double rawDt = std::max(rawInputDt, -minStart);
        double workDt = rawDt;
        if (cooldownEvents > 0) {
            --cooldownEvents;
        }

        if (stuck) {
            const double dev = rawDt - anchorRawDt;
            if (std::abs(dev) <= resistSec + 1e-9) {
                return { std::max(targetDt, -minStart), guidelineTime };
            }
            // Break free past resistance -> release continuously without position jump
            stuck = false;
            lastReleasedGuideline = guidelineTime;
            cooldownEvents = 12;
            guidelineTime = -1.0;
            workDt = std::max(targetDt + (dev - std::copysign(resistSec, dev)), -minStart);
        }

        // 1. Item-to-item edge snapping (always active, independent of toolbar Snap)
        const double movingStart = minStart + workDt;
        const double movingEnd = movingStart + std::max(0.0, movingDur);
        bool found = false;
        double bestAdj = 0.0;
        double bestCand = -1.0;
        for (double cand : candidates) {
            if (cooldownEvents > 0 && std::abs(cand - lastReleasedGuideline) <= tolSec * 2.5) {
                continue;
            }
            const double adjS = cand - movingStart;
            if (std::abs(adjS) <= tolSec + 1e-9 && (!found || std::abs(adjS) < std::abs(bestAdj))) {
                found = true; bestAdj = adjS; bestCand = cand;
            }
            const double adjE = cand - movingEnd;
            if (std::abs(adjE) <= tolSec + 1e-9 && (!found || std::abs(adjE) < std::abs(bestAdj))) {
                found = true; bestAdj = adjE; bestCand = cand;
            }
        }

        if (found) {
            const double snappedDt = std::max(workDt + bestAdj, -minStart);
            stuck = true;
            targetDt = snappedDt;
            anchorRawDt = workDt;
            guidelineTime = bestCand;
            return { snappedDt, bestCand };
        }

        // 2. Optional grid snap when toolbar Snap is enabled and no item edge matched
        if (snapToGrid && gridStepSec > 1e-6) {
            const double gridDt = std::round(workDt / gridStepSec) * gridStepSec;
            if (std::abs(gridDt - workDt) <= tolSec + 1e-9) {
                const double gdt = std::max(gridDt, -minStart);
                return { gdt, minStart + gdt };
            }
        }

        return { workDt, -1.0 };
    }
};
}