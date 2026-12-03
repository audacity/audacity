/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <algorithm>
#include <cmath>
#include <cstddef>

/**
 * @brief How much the audio thread keeps in the playback queue, in frames.
 */
struct PlaybackQueueDepth {
    /**
     * @brief It doesn't fill beyond this.
     */
    size_t target = 0;
    /**
     * @brief Below this, it fills up to it at once, and not a batch at a time. The stream starts with as much.
     */
    size_t minimum = 0;
};

/**
 * @brief For a device callback that asks for `deviceClockRatio` frames per frame that the device plays.
 *
 * @param nominalSize how much it keeps at ratio 1
 * @param nominalMinimum the minimum at ratio 1
 * @param batchSize how much it fills at a time, at least
 */
inline PlaybackQueueDepth GetPlaybackQueueDepth(size_t nominalSize, size_t nominalMinimum, size_t batchSize,
                                                double deviceClockRatio)
{
    const double ratio = deviceClockRatio > 0.0 ? deviceClockRatio : 1.0;
    const auto scaledSize = static_cast<size_t>(std::llround(static_cast<double>(nominalSize) * ratio));
    // At a ratio below 1, the callback asks for less at a time, but the minimum is to stay within reach
    const size_t target = std::max(scaledSize, nominalMinimum + batchSize);
    // At a ratio above 1, the minimum of ratio 1 may not be enough for a callback: all but the last batch, then
    return { target, ratio > 1.0 ? target - batchSize : nominalMinimum };
}
