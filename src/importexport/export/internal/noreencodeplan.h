/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <cstdint>
#include <functional>
#include <optional>
#include <string>
#include <vector>

#include "../types/noreencodetypes.h"

namespace au::importexport {
struct SilentMp3Frames {
    std::vector<uint8_t> frameBytes;
    int sampleRate = 44100;
    int samplesPerFrame = 1152;
    int frameCount = 0;
};

using DurationProbeFn = std::function<std::optional<double>(const muse::io::path_t&)>;

//! Builds a lossless stream-copy cut plan from a project snapshot and optional
//! probed source duration. Timeline gaps between clips are inserted as silence
//! segments when preserveGaps is enabled without generating gap warnings.
NoReencodePlan buildNoReencodePlan(const NoReencodeProjectSnapshot& snapshot, std::optional<double> sourceDurationSec,
                                   const NoReencodePlanOptions& options = {});

//! Synthesizes valid MPEG-1/2/2.5 Layer III zero-payload silent frames without
//! requiring an MP3 encoder library.
SilentMp3Frames synthesizeSilentMp3Frames(double durationSec, int sampleRate = 44100, int channels = 2, int64_t bitRate = 0);

//! Extracts a quoted file path from an Audacity import Undo history description
//! (e.g. `Imported file “/path/to/audio.mp3”?` or `Imported '/path/to/audio.mp3'`).
std::optional<muse::io::path_t> extractPathFromUndoDescription(const std::string& description);

//! Attempts to locate the original source media file on disk without prompting
//! the user. Returns empty path if no matching existing media file is found.
muse::io::path_t discoverOriginalMediaPath(const NoReencodeProjectSnapshot& snapshot, const DurationProbeFn& probeDuration = {});

//! Returns true if the path's suffix is a known audio/video media container
//! (excluding Audacity project and label file extensions).
bool isSupportedNoReencodeMediaPath(const muse::io::path_t& path);
}
