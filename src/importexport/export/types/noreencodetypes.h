/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <cstdint>
#include <string>
#include <vector>

#include "framework/global/io/path.h"

namespace au::importexport {
enum class NoReencodeMode {
    Auto,
    Clips,
    Labels
};

struct NoReencodeClip {
    double playStart = 0.0;
    double playEnd = 0.0;
    double sequenceStart = 0.0;
    double trimLeft = 0.0;
    double trimRight = 0.0;
    double sequenceDuration = 0.0;
    double stretchRatio = 1.0;
    int centShift = 0;
    bool hasNonUnitEnvelope = false;
    std::string name;

    double sourceStart() const
    {
        return trimLeft > 0.0 ? trimLeft : 0.0;
    }

    double sourceEnd() const
    {
        const double duration = playEnd - playStart;
        return sourceStart() + (duration > 0.0 ? duration : 0.0);
    }
};

struct NoReencodeTrack {
    int index = 0;
    std::string name;
    bool muted = false;
    bool solo = false;
    double volume = 1.0;
    double pan = 0.0;
    std::vector<std::string> activeEffects;
    std::vector<NoReencodeClip> clips;
};

struct NoReencodeLabel {
    double start = 0.0;
    double end = 0.0;
    std::string title;

    bool isPoint() const
    {
        return end <= start + 1e-6;
    }
};

struct NoReencodeLabelTrack {
    int index = 0;
    std::string name;
    std::vector<NoReencodeLabel> labels;
};

struct NoReencodeProjectSnapshot {
    std::string projectName;
    muse::io::path_t projectPath;
    muse::io::path_t importedFilePath;
    muse::io::path_t initialImportDir;
    std::vector<std::string> undoDescriptions;
    std::vector<muse::io::path_t> recentFiles;
    std::vector<std::string> masterActiveEffects;
    std::vector<NoReencodeTrack> tracks;
    std::vector<NoReencodeLabelTrack> labelTracks;
};

struct NoReencodeMediaInfo {
    double durationSec = 0.0;
    std::string containerName;
    std::string audioCodecName;
    int sampleRate = 0;
    int channels = 0;
    int64_t bitRate = 0;
    bool hasRealVideo = false;
    bool hasAttachedPic = false;
};

struct NoReencodeSegment {
    double start = 0.0;
    double end = 0.0;
    std::string label;
    bool isSilence = false;

    double duration() const
    {
        return end > start ? end - start : 0.0;
    }
};

struct NoReencodePlanOptions {
    NoReencodeMode mode = NoReencodeMode::Auto;
    bool invertLabels = false;
    bool preserveGaps = true;
};

struct NoReencodePlan {
    NoReencodeMode mode = NoReencodeMode::Clips;
    std::vector<NoReencodeSegment> segments;
    std::vector<std::string> warnings;
    std::string error;

    bool ok() const
    {
        return error.empty() && !segments.empty();
    }

    double totalDuration() const
    {
        double total = 0.0;
        for (const NoReencodeSegment& seg : segments) {
            total += seg.duration();
        }
        return total;
    }
};

struct NoReencodePreparation {
    muse::io::path_t sourcePath;
    NoReencodeMediaInfo mediaInfo;
    NoReencodePlan plan;
};
}
