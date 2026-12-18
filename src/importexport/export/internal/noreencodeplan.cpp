/*
 * Audacity: A Digital Audio Editor
 */
#include "noreencodeplan.h"

#include <algorithm>
#include <cctype>
#include <cmath>
#include <set>
#include <sstream>
#include <utility>

#include <QtCore/QDir>
#include <QtCore/QFileInfo>
#include <QtCore/QString>

namespace au::importexport {
namespace {
constexpr double MIN_SEGMENT_SEC = 1e-3;
constexpr double GAP_THRESHOLD_SEC = 0.02;
constexpr double DURATION_MISMATCH_TOLERANCE_SEC = 0.25;
constexpr double DISCOVERY_DURATION_TOLERANCE_SEC = 0.5;

std::string toLowerAscii(std::string value)
{
    for (char& ch : value) {
        ch = static_cast<char>(std::tolower(static_cast<unsigned char>(ch)));
    }
    return value;
}

std::string trimWhitespace(const std::string& value)
{
    size_t start = 0;
    while (start < value.size() && std::isspace(static_cast<unsigned char>(value[start]))) {
        ++start;
    }
    size_t end = value.size();
    while (end > start && std::isspace(static_cast<unsigned char>(value[end - 1]))) {
        --end;
    }
    return value.substr(start, end - start);
}

std::string joinStrings(const std::vector<std::string>& items, const std::string& sep)
{
    std::ostringstream oss;
    for (size_t i = 0; i < items.size(); ++i) {
        if (i > 0) {
            oss << sep;
        }
        oss << items[i];
    }
    return oss.str();
}

std::vector<const NoReencodeTrack*> audibleWaveTracks(const NoReencodeProjectSnapshot& snapshot)
{
    if (snapshot.tracks.empty()) {
        return {};
    }

    const bool anySolo = std::any_of(snapshot.tracks.begin(), snapshot.tracks.end(), [](const NoReencodeTrack& track) {
        return track.solo;
    });

    std::vector<const NoReencodeTrack*> result;
    for (const NoReencodeTrack& track : snapshot.tracks) {
        const bool audible = anySolo ? track.solo : !track.muted;
        if (audible && !track.clips.empty()) {
            result.push_back(&track);
        }
    }
    return result;
}

bool hasClipEdits(const NoReencodeTrack& track)
{
    if (track.clips.size() != 1) {
        return true;
    }
    const NoReencodeClip& clip = track.clips.front();
    return clip.trimLeft > 1e-4 || clip.trimRight > 1e-4;
}

std::vector<NoReencodeSegment> invertSegments(const std::vector<NoReencodeSegment>& segments, double mediaDuration)
{
    std::vector<std::pair<double, double> > clamped;
    for (const NoReencodeSegment& seg : segments) {
        if (seg.isSilence) {
            continue;
        }
        const double start = std::clamp(seg.start, 0.0, mediaDuration);
        const double end = std::clamp(seg.end, 0.0, mediaDuration);
        if (end - start > MIN_SEGMENT_SEC) {
            clamped.emplace_back(start, end);
        }
    }

    if (clamped.empty()) {
        return { NoReencodeSegment { 0.0, mediaDuration, {}, false } };
    }

    std::sort(clamped.begin(), clamped.end());

    std::vector<std::pair<double, double> > merged;
    merged.push_back(clamped.front());
    for (size_t i = 1; i < clamped.size(); ++i) {
        if (clamped[i].first <= merged.back().second + MIN_SEGMENT_SEC) {
            merged.back().second = std::max(merged.back().second, clamped[i].second);
        } else {
            merged.push_back(clamped[i]);
        }
    }

    std::vector<NoReencodeSegment> kept;
    double cursor = 0.0;
    for (const auto& [start, end] : merged) {
        if (start - cursor > MIN_SEGMENT_SEC) {
            kept.push_back(NoReencodeSegment { cursor, start, {}, false });
        }
        cursor = std::max(cursor, end);
    }
    if (mediaDuration - cursor > MIN_SEGMENT_SEC) {
        kept.push_back(NoReencodeSegment { cursor, mediaDuration, {}, false });
    }

    return kept;
}

NoReencodePlan planFromClips(const NoReencodeProjectSnapshot& snapshot, std::optional<double> sourceDurationSec,
                             const NoReencodePlanOptions& options, std::vector<std::string> warnings)
{
    NoReencodePlan plan;
    plan.mode = NoReencodeMode::Clips;
    plan.warnings = std::move(warnings);

    const std::vector<const NoReencodeTrack*> audible = audibleWaveTracks(snapshot);
    if (audible.empty()) {
        plan.error = "No audible audio tracks with clips to export.";
        return plan;
    }

    if (audible.size() > 1) {
        plan.error = "Export without re-encoding requires a single audible audio track (mixing multiple tracks requires re-encoding).";
        return plan;
    }

    const NoReencodeTrack& track = *audible.front();

    if (!snapshot.masterActiveEffects.empty()) {
        plan.warnings.push_back(
            "Master realtime effects are active (" + joinStrings(snapshot.masterActiveEffects, ", ")
            + "); they will not be applied in stream-copy export.");
    }
    if (!track.activeEffects.empty()) {
        plan.warnings.push_back(
            "Track realtime effects are active (" + joinStrings(track.activeEffects, ", ")
            + "); they will not be applied in stream-copy export.");
    }
    if (std::abs(track.volume - 1.0) > 1e-3) {
        plan.warnings.push_back("Track gain changes will not be applied in stream-copy export.");
    }
    if (std::abs(track.pan) > 1e-3) {
        plan.warnings.push_back("Track pan changes will not be applied in stream-copy export.");
    }

    std::vector<NoReencodeClip> sortedClips = track.clips;
    std::sort(sortedClips.begin(), sortedClips.end(), [](const NoReencodeClip& a, const NoReencodeClip& b) {
        if (a.playStart != b.playStart) {
            return a.playStart < b.playStart;
        }
        return a.playEnd < b.playEnd;
    });

    std::optional<double> prevPlayEnd;
    for (size_t idx = 0; idx < sortedClips.size(); ++idx) {
        const NoReencodeClip& clip = sortedClips[idx];

        if (clip.centShift != 0 || std::abs(clip.stretchRatio - 1.0) > 1e-4) {
            plan.warnings.push_back(
                "Clip " + std::to_string(idx + 1) + " has pitch or speed stretching; it will not be applied in stream-copy export.");
        }
        if (clip.hasNonUnitEnvelope) {
            plan.warnings.push_back(
                "Clip " + std::to_string(idx + 1) + " has volume envelope edits; envelopes will not be applied in stream-copy export.");
        }

        if (sourceDurationSec.has_value() && *sourceDurationSec > 0.0 && clip.sequenceDuration > 0.0) {
            const double diff = std::abs(clip.sequenceDuration - *sourceDurationSec);
            if (diff > DURATION_MISMATCH_TOLERANCE_SEC) {
                const std::string clipNum = std::to_string(idx + 1);
                plan.warnings.push_back(
                    "Clip " + clipNum + " underlying buffer duration differs from the original file duration. "
                    + "A destructive delete/cut inside the clip or a mismatched source file may shift stream-copy cut points.");
            }
        }

        const double start = clip.sourceStart();
        double end = clip.sourceEnd();
        if (sourceDurationSec.has_value() && *sourceDurationSec > 0.0) {
            end = std::min(end, *sourceDurationSec);
        }

        if (end - start <= MIN_SEGMENT_SEC) {
            continue;
        }

        if (prevPlayEnd.has_value()) {
            const double gap = clip.playStart - *prevPlayEnd;
            if (gap > GAP_THRESHOLD_SEC && options.preserveGaps && !options.invertLabels) {
                plan.segments.push_back(NoReencodeSegment { 0.0, gap, "silence", true });
            } else if (gap < -0.05) {
                plan.warnings.push_back(
                    "Clips " + std::to_string(idx) + " and " + std::to_string(idx + 1) + " overlap on the timeline.");
            }
        }

        plan.segments.push_back(NoReencodeSegment { start, end, clip.name, false });
        prevPlayEnd = clip.playEnd;
    }

    if (options.invertLabels) {
        double effectiveDuration = sourceDurationSec.value_or(0.0);
        if (effectiveDuration <= 0.0) {
            for (const NoReencodeClip& clip : sortedClips) {
                effectiveDuration = std::max(effectiveDuration, clip.sequenceDuration);
            }
        }
        if (effectiveDuration <= 0.0) {
            plan.segments.clear();
            plan.error = "Cannot invert segments without a known media duration.";
            return plan;
        }
        plan.segments = invertSegments(plan.segments, effectiveDuration);
    }

    if (plan.segments.empty()) {
        plan.error = "Resulting export plan has no non-empty segments.";
    }

    return plan;
}

NoReencodePlan planFromLabels(const NoReencodeProjectSnapshot& snapshot, std::optional<double> sourceDurationSec,
                              const NoReencodePlanOptions& options, std::vector<std::string> warnings)
{
    NoReencodePlan plan;
    plan.mode = NoReencodeMode::Labels;
    plan.warnings = std::move(warnings);

    const NoReencodeLabelTrack* selectedTrack = nullptr;
    int nonEmptyCount = 0;
    for (const NoReencodeLabelTrack& track : snapshot.labelTracks) {
        if (!track.labels.empty()) {
            if (!selectedTrack) {
                selectedTrack = &track;
            }
            ++nonEmptyCount;
        }
    }

    if (!selectedTrack) {
        plan.error = "Project contains no non-empty label tracks.";
        return plan;
    }

    if (nonEmptyCount > 1) {
        plan.warnings.push_back("Multiple non-empty label tracks found; using the first label track.");
    }

    std::vector<NoReencodeLabel> labels = selectedTrack->labels;
    std::sort(labels.begin(), labels.end(), [](const NoReencodeLabel& a, const NoReencodeLabel& b) {
        if (a.start != b.start) {
            return a.start < b.start;
        }
        return a.end < b.end;
    });

    const bool allPoints = std::all_of(labels.begin(), labels.end(), [](const NoReencodeLabel& lbl) {
        return lbl.isPoint();
    });

    if (allPoints) {
        if (options.invertLabels) {
            plan.error = "Invert mode requires region labels (start < end), not point labels.";
            return plan;
        }
        if (!sourceDurationSec.has_value() || *sourceDurationSec <= 0.0) {
            plan.error = "Point labels require a known source media duration.";
            return plan;
        }

        const double totalDur = *sourceDurationSec;
        if (labels.front().start > MIN_SEGMENT_SEC) {
            plan.segments.push_back(NoReencodeSegment { 0.0, std::min(labels.front().start, totalDur), {}, false });
        }
        for (size_t i = 0; i < labels.size(); ++i) {
            const double start = std::clamp(labels[i].start, 0.0, totalDur);
            const double nextStart = (i + 1 < labels.size()) ? labels[i + 1].start : totalDur;
            const double end = std::clamp(nextStart, start, totalDur);
            if (end - start > MIN_SEGMENT_SEC) {
                plan.segments.push_back(NoReencodeSegment { start, end, labels[i].title, false });
            }
        }
    } else {
        for (const NoReencodeLabel& lbl : labels) {
            if (lbl.isPoint()) {
                plan.warnings.push_back("Skipping point label '" + lbl.title + "' in a region-label track.");
                continue;
            }

            const double start = std::max(0.0, lbl.start);
            double end = lbl.end;
            if (sourceDurationSec.has_value() && *sourceDurationSec > 0.0) {
                if (start >= *sourceDurationSec) {
                    continue;
                }
                end = std::min(end, *sourceDurationSec);
            }
            if (end - start > MIN_SEGMENT_SEC) {
                plan.segments.push_back(NoReencodeSegment { start, end, lbl.title, false });
            }
        }

        if (options.invertLabels) {
            if (!sourceDurationSec.has_value() || *sourceDurationSec <= 0.0) {
                plan.segments.clear();
                plan.error = "Invert mode requires a known source media duration.";
                return plan;
            }
            plan.segments = invertSegments(plan.segments, *sourceDurationSec);
        }
    }

    if (plan.segments.empty()) {
        plan.error = "Resulting export plan has no non-empty segments.";
    }

    return plan;
}

bool isExistingFile(const muse::io::path_t& path)
{
    if (path.empty()) {
        return false;
    }
    const QFileInfo info(path.toQString());
    return info.exists() && info.isFile();
}

std::string fileStemLower(const muse::io::path_t& path)
{
    return toLowerAscii(QFileInfo(path.toQString()).completeBaseName().toStdString());
}

void collectCandidateStem(const std::string& rawName, std::set<std::string>& stems)
{
    const std::string cleaned = trimWhitespace(rawName);
    if (cleaned.empty()) {
        return;
    }

    stems.insert(toLowerAscii(cleaned));

    const QFileInfo info(QString::fromStdString(cleaned));
    const std::string base = trimWhitespace(info.completeBaseName().toStdString());
    if (!base.empty()) {
        stems.insert(toLowerAscii(base));
    }

    // Strip trailing stream number such as "recording 1"
    size_t pos = cleaned.size();
    while (pos > 0 && std::isdigit(static_cast<unsigned char>(cleaned[pos - 1]))) {
        --pos;
    }
    if (pos < cleaned.size() && pos > 0 && std::isspace(static_cast<unsigned char>(cleaned[pos - 1]))) {
        const std::string withoutNum = trimWhitespace(cleaned.substr(0, pos));
        if (!withoutNum.empty()) {
            stems.insert(toLowerAscii(withoutNum));
        }
    }
}

std::set<std::string> collectExpectedStems(const NoReencodeProjectSnapshot& snapshot)
{
    std::set<std::string> stems;
    collectCandidateStem(snapshot.projectName, stems);
    for (const NoReencodeTrack& track : snapshot.tracks) {
        collectCandidateStem(track.name, stems);
        for (const NoReencodeClip& clip : track.clips) {
            collectCandidateStem(clip.name, stems);
        }
    }
    return stems;
}

std::optional<double> expectedSequenceDuration(const NoReencodeProjectSnapshot& snapshot)
{
    double maxDuration = 0.0;
    for (const NoReencodeTrack& track : snapshot.tracks) {
        for (const NoReencodeClip& clip : track.clips) {
            maxDuration = std::max(maxDuration, clip.sequenceDuration);
        }
    }
    if (maxDuration > 0.0) {
        return maxDuration;
    }
    return std::nullopt;
}
}

bool isSupportedNoReencodeMediaPath(const muse::io::path_t& path)
{
    if (path.empty()) {
        return false;
    }

    const std::string ext = toLowerAscii(QFileInfo(path.toQString()).suffix().toStdString());
    static const std::set<std::string> mediaExtensions = {
        "mp3", "m4a", "aac", "opus", "ogg", "oga", "flac", "wav", "wave",
        "aif", "aiff", "mp2", "wma", "ac3", "wv", "mka", "mp4", "m4v",
        "mkv", "mov", "webm", "avi", "ts",
    };

    return mediaExtensions.count(ext) > 0;
}

NoReencodePlan buildNoReencodePlan(const NoReencodeProjectSnapshot& snapshot, std::optional<double> sourceDurationSec,
                                   const NoReencodePlanOptions& options)
{
    std::vector<std::string> warnings;
    NoReencodeMode resolvedMode = options.mode;

    if (resolvedMode == NoReencodeMode::Auto) {
        const bool hasLabels = std::any_of(snapshot.labelTracks.begin(), snapshot.labelTracks.end(),
                                           [](const NoReencodeLabelTrack& track) {
            return !track.labels.empty();
        });
        const std::vector<const NoReencodeTrack*> audible = audibleWaveTracks(snapshot);
        const bool hasWaves = !audible.empty();

        if (hasLabels && (!hasWaves || !hasClipEdits(*audible.front()))) {
            resolvedMode = NoReencodeMode::Labels;
        } else if (hasWaves) {
            resolvedMode = NoReencodeMode::Clips;
        } else if (hasLabels) {
            resolvedMode = NoReencodeMode::Labels;
        } else {
            NoReencodePlan emptyPlan;
            emptyPlan.error = "Project contains neither audible audio clips nor labels.";
            return emptyPlan;
        }
    }

    if (resolvedMode == NoReencodeMode::Labels) {
        return planFromLabels(snapshot, sourceDurationSec, options, std::move(warnings));
    }
    return planFromClips(snapshot, sourceDurationSec, options, std::move(warnings));
}

SilentMp3Frames synthesizeSilentMp3Frames(double durationSec, int sampleRate, int channels, int64_t bitRate)
{
    struct SampleRateSpec {
        int rate;
        int mpegVersionBits;
        int srIndex;
        int samplesPerFrame;
    };

    static constexpr SampleRateSpec SAMPLE_RATES[] = {
        { 44100, 3, 0, 1152 },
        { 48000, 3, 1, 1152 },
        { 32000, 3, 2, 1152 },
        { 22050, 2, 0, 576 },
        { 24000, 2, 1, 576 },
        { 16000, 2, 2, 576 },
        { 11025, 0, 0, 576 },
        { 12000, 0, 1, 576 },
        { 8000, 0, 2, 576 },
    };

    static constexpr int MPEG1_BITRATES[] = { 0, 32, 40, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320 };
    static constexpr int MPEG2_BITRATES[] = { 0, 8, 16, 24, 32, 40, 48, 56, 64, 80, 96, 112, 128, 144, 160 };

    SampleRateSpec spec = SAMPLE_RATES[0];
    for (const SampleRateSpec& candidate : SAMPLE_RATES) {
        if (candidate.rate == sampleRate) {
            spec = candidate;
            break;
        }
    }

    const bool isMpeg1 = (spec.mpegVersionBits == 3);
    const int* brTable = isMpeg1 ? MPEG1_BITRATES : MPEG2_BITRATES;
    const int minIndex = isMpeg1 ? 1 : 2;
    const int targetKbps = (bitRate > 0) ? static_cast<int>(bitRate / 1000) : (isMpeg1 ? 128 : 64);

    int bestBrIdx = minIndex;
    int bestDiff = std::abs(brTable[minIndex] - targetKbps);
    for (int i = minIndex + 1; i < 15; ++i) {
        const int diff = std::abs(brTable[i] - targetKbps);
        if (diff < bestDiff) {
            bestDiff = diff;
            bestBrIdx = i;
        }
    }

    const int frameSize = (spec.samplesPerFrame / 8) * (brTable[bestBrIdx] * 1000) / spec.rate;

    SilentMp3Frames result;
    result.sampleRate = spec.rate;
    result.samplesPerFrame = spec.samplesPerFrame;
    result.frameBytes.assign(static_cast<size_t>(frameSize), 0);
    result.frameBytes[0] = 0xFF;
    result.frameBytes[1] = static_cast<uint8_t>(0xE0 | (spec.mpegVersionBits << 3) | (1 << 1) | 1);
    result.frameBytes[2] = static_cast<uint8_t>((bestBrIdx << 4) | (spec.srIndex << 2));
    result.frameBytes[3] = (channels == 1) ? 0xC0 : 0x00;

    const double clampedDuration = std::max(0.0, durationSec);
    result.frameCount = std::max(1, static_cast<int>(std::llround(clampedDuration * spec.rate / spec.samplesPerFrame)));

    return result;
}

std::optional<muse::io::path_t> extractPathFromUndoDescription(const std::string& description)
{
    if (description.empty()) {
        return std::nullopt;
    }

    // Match UTF-8 curly quotes (“...”), straight double quotes ("..."), or single quotes ('...')
    static constexpr const char* OPEN_CURLY = "\xE2\x80\x9C";
    static constexpr const char* CLOSE_CURLY = "\xE2\x80\x9D";

    const auto extractBetween = [&description](const char* openToken, const char* closeToken) -> std::optional<std::string> {
        const size_t openPos = description.find(openToken);
        if (openPos == std::string::npos) {
            return std::nullopt;
        }
        const size_t valueStart = openPos + std::char_traits<char>::length(openToken);
        const size_t closePos = description.find(closeToken, valueStart);
        if (closePos == std::string::npos || closePos <= valueStart) {
            return std::nullopt;
        }
        return description.substr(valueStart, closePos - valueStart);
    };

    std::optional<std::string> extracted = extractBetween(OPEN_CURLY, CLOSE_CURLY);
    if (!extracted) {
        extracted = extractBetween("\"", "\"");
    }
    if (!extracted) {
        extracted = extractBetween("'", "'");
    }
    if (!extracted) {
        return std::nullopt;
    }

    const muse::io::path_t candidate(*extracted);
    if (!isSupportedNoReencodeMediaPath(candidate)) {
        return std::nullopt;
    }
    return candidate;
}

muse::io::path_t discoverOriginalMediaPath(const NoReencodeProjectSnapshot& snapshot, const DurationProbeFn& probeDuration)
{
    // 1. Direct path recorded when importing the media file into this project
    if (isSupportedNoReencodeMediaPath(snapshot.importedFilePath) && isExistingFile(snapshot.importedFilePath)) {
        return snapshot.importedFilePath;
    }

    // 2. Undo history descriptions (newest first)
    for (const std::string& desc : snapshot.undoDescriptions) {
        const std::optional<muse::io::path_t> fromUndo = extractPathFromUndoDescription(desc);
        if (fromUndo && isExistingFile(*fromUndo)) {
            return *fromUndo;
        }
    }

    const std::set<std::string> expectedStems = collectExpectedStems(snapshot);
    const std::optional<double> expectedDur = expectedSequenceDuration(snapshot);

    std::vector<muse::io::path_t> stemCandidates;
    std::set<std::string> seenCandidates;
    const auto addStemCandidate = [&](const muse::io::path_t& path) {
        if (!isSupportedNoReencodeMediaPath(path) || !isExistingFile(path)) {
            return;
        }
        const std::string canonical = QFileInfo(path.toQString()).canonicalFilePath().toStdString();
        const std::string key = canonical.empty() ? path.toStdString() : canonical;
        if (seenCandidates.insert(key).second) {
            stemCandidates.push_back(path);
        }
    };

    // 3. Recent files matching track/clip/project stem
    for (const muse::io::path_t& recent : snapshot.recentFiles) {
        if (!expectedStems.empty() && expectedStems.count(fileStemLower(recent)) > 0) {
            addStemCandidate(recent);
        }
    }

    // 4. Initial import directory and project directory matching stem
    std::vector<muse::io::path_t> searchDirs;
    if (!snapshot.initialImportDir.empty()) {
        searchDirs.push_back(snapshot.initialImportDir);
    }
    if (!snapshot.projectPath.empty()) {
        const QString parentDir = QFileInfo(snapshot.projectPath.toQString()).absolutePath();
        if (!parentDir.isEmpty()) {
            searchDirs.push_back(muse::io::path_t(parentDir));
        }
    }

    if (!expectedStems.empty()) {
        for (const muse::io::path_t& dirPath : searchDirs) {
            const QDir dir(dirPath.toQString());
            if (!dir.exists()) {
                continue;
            }
            const QFileInfoList entries = dir.entryInfoList(QDir::Files | QDir::Readable, QDir::Name);
            for (const QFileInfo& entry : entries) {
                const muse::io::path_t candidate(entry.absoluteFilePath());
                if (expectedStems.count(fileStemLower(candidate)) > 0) {
                    addStemCandidate(candidate);
                }
            }
        }
    }

    const auto matchesDuration = [&](const muse::io::path_t& candidate) -> bool {
        if (!expectedDur.has_value() || !probeDuration) {
            return false;
        }
        const std::optional<double> probed = probeDuration(candidate);
        return probed.has_value() && std::abs(*probed - *expectedDur) <= DISCOVERY_DURATION_TOLERANCE_SEC;
    };

    if (expectedDur.has_value() && probeDuration) {
        for (const muse::io::path_t& candidate : stemCandidates) {
            if (matchesDuration(candidate)) {
                return candidate;
            }
        }
    }

    if (!stemCandidates.empty()) {
        return stemCandidates.front();
    }

    // 5. Fallback if the user renamed the track: unique recent media file matching duration
    if (expectedDur.has_value() && probeDuration) {
        std::vector<muse::io::path_t> durationMatches;
        for (const muse::io::path_t& recent : snapshot.recentFiles) {
            if (isSupportedNoReencodeMediaPath(recent) && isExistingFile(recent) && matchesDuration(recent)) {
                durationMatches.push_back(recent);
            }
        }
        if (durationMatches.size() == 1) {
            return durationMatches.front();
        }
    }

    return {};
}
}
