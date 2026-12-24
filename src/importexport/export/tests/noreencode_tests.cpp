/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <QDir>
#include <QFile>
#include <QTemporaryDir>

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <vector>

#include <wx/filename.h>

#include "au3-files/wxFileNameWrapper.h"
#include "au3-import-export/ExportPlugin.h"
#include "au3-import-export/ExportPluginRegistry.h"
#include "au3-import-export/ExportUtils.h"
#include "au3-import-export/Import.h"
#include "au3-import-export/ImportPlugin.h"
#include "au3-tags/Tags.h"
#include "au3-wave-track/WaveTrack.h"
#include "mod-ffmpeg/lib-ffmpeg-support/FFmpegFunctions.h"

#include "au3wrap/au3types.h"
#include "au3wrap/internal/au3project.h"
#include "au3wrap/internal/wxtypes_convert.h"
#include "au3wrap/tests/tracktemplatefactory.h"
#include "project/tests/testtools.h"

#include "../internal/au3/au3noreencodeexporter.h"
#include "../internal/noreencodeplan.h"

namespace au::importexport {
namespace {
constexpr double TEST_SAMPLE_RATE = 48000.0;
constexpr double TEST_DURATION = 2.0;
constexpr unsigned TEST_CHANNELS = 2;

class NullExportDelegate final : public ExportProcessorDelegate
{
public:
    bool IsCancelled() const override { return false; }
    bool IsStopped() const override { return false; }
    void SetStatusString(const TranslatableString&) override {}
    void OnProgress(double) override {}
};

struct StreamCopyFormat {
    const char* name;
    const char* extension;
    bool needsFFmpeg = false;
};

std::ostream& operator<<(std::ostream& os, const StreamCopyFormat& fmt)
{
    return os << fmt.name;
}

std::vector<std::vector<uint8_t> > readAudioPacketPayloads(const std::string& path)
{
    const std::shared_ptr<FFmpegFunctions> ffmpeg = FFmpegFunctions::Load();
    if (!ffmpeg) {
        return {};
    }

    auto ctx = ffmpeg->CreateAVFormatContext();
    if (!ctx) {
        return {};
    }

    const auto res = ctx->OpenInputContext(wxString::FromUTF8(path), nullptr, AVDictionaryWrapper(*ffmpeg));
    if (res != AVIOContextWrapper::OpenResult::Success) {
        return {};
    }

    int audioIdx = -1;
    for (unsigned int i = 0; i < ctx->GetStreamsCount(); ++i) {
        const AVStreamWrapper* st = ctx->GetStream(static_cast<int>(i));
        if (st && st->IsAudio()) {
            audioIdx = static_cast<int>(i);
            break;
        }
    }
    if (audioIdx < 0) {
        return {};
    }

    std::vector<std::vector<uint8_t> > packets;
    while (auto pkt = ctx->ReadNextPacket()) {
        if (pkt->GetStreamIndex() != audioIdx) {
            continue;
        }
        const uint8_t* data = pkt->GetData();
        const int size = pkt->GetSize();
        if (data && size > 0) {
            packets.emplace_back(data, data + size);
        }
    }
    return packets;
}

float peakAmplitudeInRange(const WaveTrack& track, double startSec, double endSec)
{
    const double rate = track.GetRate();
    const auto startSample = sampleCount(static_cast<int64_t>(std::llround(startSec * rate)));
    const auto endSample = sampleCount(static_cast<int64_t>(std::llround(endSec * rate)));
    if (endSample <= startSample) {
        return 0.0f;
    }

    const size_t len = (endSample - startSample).as_size_t();
    std::vector<float> buf(len, 0.0f);
    track.GetChannel(0)->GetFloats(buf.data(), startSample, len);

    float peak = 0.0f;
    for (float sample : buf) {
        peak = std::max(peak, std::abs(sample));
    }
    return peak;
}
}

TEST(NoReencodePlanTests, ClipTrimSplitAndReorder)
{
    NoReencodeProjectSnapshot snap;
    NoReencodeTrack track;
    track.name = "podcast";
    track.clips = {
        NoReencodeClip { 3.0, 5.0, 0.0, 1.0, 7.0, 10.0, 1.0, 0, false, "part2" },
        NoReencodeClip { 0.0, 3.0, 0.0, 6.0, 1.0, 10.0, 1.0, 0, false, "part1" },
    };
    snap.tracks.push_back(track);

    const NoReencodePlan plan = buildNoReencodePlan(snap, 10.0);
    ASSERT_TRUE(plan.ok()) << plan.error;
    EXPECT_TRUE(plan.warnings.empty());
    ASSERT_EQ(plan.segments.size(), 2u);
    EXPECT_FALSE(plan.segments[0].isSilence);
    EXPECT_DOUBLE_EQ(plan.segments[0].start, 6.0);
    EXPECT_DOUBLE_EQ(plan.segments[0].end, 9.0);
    EXPECT_FALSE(plan.segments[1].isSilence);
    EXPECT_DOUBLE_EQ(plan.segments[1].start, 1.0);
    EXPECT_DOUBLE_EQ(plan.segments[1].end, 3.0);
}

TEST(NoReencodePlanTests, TimelineGapInsertedAsSilenceWithoutWarnings)
{
    NoReencodeProjectSnapshot snap;
    NoReencodeTrack track;
    track.name = "interview";
    track.clips = {
        NoReencodeClip { 0.0, 2.0, 0.0, 0.0, 8.0, 10.0, 1.0, 0, false, "intro" },
        NoReencodeClip { 3.5, 6.5, 0.0, 5.0, 2.0, 10.0, 1.0, 0, false, "outro" },
    };
    snap.tracks.push_back(track);

    const NoReencodePlan plan = buildNoReencodePlan(snap, 10.0);
    ASSERT_TRUE(plan.ok()) << plan.error;
    EXPECT_TRUE(plan.warnings.empty());
    ASSERT_EQ(plan.segments.size(), 3u);

    EXPECT_FALSE(plan.segments[0].isSilence);
    EXPECT_DOUBLE_EQ(plan.segments[0].start, 0.0);
    EXPECT_DOUBLE_EQ(plan.segments[0].end, 2.0);

    EXPECT_TRUE(plan.segments[1].isSilence);
    EXPECT_DOUBLE_EQ(plan.segments[1].start, 0.0);
    EXPECT_DOUBLE_EQ(plan.segments[1].end, 1.5);

    EXPECT_FALSE(plan.segments[2].isSilence);
    EXPECT_DOUBLE_EQ(plan.segments[2].start, 5.0);
    EXPECT_DOUBLE_EQ(plan.segments[2].end, 8.0);
}

TEST(NoReencodePlanTests, CollapseGapsWhenDisabled)
{
    NoReencodeProjectSnapshot snap;
    NoReencodeTrack track;
    track.clips = {
        NoReencodeClip { 0.0, 2.0, 0.0, 0.0, 8.0, 10.0, 1.0, 0, false, "a" },
        NoReencodeClip { 4.0, 6.0, 0.0, 4.0, 4.0, 10.0, 1.0, 0, false, "b" },
    };
    snap.tracks.push_back(track);

    NoReencodePlanOptions opts;
    opts.preserveGaps = false;
    const NoReencodePlan plan = buildNoReencodePlan(snap, 10.0, opts);
    ASSERT_TRUE(plan.ok()) << plan.error;
    ASSERT_EQ(plan.segments.size(), 2u);
    EXPECT_FALSE(plan.segments[0].isSilence);
    EXPECT_FALSE(plan.segments[1].isSilence);
}

TEST(NoReencodePlanTests, AudibleTrackSelectionAndMultiTrackRejection)
{
    NoReencodeProjectSnapshot snap;
    NoReencodeTrack muted;
    muted.index = 0;
    muted.muted = true;
    muted.clips = { NoReencodeClip { 0.0, 5.0, 0.0, 0.0, 0.0, 5.0, 1.0, 0, false, "m" } };

    NoReencodeTrack audible;
    audible.index = 1;
    audible.clips = { NoReencodeClip { 0.0, 3.0, 0.0, 1.0, 1.0, 5.0, 1.0, 0, false, "a" } };

    snap.tracks = { muted, audible };
    const NoReencodePlan singlePlan = buildNoReencodePlan(snap, 5.0);
    ASSERT_TRUE(singlePlan.ok()) << singlePlan.error;
    ASSERT_EQ(singlePlan.segments.size(), 1u);
    EXPECT_DOUBLE_EQ(singlePlan.segments[0].start, 1.0);
    EXPECT_DOUBLE_EQ(singlePlan.segments[0].end, 4.0);

    snap.tracks[0].muted = false;
    const NoReencodePlan multiPlan = buildNoReencodePlan(snap, 5.0);
    EXPECT_FALSE(multiPlan.ok());
    EXPECT_FALSE(multiPlan.error.empty());

    snap.tracks[1].solo = true;
    const NoReencodePlan soloPlan = buildNoReencodePlan(snap, 5.0);
    ASSERT_TRUE(soloPlan.ok()) << soloPlan.error;
    EXPECT_DOUBLE_EQ(soloPlan.segments[0].start, 1.0);
}

TEST(NoReencodePlanTests, NonCopyableEditsGenerateWarnings)
{
    NoReencodeProjectSnapshot snap;
    snap.masterActiveEffects = { "Limiter" };

    NoReencodeTrack track;
    track.volume = 0.5;
    track.pan = -0.3;
    track.activeEffects = { "Reverb" };
    track.clips = {
        NoReencodeClip { 0.0, 4.0, 0.0, 0.0, 0.0, 7.0, 1.25, 100, true, "edited" },
    };
    snap.tracks.push_back(track);

    const NoReencodePlan plan = buildNoReencodePlan(snap, 10.0);
    ASSERT_TRUE(plan.ok()) << plan.error;
    EXPECT_GE(plan.warnings.size(), 7u);
}

TEST(NoReencodePlanTests, LabelsKeepInvertAndPointLabels)
{
    NoReencodeProjectSnapshot snap;
    NoReencodeLabelTrack labelTrack;
    labelTrack.labels = {
        NoReencodeLabel { 2.0, 4.0, "ad1" },
        NoReencodeLabel { 7.0, 8.0, "ad2" },
    };
    snap.labelTracks.push_back(labelTrack);

    NoReencodePlanOptions keepOpts;
    keepOpts.mode = NoReencodeMode::Labels;
    const NoReencodePlan keepPlan = buildNoReencodePlan(snap, 10.0, keepOpts);
    ASSERT_TRUE(keepPlan.ok()) << keepPlan.error;
    ASSERT_EQ(keepPlan.segments.size(), 2u);
    EXPECT_DOUBLE_EQ(keepPlan.segments[0].start, 2.0);
    EXPECT_DOUBLE_EQ(keepPlan.segments[0].end, 4.0);
    EXPECT_DOUBLE_EQ(keepPlan.segments[1].start, 7.0);
    EXPECT_DOUBLE_EQ(keepPlan.segments[1].end, 8.0);

    NoReencodePlanOptions invertOpts;
    invertOpts.mode = NoReencodeMode::Labels;
    invertOpts.invertLabels = true;
    const NoReencodePlan invertPlan = buildNoReencodePlan(snap, 10.0, invertOpts);
    ASSERT_TRUE(invertPlan.ok()) << invertPlan.error;
    ASSERT_EQ(invertPlan.segments.size(), 3u);
    EXPECT_DOUBLE_EQ(invertPlan.segments[0].start, 0.0);
    EXPECT_DOUBLE_EQ(invertPlan.segments[0].end, 2.0);
    EXPECT_DOUBLE_EQ(invertPlan.segments[1].start, 4.0);
    EXPECT_DOUBLE_EQ(invertPlan.segments[1].end, 7.0);
    EXPECT_DOUBLE_EQ(invertPlan.segments[2].start, 8.0);
    EXPECT_DOUBLE_EQ(invertPlan.segments[2].end, 10.0);

    NoReencodeProjectSnapshot pointSnap;
    NoReencodeLabelTrack pointTrack;
    pointTrack.labels = {
        NoReencodeLabel { 3.0, 3.0, "ch2" },
        NoReencodeLabel { 7.0, 7.0, "ch3" },
    };
    pointSnap.labelTracks.push_back(pointTrack);
    const NoReencodePlan pointPlan = buildNoReencodePlan(pointSnap, 10.0, keepOpts);
    ASSERT_TRUE(pointPlan.ok()) << pointPlan.error;
    ASSERT_EQ(pointPlan.segments.size(), 3u);
    EXPECT_DOUBLE_EQ(pointPlan.segments[0].start, 0.0);
    EXPECT_DOUBLE_EQ(pointPlan.segments[0].end, 3.0);
    EXPECT_DOUBLE_EQ(pointPlan.segments[1].start, 3.0);
    EXPECT_DOUBLE_EQ(pointPlan.segments[1].end, 7.0);
    EXPECT_DOUBLE_EQ(pointPlan.segments[2].start, 7.0);
    EXPECT_DOUBLE_EQ(pointPlan.segments[2].end, 10.0);
}

TEST(NoReencodePlanTests, ExtractPathFromUndoDescription)
{
    const auto curly = extractPathFromUndoDescription("Imported file \xE2\x80\x9C/tmp/podcast.mp3\xE2\x80\x9D?");
    ASSERT_TRUE(curly.has_value());
    EXPECT_EQ(curly->toStdString(), "/tmp/podcast.mp3");

    const auto single = extractPathFromUndoDescription("Imported '/home/user/track.m4a'");
    ASSERT_TRUE(single.has_value());
    EXPECT_EQ(single->toStdString(), "/home/user/track.m4a");

    const auto projectFile = extractPathFromUndoDescription("Opened \"/tmp/song.aup4\"");
    EXPECT_FALSE(projectFile.has_value());
}

TEST(NoReencodePlanTests, OriginalMediaDiscoveryPriority)
{
    QTemporaryDir dir;
    ASSERT_TRUE(dir.isValid());

    const auto touchFile = [&](const QString& name) -> muse::io::path_t {
        const QString fullPath = dir.filePath(name);
        QFile f(fullPath);
        EXPECT_TRUE(f.open(QIODevice::WriteOnly));
        f.write("dummy");
        f.close();
        return muse::io::path_t(fullPath);
    };

    const muse::io::path_t mp3A = touchFile("episode.mp3");
    const muse::io::path_t m4aB = touchFile("episode.m4a");

    NoReencodeProjectSnapshot snap;
    snap.importedFilePath = mp3A;
    snap.recentFiles = { m4aB };
    EXPECT_EQ(discoverOriginalMediaPath(snap), mp3A);

    snap.importedFilePath = muse::io::path_t();
    snap.undoDescriptions = { "Imported file \xE2\x80\x9C" + m4aB.toStdString() + "\xE2\x80\x9D?" };
    EXPECT_EQ(discoverOriginalMediaPath(snap), m4aB);

    snap.undoDescriptions.clear();
    snap.initialImportDir = muse::io::path_t(dir.path());
    NoReencodeTrack track;
    track.name = "episode";
    track.clips = { NoReencodeClip { 0.0, 12.0, 0.0, 0.0, 0.0, 12.0, 1.0, 0, false, "episode" } };
    snap.tracks = { track };

    const muse::io::path_t byDuration = discoverOriginalMediaPath(snap, [&](const muse::io::path_t& p) -> std::optional<double> {
        if (p == mp3A) {
            return 12.05;
        }
        return 99.0;
    });
    EXPECT_EQ(byDuration, mp3A);
}

TEST(NoReencodePlanTests, SynthesizeSilentMp3Frames)
{
    const SilentMp3Frames mpeg1Stereo = synthesizeSilentMp3Frames(1.0, 44100, 2, 128000);
    EXPECT_EQ(mpeg1Stereo.sampleRate, 44100);
    EXPECT_EQ(mpeg1Stereo.samplesPerFrame, 1152);
    EXPECT_EQ(mpeg1Stereo.frameBytes.size(), 417u);
    EXPECT_EQ(mpeg1Stereo.frameBytes[0], 0xFF);
    EXPECT_EQ(mpeg1Stereo.frameBytes[1], 0xFB);
    EXPECT_EQ(mpeg1Stereo.frameBytes[3], 0x00);
    EXPECT_NEAR(static_cast<double>(mpeg1Stereo.frameCount * mpeg1Stereo.samplesPerFrame) / 44100.0, 1.0, 0.03);

    const SilentMp3Frames mpeg2Mono = synthesizeSilentMp3Frames(0.5, 22050, 1, 64000);
    EXPECT_EQ(mpeg2Mono.sampleRate, 22050);
    EXPECT_EQ(mpeg2Mono.samplesPerFrame, 576);
    EXPECT_EQ(mpeg2Mono.frameBytes[0], 0xFF);
    EXPECT_EQ(mpeg2Mono.frameBytes[1], 0xF3);
    EXPECT_EQ(mpeg2Mono.frameBytes[3], 0xC0);
    EXPECT_NEAR(static_cast<double>(mpeg2Mono.frameCount * mpeg2Mono.samplesPerFrame) / 22050.0, 0.5, 0.03);
}

class NoReencodeStreamCopyTests : public ::testing::TestWithParam<StreamCopyFormat>
{
public:
    void SetUp() override
    {
        ASSERT_TRUE(m_dir.isValid());

        m_projectAccessor = std::make_shared<au3::Au3ProjectAccessor>(muse::modularity::globalCtx());

        const std::string source
            = (muse::String::fromUtf8(exporter_tests_DATA_ROOT) + "/../../../trackedit/tests/data/empty.aup4").toStdString();
        const std::string projectPath = m_dir.filePath("noreencode.aup4").toStdString();
        ASSERT_TRUE(testtools::copyFile(source, projectPath));

        ASSERT_TRUE(m_projectAccessor->load(muse::io::path_t(projectPath), false /*discardAutosave*/));

        au3::TrackTemplateFactory factory(project(), TEST_SAMPLE_RATE);
        factory.addTrackFromTemplate("track", {
                { 0.0, { { TEST_DURATION, au3::TrackTemplateFactory::createNoise } } }
            });
    }

    void TearDown() override
    {
        au3::Au3TrackList::Get(project()).Clear();
        m_projectAccessor->clearSavedState();
        m_projectAccessor->close();
        m_projectAccessor.reset();
    }

protected:
    au3::Au3Project& project() const
    {
        return *reinterpret_cast<au3::Au3Project*>(m_projectAccessor->au3ProjectPtr());
    }

    void requireFFmpeg(const StreamCopyFormat& fmt)
    {
        const std::shared_ptr<FFmpegFunctions> ffmpeg = FFmpegFunctions::Load();
        if (!ffmpeg) {
            if (std::getenv("CI")) {
                FAIL() << "FFmpeg is not available, but CI is expected to install FFmpeg";
            }
            GTEST_SKIP() << "FFmpeg is not available";
        }
        if (fmt.needsFFmpeg && !std::get<0>(ExportPluginRegistry::Get().FindFormat(wxString(fmt.name)))) {
            if (std::getenv("CI")) {
                FAIL() << "FFmpeg cannot export " << fmt.name;
            }
            GTEST_SKIP() << "FFmpeg cannot export " << fmt.name;
        }
    }

    void createSourceMediaFile(const StreamCopyFormat& fmt, const std::string& path)
    {
        auto [plugin, formatIndex] = ExportPluginRegistry::Get().FindFormat(wxString(fmt.name));
        ASSERT_NE(plugin, nullptr) << "no exporter for " << fmt.name;

        const std::unique_ptr<ExportOptionsEditor> editor = plugin->CreateOptionsEditor(formatIndex, nullptr);
        ASSERT_NE(editor, nullptr);
        const ExportProcessor::Parameters parameters = ExportUtils::ParametersFromEditor(*editor);

        Tags initialTags;
        initialTags.Clear();
        initialTags.SetTag(TAG_TITLE, wxT("Original Title"));
        initialTags.SetTag(TAG_ARTIST, wxT("Original Artist"));

        const std::unique_ptr<ExportProcessor> processor = plugin->CreateProcessor(formatIndex);
        ASSERT_NE(processor, nullptr);
        ASSERT_TRUE(processor->Initialize(project(), parameters, wxFileNameWrapper { wxFileName(wxString::FromUTF8(path)) },
                                          0.0, TEST_DURATION, false /*selectedOnly*/, TEST_SAMPLE_RATE, TEST_CHANNELS,
                                          nullptr, &initialTags));

        NullExportDelegate delegate;
        ASSERT_EQ(processor->Process(delegate), ExportResult::Success);
    }

    TrackHolders importFile(const std::string& path, Tags& tags)
    {
        TrackHolders tracks;
        std::optional<LibFileFormats::AcidizerTags> acidTags;
        TranslatableString errorMessage;
        EXPECT_TRUE(Importer::Get().Import(project(), wxString::FromUTF8(path), nullptr, &WaveTrackFactory::Get(project()),
                                           tracks, &tags, acidTags, errorMessage))
            << errorMessage.Translation().ToStdString();
        return tracks;
    }

    QTemporaryDir m_dir;
    std::shared_ptr<au3::Au3ProjectAccessor> m_projectAccessor;
};

TEST_P(NoReencodeStreamCopyTests, CutMiddleWithoutReencodingPreservesPacketsAndMetadata)
{
    const StreamCopyFormat& fmt = GetParam();
    requireFFmpeg(fmt);
    if (IsSkipped() || HasFatalFailure()) {
        return;
    }

    const std::string srcPath = m_dir.filePath(QString("source.") + fmt.extension).toStdString();
    const std::string outPath = m_dir.filePath(QString("cut.") + fmt.extension).toStdString();
    createSourceMediaFile(fmt, srcPath);
    if (HasFatalFailure()) {
        return;
    }

    const auto srcProbe = probeNoReencodeMedia(muse::io::path_t(srcPath));
    ASSERT_TRUE(srcProbe.ret) << srcProbe.ret.text();
    EXPECT_NEAR(srcProbe.val.durationSec, TEST_DURATION, 0.15);

    const std::vector<std::vector<uint8_t> > srcPackets = readAudioPacketPayloads(srcPath);
    ASSERT_GT(srcPackets.size(), 10u);

    Tags updatedTags;
    updatedTags.Clear();
    const wxString unicodeTitle = wxString::FromUTF8("Stream Copy \xC3\x9C" "nicode");
    updatedTags.SetTag(TAG_TITLE, unicodeTitle);
    updatedTags.SetTag(TAG_ARTIST, wxT("Lossless Artist"));

    const std::vector<NoReencodeSegment> segments {
        NoReencodeSegment { 0.0, 0.6, "part1", false },
        NoReencodeSegment { 1.4, 2.0, "part2", false },
    };

    const muse::Ret ret = exportStreamCopy(
        muse::io::path_t(srcPath), segments, muse::io::path_t(outPath), &updatedTags, true /*replaceMetadata*/);
    ASSERT_TRUE(ret) << ret.text();

    const auto outProbe = probeNoReencodeMedia(muse::io::path_t(outPath));
    ASSERT_TRUE(outProbe.ret) << outProbe.ret.text();
    EXPECT_EQ(outProbe.val.audioCodecName, srcProbe.val.audioCodecName);
    EXPECT_NEAR(outProbe.val.durationSec, 1.2, 0.2);

    // Every exported compressed audio packet must appear bit-for-bit in the original file.
    const std::vector<std::vector<uint8_t> > outPackets = readAudioPacketPayloads(outPath);
    ASSERT_GT(outPackets.size(), 4u);
    EXPECT_LT(outPackets.size(), srcPackets.size());

    const std::set<std::vector<uint8_t> > srcPacketSet(srcPackets.begin(), srcPackets.end());
    for (const auto& pkt : outPackets) {
        EXPECT_GT(srcPacketSet.count(pkt), 0u) << "Output packet was re-encoded instead of stream-copied";
    }

    Tags readTags;
    readTags.Clear();
    const TrackHolders imported = importFile(outPath, readTags);
    ASSERT_FALSE(imported.empty());
    EXPECT_EQ(au3::wxToStdString(readTags.GetTag(TAG_TITLE)), au3::wxToStdString(unicodeTitle));
    EXPECT_EQ(au3::wxToStdString(readTags.GetTag(TAG_ARTIST)), "Lossless Artist");
}

TEST_P(NoReencodeStreamCopyTests, TimelineGapInsertsSilenceWithoutReencodingOriginalClips)
{
    const StreamCopyFormat& fmt = GetParam();
    requireFFmpeg(fmt);
    if (IsSkipped() || HasFatalFailure()) {
        return;
    }

    const std::string srcPath = m_dir.filePath(QString("source_gap.") + fmt.extension).toStdString();
    const std::string outPath = m_dir.filePath(QString("with_gap.") + fmt.extension).toStdString();
    createSourceMediaFile(fmt, srcPath);
    if (HasFatalFailure()) {
        return;
    }

    const std::vector<std::vector<uint8_t> > srcPackets = readAudioPacketPayloads(srcPath);
    ASSERT_GT(srcPackets.size(), 10u);
    const std::set<std::vector<uint8_t> > srcPacketSet(srcPackets.begin(), srcPackets.end());

    const std::vector<NoReencodeSegment> segments {
        NoReencodeSegment { 0.0, 0.5, "part1", false },
        NoReencodeSegment { 0.0, 0.6, "silence", true },
        NoReencodeSegment { 1.4, 2.0, "part2", false },
    };

    const muse::Ret ret = exportStreamCopy(
        muse::io::path_t(srcPath), segments, muse::io::path_t(outPath), nullptr, false /*replaceMetadata*/);
    ASSERT_TRUE(ret) << ret.text();

    const auto outProbe = probeNoReencodeMedia(muse::io::path_t(outPath));
    ASSERT_TRUE(outProbe.ret) << outProbe.ret.text();
    EXPECT_NEAR(outProbe.val.durationSec, 1.7, 0.25);

    const std::vector<std::vector<uint8_t> > outPackets = readAudioPacketPayloads(outPath);
    ASSERT_GT(outPackets.size(), 10u);

    // First and last packets come verbatim from original audio clips (not re-encoded).
    EXPECT_GT(srcPacketSet.count(outPackets.front()), 0u);
    EXPECT_GT(srcPacketSet.count(outPackets.back()), 0u);

    Tags readTags;
    const TrackHolders imported = importFile(outPath, readTags);
    ASSERT_FALSE(imported.empty());

    const auto* waveTrack = dynamic_cast<const WaveTrack*>(imported.front().get());
    ASSERT_NE(waveTrack, nullptr);

    EXPECT_GT(peakAmplitudeInRange(*waveTrack, 0.08, 0.38), 0.01f);
    EXPECT_LT(peakAmplitudeInRange(*waveTrack, 0.65, 0.95), 1e-3f);
    EXPECT_GT(peakAmplitudeInRange(*waveTrack, 1.25, 1.55), 0.01f);
}

TEST_P(NoReencodeStreamCopyTests, OverwriteSourceFileInPlace)
{
    const StreamCopyFormat& fmt = GetParam();
    requireFFmpeg(fmt);
    if (IsSkipped() || HasFatalFailure()) {
        return;
    }

    const std::string mediaPath = m_dir.filePath(QString("inplace.") + fmt.extension).toStdString();
    createSourceMediaFile(fmt, mediaPath);
    if (HasFatalFailure()) {
        return;
    }

    const std::vector<NoReencodeSegment> segments {
        NoReencodeSegment { 0.0, 0.8, "trimmed", false },
    };

    const muse::Ret ret = exportStreamCopy(
        muse::io::path_t(mediaPath), segments, muse::io::path_t(mediaPath), nullptr, false /*replaceMetadata*/);
    ASSERT_TRUE(ret) << ret.text();

    const auto outProbe = probeNoReencodeMedia(muse::io::path_t(mediaPath));
    ASSERT_TRUE(outProbe.ret) << outProbe.ret.text();
    EXPECT_NEAR(outProbe.val.durationSec, 0.8, 0.2);
}

INSTANTIATE_TEST_SUITE_P(NoReencodeFormats, NoReencodeStreamCopyTests, ::testing::Values(
                             StreamCopyFormat { "MP3", "mp3", false },
                             StreamCopyFormat { "M4A", "m4a", true },
                             StreamCopyFormat { "Opus", "opus", false }),
                         [](const ::testing::TestParamInfo<StreamCopyFormat>& info) {
    return std::string(info.param.name);
});

TEST(NoReencodeSnapshotTests, CapturesLiveProjectClipsGapAndLabels)
{
    QTemporaryDir dir;
    ASSERT_TRUE(dir.isValid());

    auto projectAccessor = std::make_shared<au3::Au3ProjectAccessor>(muse::modularity::globalCtx());
    const std::string source
        = (muse::String::fromUtf8(exporter_tests_DATA_ROOT) + "/../../../trackedit/tests/data/empty.aup4").toStdString();
    const std::string projectPath = dir.filePath("snapshot.aup4").toStdString();
    ASSERT_TRUE(testtools::copyFile(source, projectPath));
    ASSERT_TRUE(projectAccessor->load(muse::io::path_t(projectPath), false /*discardAutosave*/));

    au3::Au3Project& proj = *reinterpret_cast<au3::Au3Project*>(projectAccessor->au3ProjectPtr());
    au3::TrackTemplateFactory factory(proj, TEST_SAMPLE_RATE);
    auto waveTrack = factory.createTrackFromTemplate("episode", {
            { 0.0, { { 0.5, au3::TrackTemplateFactory::createNoise } } },
            { 1.5, { { 0.5, au3::TrackTemplateFactory::createNoise } } },
        });
    waveTrack->SetName(wxT("episode"));
    factory.addTrackToProject(waveTrack);
    factory.addLabelTrackFromTemplate("chapters", {
            { 0.2, 0.8, "part" },
        });

    const NoReencodeProjectSnapshot snap = captureNoReencodeSnapshot(
        proj, muse::io::path_t(projectPath), muse::io::path_t("/tmp/episode.mp3"), {});

    ASSERT_EQ(snap.tracks.size(), 1u);
    EXPECT_EQ(snap.tracks[0].name, "episode");
    ASSERT_EQ(snap.tracks[0].clips.size(), 2u);
    EXPECT_EQ(snap.tracks[0].clips[0].name, "episode");
    EXPECT_NEAR(snap.tracks[0].clips[0].playStart, 0.0, 1e-3);
    EXPECT_NEAR(snap.tracks[0].clips[0].playEnd, 0.5, 1e-3);
    EXPECT_NEAR(snap.tracks[0].clips[1].playStart, 1.5, 1e-3);
    EXPECT_NEAR(snap.tracks[0].clips[1].playEnd, 2.0, 1e-3);
    ASSERT_EQ(snap.labelTracks.size(), 1u);
    ASSERT_EQ(snap.labelTracks[0].labels.size(), 1u);

    const NoReencodePlan plan = buildNoReencodePlan(snap, std::nullopt);
    ASSERT_TRUE(plan.ok()) << plan.error;
    EXPECT_EQ(plan.mode, NoReencodeMode::Clips);
    EXPECT_TRUE(plan.warnings.empty());
    ASSERT_EQ(plan.segments.size(), 3u);
    EXPECT_FALSE(plan.segments[0].isSilence);
    EXPECT_TRUE(plan.segments[1].isSilence);
    EXPECT_NEAR(plan.segments[1].duration(), 1.0, 1e-2);
    EXPECT_FALSE(plan.segments[2].isSilence);

    au3::Au3TrackList::Get(proj).Clear();
    projectAccessor->clearSavedState();
    projectAccessor->close();
}
}
