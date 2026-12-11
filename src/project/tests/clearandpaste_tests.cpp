/*
 * Audacity: A Digital Audio Editor
 */

#include <cmath>
#include <tuple>
#include <vector>

#include <gtest/gtest.h>
#include <QFile>
#include <QTemporaryDir>

#include "au3wrap/internal/au3project.h"
#include "au3-project/Project.h"
#include "au3-project-file-io/ProjectFileIO.h"
#include "au3-track/TimeWarper.h"
#include "au3-wave-track/WaveClip.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-xml/XMLFileReader.h"
#include "testing/testcontext.h"

namespace {
constexpr auto TEST_SAMPLE_RATE = 48000;
constexpr auto TIME_TOLERANCE = 1e-9;

//! The value of the samples of the processed audio ; the track's own audio is silent
constexpr auto PROCESSED_SAMPLE = 0.5f;

//! A project with one track holding a one-second silent clip
wxString projectXml()
{
    return wxString::Format(
        "<project version=\"1.3.0\" audacityversion=\"4.0.0\">"
        "<wavetrack rate=\"%d\" sampleformat=\"262159\" channel=\"0\" linked=\"0\">"
        "<waveclip offset=\"0\" trimLeft=\"0\" trimRight=\"0\" clipStretchRatio=\"1\">"
        "<sequence maxsamples=\"262144\" sampleformat=\"262159\" numsamples=\"%d\">"
        "<waveblock start=\"0\" blockid=\"-%d\"/>"
        "</sequence><envelope numpoints=\"0\"/></waveclip>"
        "</wavetrack></project>",
        TEST_SAMPLE_RATE, TEST_SAMPLE_RATE, TEST_SAMPLE_RATE);
}

struct ClipSpan {
    double start = 0.0;
    double end = 0.0;
};
}

namespace au::project {
//! `WaveTrack::ClearAndPaste` is how Equalization, Noise Reduction, Change Tempo, Change Pitch, Paulstretch,
//! the Nyquist effects and the generators write their result back: the region is cleared, and the
//! processed audio, in a track of its own, is pasted in its place.
//!
//! - `preserve` is whether the splits that were in the region, edges included, are put back.
//! - `merge` is whether the splits that the operation itself makes at the edges of the region are removed.
//!   It does not remove a split that was already at an edge.
class ClearAndPasteTests : public ::testing::Test
{
protected:
    QTemporaryDir m_directory;
    au3::Au3ProjectAccessor m_accessor { au::testutils::makeTestContext() };

    ::AudacityProject& project()
    {
        return *reinterpret_cast<::AudacityProject*>(m_accessor.au3ProjectPtr());
    }

    QString projectPath() const { return m_directory.filePath("clearandpaste.aup4"); }

    void SetUp() override
    {
        ASSERT_TRUE(QFile::copy(QString::fromUtf8(au_project_tests_DATA_ROOT) + "/data/empty.aup4", projectPath()));
        ASSERT_TRUE(m_accessor.load(projectPath().toStdString(), false));
        XMLFileReader reader;
        ASSERT_TRUE(reader.ParseString(&ProjectFileIO::Get(project()), projectXml()));
        // As loading a project does: only then has the track the rate of the XML
        ASSERT_TRUE(track().LinkConsistencyFix(true));
        ASSERT_EQ(track().GetRate(), TEST_SAMPLE_RATE);
    }

    void TearDown() override
    {
        m_accessor.close();
    }

    WaveTrack& track()
    {
        return **TrackList::Get(project()).Any<WaveTrack>().begin();
    }

    void splitAt(std::initializer_list<double> times)
    {
        for (const auto time : times) {
            ASSERT_TRUE(track().SplitAt(time).first);
        }
        ASSERT_EQ(track().SortedIntervalArray().size(), times.size() + 1);
    }

    //! Audio to paste, as the effects' processed audio, that can be told from the track's own
    std::shared_ptr<WaveTrack> processedAudio(double duration)
    {
        const auto processed = WaveTrackFactory::Get(project()).Create(floatSample, TEST_SAMPLE_RATE);
        const std::vector<float> samples(static_cast<size_t>(std::llround(duration * TEST_SAMPLE_RATE)), PROCESSED_SAMPLE);
        processed->Append(0, reinterpret_cast<constSamplePtr>(samples.data()), floatSample, samples.size());
        processed->Flush();
        return processed;
    }

    //! Replaces [t0, t1] with processed audio of that duration
    void clearAndPaste(double t0, double t1, bool preserve, bool merge)
    {
        track().ClearAndPaste(t0, t1, *processedAudio(t1 - t0), preserve, merge);
    }

    //! Replaces [t0, t1] with processed audio ending at `newT1`, what was after `t1` moving along,
    //! as the effects that change the duration without changing the tempo do
    void clearAndPasteOfOtherDuration(double t0, double t1, double newT1, bool preserve, bool merge)
    {
        const PasteTimeWarper warper { t1, newT1 };
        track().ClearAndPaste(t0, t1, *processedAudio(newT1 - t0), preserve, merge, &warper);
    }

    //! Replaces [t0, t1] with processed audio ending at `newT1`, what was in the region being scaled,
    //! as the effects that change the tempo do
    void clearAndPasteStretched(double t0, double t1, double newT1, bool preserve, bool merge)
    {
        const RegionTimeWarper warper { t0, t1, std::make_unique<LinearTimeWarper>(t0, t0, t1, newT1) };
        track().ClearAndPaste(t0, t1, *processedAudio(newT1 - t0), preserve, merge, &warper);
    }

    void expectClips(const std::vector<ClipSpan>& expected)
    {
        const auto clips = track().SortedIntervalArray();
        ASSERT_EQ(clips.size(), expected.size()) << describe(clips);
        for (size_t i = 0; i < expected.size(); ++i) {
            EXPECT_NEAR(clips[i]->GetPlayStartTime(), expected[i].start, TIME_TOLERANCE) << "start of clip " << i;
            EXPECT_NEAR(clips[i]->GetPlayEndTime(), expected[i].end, TIME_TOLERANCE) << "end of clip " << i;
        }
    }

    //! The track plays the processed audio in [t0, t1), and its own audio, silent, anywhere else
    void expectProcessedAudioWithin(double t0, double t1)
    {
        const auto numSamples = static_cast<size_t>(std::llround(track().GetEndTime() * TEST_SAMPLE_RATE));
        std::vector<float> samples(numSamples, -1.f);
        float* const buffer = samples.data();
        ASSERT_TRUE(track().GetFloats(0, 1, &buffer, sampleCount { 0 }, numSamples));
        const auto first = static_cast<size_t>(std::llround(t0 * TEST_SAMPLE_RATE));
        const auto last = static_cast<size_t>(std::llround(t1 * TEST_SAMPLE_RATE));
        for (size_t i = 0; i < numSamples; ++i) {
            const auto expected = i >= first && i < last ? PROCESSED_SAMPLE : 0.f;
            ASSERT_EQ(samples[i], expected) << "at sample " << i;
        }
    }

private:
    static std::string describe(const WaveTrack::IntervalHolders& clips)
    {
        std::string description = "clips:";
        for (const auto& clip : clips) {
            description += " [" + std::to_string(clip->GetPlayStartTime()) + ", " + std::to_string(clip->GetPlayEndTime()) + "]";
        }
        return description;
    }
};

//! Whether the splits are preserved
class ClearAndPastePreservingOrNotTests : public ClearAndPasteTests, public ::testing::WithParamInterface<bool>
{
};

INSTANTIATE_TEST_SUITE_P(Preserve, ClearAndPastePreservingOrNotTests, ::testing::Bool());

//! Whether the splits are preserved, and whether the edges are merged
class ClearAndPastePreservingOrNotMergingOrNotTests : public ClearAndPasteTests, public ::testing::WithParamInterface<std::tuple<bool,
                                                                                                                                 bool> >
{
};

INSTANTIATE_TEST_SUITE_P(PreserveAndMerge, ClearAndPastePreservingOrNotMergingOrNotTests,
                         ::testing::Combine(::testing::Bool(), ::testing::Bool()));

//! Whether the edges are merged
class ClearAndPasteMergingOrNotTests : public ClearAndPasteTests, public ::testing::WithParamInterface<bool>
{
};

INSTANTIATE_TEST_SUITE_P(Merge, ClearAndPasteMergingOrNotTests, ::testing::Bool());

// -- The region is inside a clip: the only splits are those that the operation makes --

TEST_P(ClearAndPastePreservingOrNotTests, InsideAClip_Merging_LeavesOneClip)
{
    //! [GIVEN] one clip

    //! [WHEN] a region inside of it is replaced, merging, preserving the splits or not
    clearAndPaste(0.3, 0.6, GetParam(), true /* merge */);

    //! [THEN] there still is one clip, with the processed audio in the region
    expectClips({ { 0.0, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}

TEST_P(ClearAndPastePreservingOrNotTests, InsideAClip_NotMerging_LeavesTheProcessedAudioInAClipOfItsOwn)
{
    //! [GIVEN] one clip

    //! [WHEN] a region inside of it is replaced, not merging, preserving the splits or not
    clearAndPaste(0.3, 0.6, GetParam(), false /* merge */);

    //! [THEN] the region is a clip of its own
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.6 }, { 0.6, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}

TEST_F(ClearAndPasteTests, InsideAClip_FromItsStart_Merging_LeavesOneClip)
{
    //! [GIVEN] one clip

    //! [WHEN] a region from its start to inside of it is replaced, merging
    constexpr auto preserve = true;
    constexpr auto merge = true;
    clearAndPaste(0.0, 0.6, preserve, merge);

    //! [THEN] there still is one clip
    expectClips({ { 0.0, 1.0 } });
    expectProcessedAudioWithin(0.0, 0.6);
}

TEST_F(ClearAndPasteTests, InsideAClip_ToItsEnd_Merging_LeavesOneClip)
{
    //! [GIVEN] one clip

    //! [WHEN] a region from inside of it to its end is replaced, merging
    constexpr auto preserve = true;
    constexpr auto merge = true;
    clearAndPaste(0.3, 1.0, preserve, merge);

    //! [THEN] there still is one clip
    expectClips({ { 0.0, 1.0 } });
    expectProcessedAudioWithin(0.3, 1.0);
}

TEST_P(ClearAndPastePreservingOrNotMergingOrNotTests, OverTheWholeClip_KeepsTheClipAndItsId)
{
    //! [GIVEN] one clip
    const auto [preserve, merge] = GetParam();
    const auto id = track().SortedIntervalArray().front()->GetId();

    //! [WHEN] all of it is replaced, whatever the options
    clearAndPaste(0.0, 1.0, preserve, merge);

    //! [THEN] there still is one clip, with the same ID
    expectClips({ { 0.0, 1.0 } });
    expectProcessedAudioWithin(0.0, 1.0);
    EXPECT_EQ(track().SortedIntervalArray().front()->GetId(), id);
}

// -- The region is a clip between two others: the splits at its edges were there before --

TEST_P(ClearAndPastePreservingOrNotMergingOrNotTests, OverAClipBetweenTwoOthers_KeepsTheSplitsAtItsEdges)
{
    //! [GIVEN] three contiguous clips
    const auto [preserve, merge] = GetParam();
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));

    //! [WHEN] the one in the middle is replaced, whatever the options
    clearAndPaste(0.3, 0.6, preserve, merge);

    //! [THEN] the splits at its edges, which were there before, still are
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.6 }, { 0.6, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}

TEST_F(ClearAndPasteTests, OverAClipBetweenTwoOthers_KeepsTheIdsOfTheClips)
{
    //! [GIVEN] three contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));
    std::vector<int64_t> ids;
    for (const auto& clip : track().SortedIntervalArray()) {
        ids.push_back(clip->GetId());
    }

    //! [WHEN] the one in the middle is replaced
    clearAndPaste(0.3, 0.6, true /* preserve */, true /* merge */);

    //! [THEN] the clips have the IDs they had
    const auto clips = track().SortedIntervalArray();
    ASSERT_EQ(clips.size(), ids.size());
    for (size_t i = 0; i < ids.size(); ++i) {
        EXPECT_EQ(clips[i]->GetId(), ids[i]) << "clip " << i;
    }
}

// -- One edge of the region is on a split that was there before, the other is inside a clip --

TEST_P(ClearAndPastePreservingOrNotTests, FromASplitToInsideAClip_Merging_KeepsTheSplitAndMergesTheOtherEdge)
{
    //! [GIVEN] two contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3 }));

    //! [WHEN] a region from the split to inside the second clip is replaced, merging, preserving the splits or not
    clearAndPaste(0.3, 0.6, GetParam(), true /* merge */);

    //! [THEN] the split, which was there before, still is, and there is none at the other edge of the region
    expectClips({ { 0.0, 0.3 }, { 0.3, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}

TEST_P(ClearAndPastePreservingOrNotTests, FromInsideAClipToASplit_Merging_KeepsTheSplitAndMergesTheOtherEdge)
{
    //! [GIVEN] two contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.6 }));

    //! [WHEN] a region from inside the first clip to the split is replaced, merging, preserving the splits or not
    clearAndPaste(0.3, 0.6, GetParam(), true /* merge */);

    //! [THEN] the split, which was there before, still is, and there is none at the other edge of the region
    expectClips({ { 0.0, 0.6 }, { 0.6, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}

TEST_P(ClearAndPastePreservingOrNotTests, FromASplitToInsideAClip_NotMerging_KeepsBothSplits)
{
    //! [GIVEN] two contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3 }));

    //! [WHEN] a region from the split to inside the second clip is replaced, not merging, preserving the splits or not
    clearAndPaste(0.3, 0.6, GetParam(), false /* merge */);

    //! [THEN] the region is a clip of its own
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.6 }, { 0.6, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}

// -- The region has splits inside --

TEST_F(ClearAndPasteTests, OverSplits_PreservingAndMerging_KeepsTheSplitsOnly)
{
    //! [GIVEN] three contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));

    //! [WHEN] a region from inside the first to inside the last is replaced, preserving the splits and merging
    clearAndPaste(0.2, 0.8, true /* preserve */, true /* merge */);

    //! [THEN] the splits are back, and there is none at the edges of the region
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.6 }, { 0.6, 1.0 } });
    expectProcessedAudioWithin(0.2, 0.8);
}

TEST_F(ClearAndPasteTests, OverSplits_NotPreservingAndMerging_LeavesOneClip)
{
    //! [GIVEN] three contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));

    //! [WHEN] a region from inside the first to inside the last is replaced, not preserving the splits, and merging
    clearAndPaste(0.2, 0.8, false /* preserve */, true /* merge */);

    //! [THEN] one clip remains
    expectClips({ { 0.0, 1.0 } });
    expectProcessedAudioWithin(0.2, 0.8);
}

TEST_F(ClearAndPasteTests, OverSplits_PreservingAndNotMerging_KeepsTheSplitsAndThoseAtTheEdges)
{
    //! [GIVEN] three contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));

    //! [WHEN] a region from inside the first to inside the last is replaced, preserving the splits, and not merging
    clearAndPaste(0.2, 0.8, true /* preserve */, false /* merge */);

    //! [THEN] the splits are back, and there are more at the edges of the region
    expectClips({ { 0.0, 0.2 }, { 0.2, 0.3 }, { 0.3, 0.6 }, { 0.6, 0.8 }, { 0.8, 1.0 } });
    expectProcessedAudioWithin(0.2, 0.8);
}

TEST_F(ClearAndPasteTests, OverSplits_NotPreservingAndNotMerging_LeavesTheProcessedAudioInAClipOfItsOwn)
{
    //! [GIVEN] three contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));

    //! [WHEN] a region from inside the first to inside the last is replaced, neither preserving the splits nor merging
    clearAndPaste(0.2, 0.8, false /* preserve */, false /* merge */);

    //! [THEN] the region is a clip of its own
    expectClips({ { 0.0, 0.2 }, { 0.2, 0.8 }, { 0.8, 1.0 } });
    expectProcessedAudioWithin(0.2, 0.8);
}

TEST_F(ClearAndPasteTests, OverSplits_Preserving_KeepsTheNamesOfTheClips)
{
    //! [GIVEN] three contiguous clips with names
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));
    const std::vector<wxString> names { "first", "second", "third" };
    {
        const auto clips = track().SortedIntervalArray();
        for (size_t i = 0; i < names.size(); ++i) {
            clips[i]->SetName(names[i]);
        }
    }

    //! [WHEN] a region from inside the first to inside the last is replaced, preserving the splits
    clearAndPaste(0.2, 0.8, true /* preserve */, true /* merge */);

    //! [THEN] the clips have the names they had
    const auto clips = track().SortedIntervalArray();
    ASSERT_EQ(clips.size(), names.size());
    for (size_t i = 0; i < names.size(); ++i) {
        EXPECT_EQ(clips[i]->GetName(), names[i]) << "clip " << i;
    }
}

// -- A clip in the region has trimmed audio --

TEST_F(ClearAndPasteTests, OverTheEndOfATrimmedClip_Preserving_KeepsItsTrimmedAudio)
{
    //! [GIVEN] two clips, the first of which has its last 0.1 s trimmed, leaving a gap
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.5 }));
    track().SortedIntervalArray().front()->TrimRight(0.1);
    ASSERT_NO_FATAL_FAILURE(expectClips({ { 0.0, 0.4 }, { 0.5, 1.0 } }));
    const auto trim = track().SortedIntervalArray().front()->GetTrimRight();
    ASSERT_GE(trim, 0.1);

    //! [WHEN] a region inside the first clip and reaching its end is replaced
    clearAndPaste(0.3, 0.4, true /* preserve */, true /* merge */);

    //! [THEN] the clip is as it was, trimmed audio included
    expectClips({ { 0.0, 0.4 }, { 0.5, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.4);
    EXPECT_NEAR(track().SortedIntervalArray().front()->GetTrimRight(), trim, TIME_TOLERANCE);
}

TEST_F(ClearAndPasteTests, OverTheStartOfATrimmedClip_Preserving_KeepsItsTrimmedAudio)
{
    //! [GIVEN] two clips, the second of which has its first 0.1 s trimmed, leaving a gap
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.5 }));
    track().SortedIntervalArray().back()->TrimLeft(0.1);
    ASSERT_NO_FATAL_FAILURE(expectClips({ { 0.0, 0.5 }, { 0.6, 1.0 } }));
    const auto trim = track().SortedIntervalArray().back()->GetTrimLeft();
    ASSERT_GE(trim, 0.1);

    //! [WHEN] a region from its start to inside of it is replaced
    clearAndPaste(0.6, 0.7, true /* preserve */, true /* merge */);

    //! [THEN] the clip is as it was, trimmed audio included
    expectClips({ { 0.0, 0.5 }, { 0.6, 1.0 } });
    expectProcessedAudioWithin(0.6, 0.7);
    EXPECT_NEAR(track().SortedIntervalArray().back()->GetTrimLeft(), trim, TIME_TOLERANCE);
}

TEST_P(ClearAndPasteMergingOrNotTests, OverAClipBetweenTwoOthers_Preserving_KeepsTheTrimmedAudioOnBothSidesOfItsEdges)
{
    //! [GIVEN] three contiguous clips, made by splitting one: each has the audio of the others trimmed
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));

    //! [WHEN] the one in the middle is replaced, preserving the splits, merging or not
    clearAndPaste(0.3, 0.6, true /* preserve */, GetParam());

    //! [THEN] every clip still has its trimmed audio, so that it can be untrimmed:
    //! at each edge, both the clip that ends there and the one that starts there
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.6 }, { 0.6, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
    const auto clips = track().SortedIntervalArray();
    EXPECT_NEAR(clips[0]->GetTrimLeft(), 0.0, TIME_TOLERANCE);
    EXPECT_NEAR(clips[0]->GetTrimRight(), 0.7, TIME_TOLERANCE);
    EXPECT_NEAR(clips[1]->GetTrimLeft(), 0.3, TIME_TOLERANCE);
    EXPECT_NEAR(clips[1]->GetTrimRight(), 0.4, TIME_TOLERANCE);
    EXPECT_NEAR(clips[2]->GetTrimLeft(), 0.6, TIME_TOLERANCE);
    EXPECT_NEAR(clips[2]->GetTrimRight(), 0.0, TIME_TOLERANCE);
}

// -- The processed audio has another duration than the region --

TEST_F(ClearAndPasteTests, ShorterAudio_InsideAClip_Merging_LeavesOneShorterClip)
{
    //! [GIVEN] one clip

    //! [WHEN] a region inside of it is replaced with audio half as long, merging
    clearAndPasteOfOtherDuration(0.3, 0.6, 0.45, true /* preserve */, true /* merge */);

    //! [THEN] there still is one clip, shorter by as much as the region is
    expectClips({ { 0.0, 0.85 } });
    expectProcessedAudioWithin(0.3, 0.45);
}

TEST_F(ClearAndPasteTests, LongerAudio_InsideAClip_Merging_LeavesOneLongerClip)
{
    //! [GIVEN] one clip

    //! [WHEN] a region inside of it is replaced with audio one and a half times as long, merging
    clearAndPasteOfOtherDuration(0.3, 0.6, 0.75, true /* preserve */, true /* merge */);

    //! [THEN] there still is one clip, longer by as much as the region is
    expectClips({ { 0.0, 1.15 } });
    expectProcessedAudioWithin(0.3, 0.75);
}

TEST_F(ClearAndPasteTests, ShorterAudio_InsideAClip_NotMerging_LeavesTheProcessedAudioInAClipOfItsOwn)
{
    //! [GIVEN] one clip

    //! [WHEN] a region inside of it is replaced with audio half as long, not merging
    clearAndPasteOfOtherDuration(0.3, 0.6, 0.45, true /* preserve */, false /* merge */);

    //! [THEN] the shorter region is a clip of its own, and what was after it has moved back
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.45 }, { 0.45, 0.85 } });
    expectProcessedAudioWithin(0.3, 0.45);
}

TEST_P(ClearAndPastePreservingOrNotMergingOrNotTests, ShorterAudio_OverAClipBetweenTwoOthers_KeepsTheSplitsAtItsEdges)
{
    //! [GIVEN] three contiguous clips
    const auto [preserve, merge] = GetParam();
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3, 0.6 }));

    //! [WHEN] the one in the middle is replaced with audio half as long, whatever the options
    clearAndPasteOfOtherDuration(0.3, 0.6, 0.45, preserve, merge);

    //! [THEN] the splits at its edges still are, the second where the shorter clip ends
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.45 }, { 0.45, 0.85 } });
    expectProcessedAudioWithin(0.3, 0.45);
}

TEST_P(ClearAndPastePreservingOrNotTests, ShorterAudio_FromASplitToInsideAClip_Merging_KeepsTheSplitAndMergesTheOtherEdge)
{
    //! [GIVEN] two contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.3 }));

    //! [WHEN] a region from the split to inside the second clip is replaced with audio half as long, merging,
    //! preserving the splits or not
    clearAndPasteOfOtherDuration(0.3, 0.6, 0.45, GetParam(), true /* merge */);

    //! [THEN] the split still is, and there is none where the shorter region ends
    expectClips({ { 0.0, 0.3 }, { 0.3, 0.85 } });
    expectProcessedAudioWithin(0.3, 0.45);
}

TEST_P(ClearAndPastePreservingOrNotTests, LongerAudio_FromInsideAClipToASplit_Merging_KeepsTheSplitAndMergesTheOtherEdge)
{
    //! [GIVEN] two contiguous clips
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.6 }));

    //! [WHEN] a region from inside the first clip to the split is replaced with audio one and a half times as long,
    //! merging, preserving the splits or not
    clearAndPasteOfOtherDuration(0.3, 0.6, 0.75, GetParam(), true /* merge */);

    //! [THEN] the split still is, where the longer region ends, and there is none where the region starts
    expectClips({ { 0.0, 0.75 }, { 0.75, 1.15 } });
    expectProcessedAudioWithin(0.3, 0.75);
}

TEST_F(ClearAndPasteTests, StretchedAudio_OverASplit_PreservingAndMerging_KeepsTheSplitWhereItWent)
{
    //! [GIVEN] a split in the middle of the region
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.45 }));

    //! [WHEN] the region is played twice as fast
    clearAndPasteStretched(0.3, 0.6, 0.45, true /* preserve */, true /* merge */);

    //! [THEN] the split is in the middle of the shorter region
    expectClips({ { 0.0, 0.375 }, { 0.375, 0.85 } });
    expectProcessedAudioWithin(0.3, 0.45);
}

TEST_F(ClearAndPasteTests, StretchedAudio_OverASplit_NotPreservingAndMerging_LeavesOneClip)
{
    //! [GIVEN] a split in the middle of the region
    ASSERT_NO_FATAL_FAILURE(splitAt({ 0.45 }));

    //! [WHEN] the region is played twice as fast, not preserving the splits
    clearAndPasteStretched(0.3, 0.6, 0.45, false /* preserve */, true /* merge */);

    //! [THEN] one clip remains
    expectClips({ { 0.0, 0.85 } });
    expectProcessedAudioWithin(0.3, 0.45);
}

// -- The region is not all in clips --

TEST_F(ClearAndPasteTests, OverAGap_Merging_FillsTheGap)
{
    //! [GIVEN] two clips with a gap between them
    track().SplitDelete(0.4, 0.5);
    ASSERT_NO_FATAL_FAILURE(expectClips({ { 0.0, 0.4 }, { 0.5, 1.0 } }));

    //! [WHEN] a region from inside the first to inside the second is replaced, not preserving the splits
    clearAndPaste(0.3, 0.6, false /* preserve */, true /* merge */);

    //! [THEN] one clip remains
    expectClips({ { 0.0, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}

TEST_F(ClearAndPasteTests, OverAGap_PreservingAndMerging_KeepsTheEdgesOfTheClips)
{
    //! [GIVEN] two clips with a gap between them
    track().SplitDelete(0.4, 0.5);
    ASSERT_NO_FATAL_FAILURE(expectClips({ { 0.0, 0.4 }, { 0.5, 1.0 } }));

    //! [WHEN] a region from inside the first to inside the second is replaced, preserving the splits
    clearAndPaste(0.3, 0.6, true /* preserve */, true /* merge */);

    //! [THEN] the clips have their edges back, with what was pasted in the gap between them
    expectClips({ { 0.0, 0.4 }, { 0.4, 0.5 }, { 0.5, 1.0 } });
    expectProcessedAudioWithin(0.3, 0.6);
}
}
