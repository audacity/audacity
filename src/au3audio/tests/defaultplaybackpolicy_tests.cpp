/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <limits>
#include <cmath>
#include <optional>
#include <utility>
#include <vector>

#include "au3-audio-devices/AudioIOBase.h"
#include "au3-audio-io/PlaybackSchedule.h"

#include "au3audio/internal/defaultplaybackpolicy.h"

using au::audio::ProjectPeriod;

namespace au::au3audio {
namespace {
//! A frame per second, for frames and times to read alike
constexpr double SAMPLE_RATE = 1.0;

//! Plays from `offset` to `end`, or loops `loop`, in frames at the stream's rate
struct FakePlaybackMapper final : audio::IPlaybackMapper
{
    ProjectPeriod deviceToProjectPeriod(audio::DevicePeriod period) const override
    {
        const auto index = period.sample;
        const auto maxLength = period.length < 0 ? std::numeric_limits<int64_t>::max() : period.length;
        const auto position = index + offset;
        if (loop && position >= loop->first) {
            const auto looped = loop->first + (position - loop->first) % (loop->second - loop->first);
            return { looped, std::min(maxLength, loop->second - looped), false };
        }
        const auto runEnd = loop ? loop->second : end;
        if (position >= runEnd) {
            return { runEnd, 0, true };
        }
        return { position, std::min(maxLength, runEnd - position), !loop && runEnd - position <= maxLength };
    }

    uint64_t version() const override { return changes; }
    void setSampleRate(double rate) override { sampleRate = rate; }
    void advanceDeviceClock(int64_t samples) override { advanced += samples; }
    bool hasPendingSeek() const override { return pendingSeek.has_value(); }
    void applyPendingSeek() override
    {
        offset = std::llround(*pendingSeek * sampleRate) - advanced;
        ++changes;
        pendingSeek.reset();
    }

    int64_t offset = 0;
    int64_t end = 0;
    std::optional<std::pair<int64_t, int64_t> > loop;
    uint64_t changes = 0;
    double sampleRate = 0.0;
    int64_t advanced = 0;
    std::optional<double> pendingSeek;
};
}

/**
 * @brief Drives a DefaultPlaybackPolicy the way AudioIO does, without a stream or mixers
 */
class DefaultPlaybackPolicyTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_mapper = std::make_shared<FakePlaybackMapper>();
    }

    //! As AudioIO::StartTransport
    void startStream(double startTime = 0.0)
    {
        AudioIOStartTransportOptions options;
        options.policyFactory = [this](const AudioIOStartTransportOptions&) {
            return std::make_unique<DefaultPlaybackPolicy>(m_mapper);
        };
        m_schedule.Init(0.0, 10.0, options, nullptr);
        m_schedule.mTimeQueue.Init(1000);
        // As the player, which asks for playback to start there
        m_mapper->pendingSeek = startTime;
        policy().Initialize(m_schedule, SAMPLE_RATE);
        m_schedule.SetSequenceTime(startTime);
        const double start = policy().Reposition(m_schedule).time;
        m_schedule.mTimeQueue.Prime(start);
    }

    PlaybackPolicy& policy() { return m_schedule.GetPolicy(); }

    //! As AudioIO::ProcessPlaybackSlices: the slices produced to fill `available` frames
    std::vector<PlaybackSlice> produce(size_t available)
    {
        std::vector<PlaybackSlice> slices;
        const PlaybackPolicy::Mixers noMixers;
        bool done = false;
        do {
            const auto slice = policy().GetPlaybackSlice(m_schedule, available);
            m_schedule.mTimeQueue.Producer(m_schedule, slice);
            slices.push_back(slice);
            available -= slice.frames;
            done = policy().RepositionPlayback(m_schedule, noMixers, slice.frames, available);
        } while (available && !done);
        return slices;
    }

    std::vector<size_t> producedFrames(size_t available)
    {
        std::vector<size_t> frames;
        for (const auto& slice : produce(available)) {
            frames.push_back(slice.toProduce);
        }
        return frames;
    }

    //! As the audio callback: `frames` were taken from the ring buffers; returns whether playback is done
    bool consume(unsigned long frames)
    {
        return policy().Done(m_schedule, frames);
    }

    double lastProducedTime() const { return m_schedule.mTimeQueue.GetLastTime(); }

    std::shared_ptr<FakePlaybackMapper> m_mapper;
    PlaybackSchedule m_schedule;
};

TEST_F(DefaultPlaybackPolicyTests, TellsTheMapperTheRateOfTheStream)
{
    startStream();

    EXPECT_EQ(m_mapper->sampleRate, SAMPLE_RATE);
}

TEST_F(DefaultPlaybackPolicyTests, StartsWhereTheMapperSays)
{
    //! [GIVEN] A loop from 200 to 400
    m_mapper->loop = { { 200, 400 } };

    //! [WHEN] The stream is started at the loop end
    startStream(400);

    //! [THEN] It starts at the loop start
    EXPECT_EQ(m_schedule.GetSequenceTime(), 200);
}

TEST_F(DefaultPlaybackPolicyTests, ProducesUpToTheEndThenStops)
{
    m_mapper->end = 1000;
    startStream(300);

    EXPECT_EQ(producedFrames(5000), (std::vector<size_t> { 700 }));
    EXPECT_EQ(lastProducedTime(), 1000);
}

TEST_F(DefaultPlaybackPolicyTests, ProducesSilenceAfterTheEndThatThePlayheadReportsAsTheEnd)
{
    //! [GIVEN] Playback to 100, shorter than a grain of the time queue
    m_mapper->end = 100;
    startStream();
    produce(5000);

    //! [WHEN] The producer's next pass
    const auto slices = produce(5000);

    //! [THEN] It fills the space with silence
    ASSERT_EQ(slices.size(), 1u);
    EXPECT_EQ(slices[0].frames, 5000u);
    EXPECT_EQ(slices[0].toProduce, 0u);

    //! [THEN] Which the callback, past the end, reports as the end time
    EXPECT_EQ(m_schedule.mTimeQueue.Consumer(TimeQueueGrainSize, SAMPLE_RATE), 100);
}

TEST_F(DefaultPlaybackPolicyTests, ProducesOneSliceForEachPassThroughTheLoop)
{
    //! [GIVEN] A loop from 200 to 400, played from 300
    m_mapper->loop = { { 200, 400 } };
    startStream(300);

    //! [THEN] Slices end at the loop end, the time queue following
    EXPECT_EQ(producedFrames(500), (std::vector<size_t> { 100, 200, 200 }));
    EXPECT_EQ(lastProducedTime(), 400);
}

TEST_F(DefaultPlaybackPolicyTests, IsDoneOnceTheCallbackConsumedUpToTheEnd_AndThePlayheadShowsIt)
{
    //! [GIVEN] Playback to 500, produced
    m_mapper->end = 500;
    startStream();
    produce(5000);

    //! [WHEN] The callback consumed up to the end
    EXPECT_FALSE(consume(400));
    EXPECT_FALSE(consume(100));
    EXPECT_EQ(m_mapper->advanced, 500);

    //! [THEN] It is done once the playhead shows the end too, though the callback went past it meanwhile
    EXPECT_FALSE(consume(100));
    m_schedule.SetSequenceTime(500);
    EXPECT_TRUE(consume(100));
}

TEST_F(DefaultPlaybackPolicyTests, FollowsAChangeOfTheEndWhilePlaying)
{
    //! [GIVEN] Playback to 500, of which 300 were produced
    m_mapper->end = 500;
    startStream();
    produce(300);

    //! [WHEN] The end moves to 1000, as when the played selection is extended
    m_mapper->end = 1000;
    ++m_mapper->changes;

    //! [THEN] Production goes on to the new end, once what it had planned to the old end is produced
    EXPECT_EQ(producedFrames(5000), (std::vector<size_t> { 200, 500 }));
    EXPECT_EQ(lastProducedTime(), 1000);
}

TEST_F(DefaultPlaybackPolicyTests, EndMovedAfterSilenceWasProducedPastItResumesAfterTheSilence)
{
    //! [GIVEN] Playback to 500, produced, and 300 of silence after it
    m_mapper->end = 500;
    startStream();
    produce(500);
    produce(300);

    //! [WHEN] The end moves to 2000, as when the played selection is extended
    m_mapper->end = 2000;
    ++m_mapper->changes;

    //! [THEN] The pass that finds the end moved produces silence first, and production resumes as far after the old end
    //! as the silence lasted
    EXPECT_EQ(producedFrames(100), (std::vector<size_t> { 0 }));
    EXPECT_EQ(producedFrames(5000), (std::vector<size_t> { 1100 }));
    EXPECT_EQ(lastProducedTime(), 2000);
}

TEST_F(DefaultPlaybackPolicyTests, SeekRestartsProductionFromWhereTheCallbackIs)
{
    //! [GIVEN] 600 produced, 200 of it consumed
    m_mapper->end = 2000;
    startStream();
    produce(600);
    consume(200);

    //! [WHEN] A seek to 1500 is requested
    m_mapper->pendingSeek = 1500;

    //! [THEN] AudioIO is told
    EXPECT_TRUE(policy().HasPendingSeek(m_schedule));

    //! [WHEN] AudioIO flushes and applies it
    policy().Flush(m_schedule);
    const auto landed = policy().ApplyPendingSeek(m_schedule);

    //! [THEN] Production restarts there, the mixers bounded by the end of the run
    EXPECT_FALSE(policy().HasPendingSeek(m_schedule));
    EXPECT_EQ(landed.time, 1500);
    EXPECT_EQ(m_schedule.GetSequenceTime(), 1500);
    EXPECT_EQ(landed.end, 2000);
    EXPECT_EQ(producedFrames(5000), (std::vector<size_t> { 500 }));
}
}
