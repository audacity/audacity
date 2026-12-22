/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <atomic>
#include <memory>
#include <utility>
#include <vector>

#include "au3-project/Project.h"

#include "playback/internal/playbackmapper.h"

#include "../internal/iocallback.h"

namespace {
constexpr double TEST_RATE = 44100.0;
constexpr int TEST_FRAMES = 64;
constexpr int TEST_CHANNELS = 2;

//! A device that plays, which the test calls back as it would
class TestDevice final : public au::audio::IDevice
{
public:
    double sampleRate() const override { return TEST_RATE; }
    int blockSize() const override { return TEST_FRAMES; }
    int numInputChannels() const override { return 0; }
    int numOutputChannels() const override { return TEST_CHANNELS; }
    double inputLatency() const override { return 0.0; }
    double outputLatency() const override { return 0.0; }
    void start(au::audio::IDeviceCallback& callback) override { this->callback = &callback; }
    void stop() override { callback = nullptr; }
    int xrunCount() const override { return 0; }

    void playBlock()
    {
        std::vector<float> left(TEST_FRAMES);
        std::vector<float> right(TEST_FRAMES);
        float* output[] { left.data(), right.data() };
        callback->process(nullptr, 0, output, TEST_CHANNELS, TEST_FRAMES);
    }

    au::audio::IDeviceCallback* callback = nullptr;
};
}

namespace au::au4audio {
class IoCallbackTests : public ::testing::Test
{
protected:
    //! A stream on a device the test calls back, playing what `playbackMapper` says once started
    void startStream()
    {
        constexpr double readAheadDuration = 0.0;
        auto device = std::make_unique<TestDevice>();
        m_device = device.get();
        m_stream = std::make_unique<IoCallback>(*m_project, 1, std::move(device), m_playbackMapper, m_callbackInfos, m_playedRanges,
                                                m_unitVolume, readAheadDuration);
        m_stream->build({}, nullptr, std::nullopt);
        m_stream->prepareToPlay();
        m_stream->start();
    }

    //! What the device played since last asked, merged where contiguous, in seconds
    std::vector<std::pair<double, double> > played()
    {
        std::vector<std::pair<double, double> > ranges;
        PlayedRange range;
        while (m_playedRanges.Get(range)) {
            const double end = range.time + range.frames / TEST_RATE;
            if (!ranges.empty() && ranges.back().second == range.time) {
                ranges.back().second = end;
            } else {
                ranges.push_back({ range.time, end });
            }
        }
        return ranges;
    }

    static double blocks(double count) { return count * TEST_FRAMES / TEST_RATE; }

    const std::shared_ptr<AudacityProject> m_project = AudacityProject::Create();
    const std::shared_ptr<playback::PlaybackMapper> m_playbackMapper = std::make_shared<playback::PlaybackMapper>();
    LockFreeQueue<audio::AudioCallbackInfo> m_callbackInfos { 64 };
    LockFreeQueue<PlayedRange> m_playedRanges { 64 };
    const std::atomic<float> m_unitVolume { 1.f };
    TestDevice* m_device = nullptr;
    std::unique_ptr<IoCallback> m_stream;
};

TEST_F(IoCallbackTests, WhatIsPlayedFromASeekTargetOnTellsOfTheSeek)
{
    //! [GIVEN] a stream playing
    const double endTime = blocks(100);
    const double seekTime = blocks(10);
    m_playbackMapper->setPlayableEnd(endTime);
    startStream();
    m_device->playBlock();
    PlayedRange range;
    ASSERT_TRUE(m_playedRanges.Get(range));
    EXPECT_EQ(range.seeks, 0u);

    //! [WHEN] seeking
    m_playbackMapper->seek(seekTime);

    //! [THEN] what it plays next is from the target on, as of the seek, once the device callback applied it
    EXPECT_EQ(m_stream->seeks(), 0u);
    m_device->playBlock();
    EXPECT_EQ(m_stream->seeks(), 1u);
    EXPECT_DOUBLE_EQ(m_stream->seekTime(), seekTime);
    while (m_playedRanges.Get(range)) {}
    EXPECT_DOUBLE_EQ(range.time, seekTime);
    EXPECT_EQ(range.seeks, 1u);
}

TEST_F(IoCallbackTests, PlaysToWhereThePlaybackMapperEndsIt)
{
    //! [GIVEN] a stream whose playable end is within its second block
    const double startTime = blocks(2);
    const double endTime = blocks(3.5);
    m_playbackMapper->setPlayableEnd(endTime);
    m_playbackMapper->seek(startTime);
    startStream();

    //! [WHEN] the device plays past it
    for (int i = 0; i < 3; ++i) {
        m_device->playBlock();
    }

    //! [THEN] it played to the end only
    using Ranges = std::vector<std::pair<double, double> >;
    EXPECT_EQ(played(), (Ranges { { startTime, endTime } }));
}

TEST_F(IoCallbackTests, LoopsAsThePlaybackMapperSays)
{
    //! [GIVEN] a stream looping a block and a half
    const double loopStart = blocks(1);
    const double loopEnd = blocks(2.5);
    m_playbackMapper->setPlayableEnd(blocks(100));
    m_playbackMapper->setLoop(playback::Loop { loopStart, loopEnd });
    m_playbackMapper->seek(loopStart);
    startStream();

    //! [WHEN] the device plays two blocks
    m_device->playBlock();
    m_device->playBlock();

    //! [THEN] it played the loop, then its start again
    using Ranges = std::vector<std::pair<double, double> >;
    EXPECT_EQ(played(), (Ranges { { loopStart, loopEnd }, { loopStart, loopStart + blocks(0.5) } }));
}
}
