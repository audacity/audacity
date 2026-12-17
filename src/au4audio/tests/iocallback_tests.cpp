/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <atomic>
#include <memory>
#include <vector>

#include "au3-project/Project.h"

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
TEST(IoCallbackTests, WhatIsPlayedFromASeekTargetOnTellsOfTheSeek)
{
    //! [GIVEN] a stream playing
    constexpr double endTime = 10.0;
    constexpr double seekTime = 1.0;
    constexpr double readAheadDuration = 0.0;
    auto device = std::make_unique<TestDevice>();
    auto& testDevice = *device;
    const auto project = AudacityProject::Create();
    LockFreeQueue<audio::AudioCallbackInfo> callbackInfos { 64 };
    LockFreeQueue<PlayedRange> playedRanges { 64 };
    const std::atomic<float> unitVolume { 1.f };
    constexpr bool followsPlayRegion = false;
    IoCallback stream { *project, 1, std::move(device), followsPlayRegion, callbackInfos, playedRanges, unitVolume,
                        readAheadDuration };
    stream.build({}, nullptr, std::nullopt);
    stream.setPlayRange(0.0, endTime, std::nullopt);
    stream.start();
    testDevice.playBlock();
    PlayedRange range;
    ASSERT_TRUE(playedRanges.Get(range));
    EXPECT_EQ(range.seeks, 0u);

    //! [WHEN] seeking
    stream.seek(seekTime);

    //! [THEN] what it plays next is from the target on, as of the seek
    EXPECT_EQ(stream.seeks(), 1u);
    testDevice.playBlock();
    while (playedRanges.Get(range)) {}
    EXPECT_DOUBLE_EQ(range.time, seekTime);
    EXPECT_EQ(range.seeks, 1u);
}
}
