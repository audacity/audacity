/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <algorithm>
#include <cmath>
#include <vector>

#include "au3-audio-devices/VarispeedDevice.h"
#include "au3-time-and-pitch/SpeedChangerFactory.h"
#include "au3-time-and-pitch/SpeedChangers/SpeedChangerSwitch.h"

#include "../internal/speedchangingdevice.h"

namespace {
constexpr double TEST_RATE = 44100.0;
constexpr int TEST_BLOCK_SIZE = 512;
constexpr int TEST_NUM_CHANNELS = 2;
constexpr int TEST_NUM_CALLBACKS = 100;

//! A device that plays, which the test calls back as it would
class TestDevice final : public au::audio::IDevice
{
public:
    double sampleRate() const override { return TEST_RATE; }
    int blockSize() const override { return TEST_BLOCK_SIZE; }
    int numInputChannels() const override { return 0; }
    int numOutputChannels() const override { return TEST_NUM_CHANNELS; }
    double inputLatency() const override { return 0.0; }
    double outputLatency() const override { return 0.0; }
    void start(au::audio::IDeviceCallback& callback) override { this->callback = &callback; }
    void stop() override { callback = nullptr; }
    int xrunCount() const override { return 0; }

    au::audio::IDeviceCallback* callback = nullptr;
};

//! Counts what it gives, and the clock ratio it gives it at
class CountingCallback final : public au::audio::IDeviceCallback
{
public:
    explicit CountingCallback(const au::audio::IDevice& device)
        : m_device{device} {}

    void process(const float* const*, int, float* const* output, int numOutputChannels, int frames) override
    {
        for (int ch = 0; ch < numOutputChannels; ++ch) {
            std::fill_n(output[ch], frames, 0.f);
        }
        numFrames += frames;
        mostAtOnce = std::max(mostAtOnce, frames);
        clockRatio = m_device.clockRatio();
    }

    long long numFrames = 0;
    int mostAtOnce = 0;
    double clockRatio = 0.0;

private:
    const au::audio::IDevice& m_device;
};
}

namespace au::au4audio {
TEST(SpeedChangingDeviceTests, CallsBackForAsManyFramesAsTheSpeedSays)
{
    //! [GIVEN] a device that plays through a VarispeedDevice, at twice the speed
    const auto speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
    VarispeedDevice varispeed { speedChanger };
    constexpr double speed = 2.0;
    varispeed.SetSpeed(speed);
    auto device = std::make_unique<TestDevice>();
    auto& testDevice = *device;
    SpeedChangingDevice speedChanging { std::move(device), varispeed, *speedChanger };
    CountingCallback callback { speedChanging };
    speedChanging.start(callback);
    ASSERT_NE(testDevice.callback, nullptr);

    //! [WHEN] the device plays a while
    std::vector<std::vector<float> > output(TEST_NUM_CHANNELS, std::vector<float>(TEST_BLOCK_SIZE));
    float* const outputPointers[] { output[0].data(), output[1].data() };
    for (int i = 0; i < TEST_NUM_CALLBACKS; ++i) {
        testDevice.callback->process(nullptr, 0, outputPointers, TEST_NUM_CHANNELS, TEST_BLOCK_SIZE);
    }

    //! [THEN] what the callback gave, less what the speed changer holds, is twice what played, given at most
    //! MaxEngineBlockSize frames at a time, at clock ratio 2
    constexpr long long numPlayed = static_cast<long long>(TEST_NUM_CALLBACKS) * TEST_BLOCK_SIZE;
    const double numHeard = static_cast<double>(callback.numFrames) - varispeed.NumEngineFramesHeld();
    EXPECT_NEAR(numHeard, numPlayed * speed, TEST_BLOCK_SIZE);
    EXPECT_LE(callback.mostAtOnce, static_cast<int>(VarispeedDevice::MaxEngineBlockSize));
    EXPECT_LE(callback.mostAtOnce, speedChanging.blockSize());
    EXPECT_DOUBLE_EQ(callback.clockRatio, speed);
    EXPECT_DOUBLE_EQ(speedChanging.nextClockRatio(), speed);

    //! [WHEN] it stops
    speedChanging.stop();

    //! [THEN] the clock runs as the device's again
    EXPECT_DOUBLE_EQ(varispeed.ClockRatio(), 1.0);
}
}
