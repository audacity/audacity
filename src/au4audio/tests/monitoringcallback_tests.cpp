/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <map>
#include <utility>
#include <vector>

#include "au3-project/Project.h"

#include "../internal/monitoringcallback.h"

namespace {
constexpr double TEST_RATE = 44100.0;
constexpr int TEST_FRAMES = 4;

//! A device that records, which the test calls back as it would
class TestDevice final : public au::audio::IDevice
{
public:
    explicit TestDevice(int numInputChannels)
        : m_numInputChannels{numInputChannels} {}

    double sampleRate() const override { return TEST_RATE; }
    int blockSize() const override { return TEST_FRAMES; }
    int numInputChannels() const override { return m_numInputChannels; }
    int numOutputChannels() const override { return 0; }
    double inputLatency() const override { return 0.0; }
    double outputLatency() const override { return 0.0; }
    void start(au::audio::IDeviceCallback& callback) override { this->callback = &callback; }
    void stop() override { callback = nullptr; }
    int xrunCount() const override { return 0; }

    au::audio::IDeviceCallback* callback = nullptr;

private:
    const int m_numInputChannels;
};

//! Records what each channel of each track's meter got
class TestMeter final : public au::audio::IAudioMeter
{
public:
    void push(uint8_t channel, const InterleavedSampleData& data, const std::optional<TrackId>& trackId) override
    {
        if (!trackId) {
            return;
        }
        auto& samples = tracks[{ trackId->value, channel }];
        samples.clear();
        for (size_t i = 0; i < data.frames; ++i) {
            samples.push_back(data.buffer[i * data.nChannels]);
        }
    }
    void start(double) override {}
    void stop() override {}
    muse::async::Channel<au::audio::audioch_t, au::audio::MeterSignal> dataChanged(const std::optional<TrackId>&) override
    {
        return {};
    }

    std::map<std::pair<int64_t, uint8_t>, std::vector<float> > tracks;
};
}

namespace au::au4audio {
TEST(MonitoringCallbackTests, MetersOfTheMonitoredTracksShowTheInputAsItWouldBeRecorded)
{
    //! [GIVEN] the stereo input of a device, monitored
    const std::vector<float> left { 0.2f, 0.4f, 0.6f, 0.8f };
    const std::vector<float> right { 0.4f, 0.6f, 0.8f, 1.f };
    const float* input[] { left.data(), right.data() };
    constexpr int numChannels = 2;
    auto device = std::make_unique<TestDevice>(numChannels);
    auto& testDevice = *device;
    const auto meter = std::make_shared<TestMeter>();
    const std::atomic<float> unitVolume { 1.f };
    const auto project = AudacityProject::Create();
    constexpr bool playThrough = false;
    MonitoringCallback monitoring { *project, std::move(device), playThrough, meter, unitVolume, std::nullopt };

    //! [WHEN] a mono and a stereo track would record it
    constexpr int64_t monoTrack = 1;
    constexpr int64_t stereoTrack = 2;
    constexpr size_t mono = 1;
    constexpr size_t stereo = 2;
    monitoring.setMeteredTracks({ { monoTrack, mono }, { stereoTrack, stereo } });
    monitoring.start();
    ASSERT_NE(testDevice.callback, nullptr);
    testDevice.callback->process(input, numChannels, nullptr, 0, TEST_FRAMES);

    //! [THEN] the mono track shows their average, and the stereo track each of them
    const auto& monoSamples = meter->tracks[{ monoTrack, 0 }];
    ASSERT_EQ(monoSamples.size(), left.size());
    for (size_t i = 0; i < left.size(); ++i) {
        EXPECT_FLOAT_EQ(monoSamples[i], (left[i] + right[i]) / 2);
    }
    EXPECT_EQ((meter->tracks[{ stereoTrack, 0 }]), left);
    EXPECT_EQ((meter->tracks[{ stereoTrack, 1 }]), right);

    //! [WHEN] no track would record it anymore
    meter->tracks.clear();
    monitoring.setMeteredTracks({});
    testDevice.callback->process(input, numChannels, nullptr, 0, TEST_FRAMES);

    //! [THEN] no track's meter shows it
    EXPECT_TRUE(meter->tracks.empty());
}
}
