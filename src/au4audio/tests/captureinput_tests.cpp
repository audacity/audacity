/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <map>
#include <utility>
#include <vector>

#include "../internal/captureinput.h"

namespace {
constexpr int TEST_FRAMES = 4;
constexpr float TEST_VOLUME = 0.5f;

//! Records what each channel of the main meter, and of each track's meter, got
class TestMeter final : public au::audio::IAudioMeter
{
public:
    void push(uint8_t channel, const InterleavedSampleData& data, const std::optional<TrackId>& trackId) override
    {
        auto& samples = trackId ? tracks[{ trackId->value, channel }] : main[channel];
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

    std::map<uint8_t, std::vector<float> > main;
    std::map<std::pair<int64_t, uint8_t>, std::vector<float> > tracks;
};
}

namespace au::au4audio {
TEST(CaptureInputTests, ReadsInterleavedWithTheVolumeApplied)
{
    const std::vector<float> left { 1.f, 2.f, 3.f, 4.f };
    const std::vector<float> right { -1.f, -2.f, -3.f, -4.f };
    const float* input[] { left.data(), right.data() };
    constexpr int numChannels = 2;
    CaptureInput capture { numChannels, TEST_FRAMES };

    const auto samples = capture.read(input, TEST_FRAMES, TEST_VOLUME);

    for (int i = 0; i < TEST_FRAMES; ++i) {
        EXPECT_FLOAT_EQ(samples[i * numChannels], left[i] * TEST_VOLUME);
        EXPECT_FLOAT_EQ(samples[i * numChannels + 1], right[i] * TEST_VOLUME);
    }
}

TEST(CaptureInputTests, MainMeterShowsTheLoudestChannelsOfInputsOfMoreThanTwo)
{
    //! [GIVEN] four channels, the louder of each side being the third and the second
    const std::vector<float> first { 0.1f, 0.1f, 0.1f, 0.1f };
    const std::vector<float> second { -0.4f, -0.4f, -0.4f, -0.4f };
    const std::vector<float> third { 0.3f, 0.3f, 0.3f, 0.3f };
    const std::vector<float> fourth { 0.2f, 0.2f, 0.2f, 0.2f };
    const float* input[] { first.data(), second.data(), third.data(), fourth.data() };
    constexpr int numChannels = 4;
    CaptureInput capture { numChannels, TEST_FRAMES };
    constexpr float unitVolume = 1.f;
    capture.read(input, TEST_FRAMES, unitVolume);

    //! [WHEN] it is metered, while monitoring
    TestMeter meter;
    capture.sendToMeter(meter, {}, {});

    //! [THEN] each side of the main meter shows the louder of its channels
    EXPECT_EQ(meter.main[0], third);
    EXPECT_EQ(meter.main[1], second);
}

TEST(CaptureInputTests, TrackMetersShowTheInputChannelsRoutedToThem)
{
    //! [GIVEN] a stereo input
    const std::vector<float> left { 0.2f, 0.4f, 0.6f, 0.8f };
    const std::vector<float> right { 0.4f, 0.6f, 0.8f, 1.f };
    const float* input[] { left.data(), right.data() };
    constexpr int numChannels = 2;
    CaptureInput capture { numChannels, TEST_FRAMES };
    constexpr float unitVolume = 1.f;
    capture.read(input, TEST_FRAMES, unitVolume);

    //! [WHEN] it is metered on a mono track, which takes both channels, and on a stereo track, each a channel
    constexpr int64_t monoTrack = 1;
    constexpr int64_t stereoTrack = 2;
    constexpr size_t mono = 1;
    constexpr size_t stereo = 2;
    const std::vector<MeteredTrackChannel> trackChannels {
        { monoTrack, 0, GetCaptureChannelSources(numChannels, mono, 0) },
        { stereoTrack, 0, GetCaptureChannelSources(numChannels, stereo, 0) },
        { stereoTrack, 1, GetCaptureChannelSources(numChannels, stereo, 1) },
    };
    TestMeter meter;
    capture.sendToMeter(meter, trackChannels, {});

    //! [THEN] the mono track shows their average, as it records it, and the stereo track each of them
    const auto& monoSamples = meter.tracks[{ monoTrack, 0 }];
    ASSERT_EQ(monoSamples.size(), left.size());
    for (size_t i = 0; i < left.size(); ++i) {
        EXPECT_FLOAT_EQ(monoSamples[i], (left[i] + right[i]) / 2);
    }
    EXPECT_EQ((meter.tracks[{ stereoTrack, 0 }]), left);
    EXPECT_EQ((meter.tracks[{ stereoTrack, 1 }]), right);
}
}
