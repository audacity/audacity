/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "au3audio/internal/au3audiometersender.h"

namespace au::au3audio {
namespace {
struct FakeMeter : audio::IAudioMeter
{
    void start(double rate, audio::IAudioMeterSource& s) override
    {
        sampleRate = rate;
        source = &s;
    }

    void stop() override
    {
        sampleRate.reset();
        source = nullptr;
    }

    muse::async::Channel<audio::audioch_t, audio::MeterSignal> dataChanged(const std::optional<TrackId>&) override { return {}; }

    int pull()
    {
        int count = 0;
        Level level;
        while (source && source->pop(level)) {
            ++count;
        }
        return count;
    }

    std::optional<double> sampleRate;
    audio::IAudioMeterSource* source = nullptr;
};

void pushOnce(Au3AudioMeterSender& sender)
{
    const float sample = 0.f;
    sender.push(0, IMeterSender::InterleavedSampleData { &sample, 1, 1, TimePoint {} }, std::nullopt);
}
}

TEST(Au3AudioMeterSenderTests, RetargetingWhileRunningMovesTheStreamToTheNewMeter)
{
    const auto first = std::make_shared<FakeMeter>();
    const auto second = std::make_shared<FakeMeter>();
    Au3AudioMeterSender sender;
    sender.setTarget(first);
    sender.start(48000.0);
    pushOnce(sender);
    EXPECT_EQ(first->pull(), 1);

    pushOnce(sender);
    sender.setTarget(second);
    pushOnce(sender);

    EXPECT_FALSE(first->sampleRate.has_value());
    EXPECT_EQ(first->source, nullptr);
    EXPECT_EQ(second->sampleRate, 48000.0);
    EXPECT_EQ(second->pull(), 2);

    sender.stop();
    EXPECT_FALSE(second->sampleRate.has_value());
}

TEST(Au3AudioMeterSenderTests, RetargetingWhileStoppedStartsNothing)
{
    const auto meter = std::make_shared<FakeMeter>();
    Au3AudioMeterSender sender;
    sender.setTarget(meter);
    EXPECT_FALSE(meter->sampleRate.has_value());
    EXPECT_EQ(meter->source, nullptr);
}
}
