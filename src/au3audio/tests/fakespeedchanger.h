/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <cassert>
#include <cmath>
#include <cstddef>
#include <memory>
#include <vector>

#include "au3-time-and-pitch/SpeedChangerFactory.h"

namespace au::au3audio {
//! What a fake speed changer gives before it gives anything of what it took
constexpr float primingSample = -1.0f;
constexpr float positionStep = 1.0f / (1 << 20);

//! Changes the speed by skipping or repeating frames, so that each frame it gives is one that it took.
//! Produces output in bursts, like an overlap-add time stretcher typically does.
class FakeSpeedChanger final : public ISpeedChanger
{
public:
    FakeSpeedChanger(size_t numChannels, size_t latency, size_t burstSize)
        : m_latency(latency), m_burstSize(burstSize), m_taken(numChannels), m_ready(numChannels)
    {
        Reset();
    }

    unsigned long long numFramesTaken() const { return m_numFramesTaken; }

    void SetSpeed(double speed) override { m_speed = speed; }
    double Speed() const override { return m_speed; }

    void Process(const float* const* input, size_t frames, Channels& output) override
    {
        m_numFramesTaken += frames;
        for (size_t c = 0; c < m_taken.size(); ++c) {
            m_taken[c].insert(m_taken[c].end(), input[c], input[c] + frames);
        }
        while (static_cast<size_t>(m_readPosition) < m_taken[0].size()) {
            for (size_t c = 0; c < m_taken.size(); ++c) {
                m_ready[c].push_back(m_taken[c][static_cast<size_t>(m_readPosition)]);
            }
            m_readPosition += m_speed;
        }
        const size_t numToGive = m_ready[0].size() / m_burstSize * m_burstSize;
        for (size_t c = 0; c < m_ready.size(); ++c) {
            output[c].insert(output[c].end(), m_ready[c].begin(), m_ready[c].begin() + numToGive);
            m_ready[c].erase(m_ready[c].begin(), m_ready[c].begin() + numToGive);
        }
    }

    size_t OutputLatencyFrames(double) const override { return m_latency; }
    size_t NumFramesHeld() const override { return m_ready[0].size(); }
    size_t MaxPossibleLatency() const override { return m_latency; }
    size_t MaxInputFramesWithoutOutput() const override { return 4 * m_burstSize; }

    void Reset() override
    {
        m_readPosition = 0.0;
        for (size_t c = 0; c < m_taken.size(); ++c) {
            m_taken[c].clear();
            m_ready[c].assign(m_latency, primingSample);
        }
    }

private:
    const size_t m_latency;
    const size_t m_burstSize;
    double m_speed = 1.0;
    unsigned long long m_numFramesTaken = 0;
    Channels m_taken;
    double m_readPosition = 0.0;
    Channels m_ready;
};

constexpr size_t fakeTimeStretchingLatency = 3000;
constexpr size_t fakeTimeStretchingBurstSize = 256;

//! Those that a SpeedChangerSwitch was given last, for the speeds other than 1: at speed 1 it has the real one
struct FakeSpeedChangers {
    FakeSpeedChanger* resampling = nullptr;
    FakeSpeedChanger* timeStretching = nullptr;

    SpeedChangerFactory factory()
    {
        return [this](SpeedChangerType type, double sampleRate, size_t numChannels) -> std::unique_ptr<ISpeedChanger> {
            if (type == SpeedChangerType::Passthrough) {
                return MakeSpeedChanger(type, sampleRate, numChannels);
            }
            // As unlike each other as the real ones
            const bool resamples = type == SpeedChangerType::Resampling;
            auto speedChanger = resamples ? std::make_unique<FakeSpeedChanger>(numChannels, 3, 1)
                                : std::make_unique<FakeSpeedChanger>(numChannels, fakeTimeStretchingLatency,
                                                                     fakeTimeStretchingBurstSize);
            (resamples ? resampling : timeStretching) = speedChanger.get();
            return speedChanger;
        };
    }
};

//! A frame that tells its position, counting from 1: it isn't silence, nor a priming frame
inline float frameAt(const unsigned long long position)
{
    const auto value = static_cast<float>(position) * positionStep;
    assert(-1.f <= value && value <= 1.f);
    return static_cast<float>(position) * positionStep;
}

//! The position that a frame tells, or 0 for silence, or less for a priming frame
inline long long positionOf(const float frame)
{
    return std::llround(frame / positionStep);
}
}
