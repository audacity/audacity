/*
 * Audacity: A Digital Audio Editor
 */
#include "TimeStretchingSpeedChanger.h"

#include "au3-time-and-pitch/StaffPad/TimeAndPitch.h"

#include <algorithm>
#include <cmath>

namespace {
constexpr int maxBlockSize = 1024;

//! What staffpad::TimeAndPitch gives is softer than what it takes by this much, at any speed: where it evens out its
//! overlapping windows, it divides by 1 + 1/16 instead of 1, so as to fade in from nothing without a click.
constexpr float stretcherGain = 16.0f / 17.0f;

//! As for the stretching of clips: a window of about 93 ms, whatever the sample rate
int FftSize(double sampleRate)
{
    return 1 << (12 + static_cast<int>(std::round(std::log2(sampleRate / 44100.0))));
}
}

TimeStretchingSpeedChanger::TimeStretchingSpeedChanger(double sampleRate, size_t numChannels)
    : mSampleRate(sampleRate), mNumChannels(numChannels)
{
    const int fftSize = FftSize(sampleRate);
    mTimeAndPitch = std::make_unique<staffpad::TimeAndPitch>(fftSize);
    mTimeAndPitch->setup(static_cast<int>(numChannels), maxBlockSize);

    mScratch.resize(2);
    for (std::vector<float>& scratch : mScratch) {
        scratch.resize(maxBlockSize);
    }

    SetSpeed(1.0);
}

TimeStretchingSpeedChanger::~TimeStretchingSpeedChanger() = default;

void TimeStretchingSpeedChanger::SetSpeed(double speed)
{
    speed = std::clamp(speed, MinSpeed, MaxSpeed);
    if (speed == mSpeed) {
        return;
    }
    mSpeed = speed;
    mTimeAndPitch->setTimeStretchAndPitchFactor(1.0 / mSpeed, 1.0);
}

double TimeStretchingSpeedChanger::Speed() const
{
    return mSpeed;
}

void TimeStretchingSpeedChanger::Process(const float* const* input, size_t frames, Channels& output)
{
    auto retrieve = [&]() {
        int available = mTimeAndPitch->getNumAvailableOutputSamples();
        while (available > 0) {
            const int count = std::min(available, maxBlockSize);
            float* scratch[2] = { mScratch[0].data(), mScratch[1].data() };
            mTimeAndPitch->retrieveAudio(scratch, count);
            for (size_t i = 0; i < mNumChannels; ++i) {
                std::vector<float>& out = output[i];
                const size_t start = out.size();
                out.insert(out.end(), scratch[i], scratch[i] + count);
                for (size_t k = start; k < out.size(); ++k) {
                    out[k] /= stretcherGain;
                }
            }
            available -= count;
        }
    };

    //! NOTE Fed up to the next analysis only, and emptied after it: what is ready has no more room than that
    size_t fed = 0;
    while (fed < frames) {
        const int toNextHop = std::max(1, mTimeAndPitch->getSamplesToNextHop());
        const int count = static_cast<int>(std::min<size_t>({ frames - fed, static_cast<size_t>(toNextHop),
                                                              static_cast<size_t>(maxBlockSize) }));
        const float* in[2] = { input[0] + fed, mNumChannels > 1 ? input[1] + fed : nullptr };
        mTimeAndPitch->feedAudio(in, count);
        fed += count;
        retrieve();
    }
}

size_t TimeStretchingSpeedChanger::OutputLatencyFrames(double speed) const
{
    // As staffpad::TimeAndPitch::getLatencySamplesForStretchRatio when slowing down. When speeding up, that says
    // the latency gets shorter, but measuring finds it doesn't.
    const double window = static_cast<double>(FftSize(mSampleRate));
    const double latency = window - window / 4.0 + 3.0;
    const double stretch = 1.0 / std::clamp(speed, MinSpeed, MaxSpeed);
    return static_cast<size_t>(stretch > 1.0 ? latency * (stretch * 2.0 / 3.0 + 1.0 / 3.0) : latency);
}

size_t TimeStretchingSpeedChanger::NumFramesHeld() const
{
    return static_cast<size_t>(std::llround(mTimeAndPitch->getNumOutputSamplesHeld()));
}

size_t TimeStretchingSpeedChanger::MaxPossibleLatency() const
{
    // The slower, the later
    return OutputLatencyFrames(MinSpeed);
}

size_t TimeStretchingSpeedChanger::MaxInputFramesWithoutOutput() const
{
    // It gives out once per hop, which is a part of the window
    return static_cast<size_t>(FftSize(mSampleRate));
}

void TimeStretchingSpeedChanger::Reset()
{
    mTimeAndPitch->reset();
    mTimeAndPitch->setTimeStretchAndPitchFactor(1.0 / mSpeed, 1.0);
}
