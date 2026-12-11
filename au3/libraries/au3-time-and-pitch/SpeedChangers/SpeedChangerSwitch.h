/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "au3-time-and-pitch/SpeedChangerFactory.h"

#include <atomic>
#include <cstddef>
#include <memory>

class TIME_AND_PITCH_API SpeedChangerSwitch final : public ISpeedChanger
{
public:
    explicit SpeedChangerSwitch(SpeedChangerFactory speedChangerFactory, double crossfadeSeconds = 0.01);
    ~SpeedChangerSwitch() override = default;

    void SetPreservePitch(bool preserve);

    void Prepare(double sampleRate, size_t numChannels);
    void Release();

    void SetSpeed(double speed) override;
    double Speed() const override;
    void Process(const float* const* input, size_t frames, Channels& output) override;
    void Reset() override;

    /**
     * @brief how many leading frames only contain latency silence and can be discarded.
     */
    size_t OutputLatencyFrames(double speed) const override;
    /**
     * @return how many output frames remain to be flushed.
     */
    size_t NumFramesHeld() const override;
    /**
     * @return that of the later of its speed changers
     */
    size_t MaxPossibleLatency() const override;

private:
    struct Lane {
        ISpeedChanger* speedChanger = nullptr;
        size_t numPrimingFramesToDiscard = 0;
        //! What it gave that waits for the crossfade
        Channels pendingOutput;

        void Clear();
    };

    ISpeedChanger& WantedSpeedChanger() const;
    void Start(Lane& lane, ISpeedChanger& speedChanger);
    static size_t Feed(Lane& lane, const float* const* input, size_t frames, Channels& output);
    void Crossfade(Channels& output);

    const SpeedChangerFactory mSpeedChangerFactory;
    const double mCrossfadeSeconds;
    std::atomic<bool> mPreservePitch { false };
    double mSpeed = 1.0;
    bool mWasOnceNotPassthrough = false;

    std::unique_ptr<ISpeedChanger> mPassthroughSpeedChanger;
    std::unique_ptr<ISpeedChanger> mResamplingSpeedChanger;
    std::unique_ptr<ISpeedChanger> mTimeStretchingSpeedChanger;
    Lane mCurrent;
    Lane mNext;
    size_t mNumFramesCrossfaded = 0;
    size_t mCrossfadeSize = 0;
};
