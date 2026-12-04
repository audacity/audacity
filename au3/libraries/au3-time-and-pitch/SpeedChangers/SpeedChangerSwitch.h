/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "au3-time-and-pitch/SpeedChangerFactory.h"

#include <atomic>
#include <cstddef>
#include <memory>
#include <vector>

class TIME_AND_PITCH_API SpeedChangerSwitch final : public ISpeedChanger
{
public:
    explicit SpeedChangerSwitch(SpeedChangerFactory speedChangerFactory, double crossfadeSeconds = 0.01);
    ~SpeedChangerSwitch() override = default;

    /**
     * @brief Any thread. Takes effect with what is taken next.
     */
    void SetPreservePitch(bool preserve);

    /**
     * @brief Call before use; allocates.
     */
    void Prepare(double sampleRate, size_t numChannels);
    void Release();

    void SetSpeed(double speed) override;
    double Speed() const override;
    void Process(const float* const* input, size_t frames, Channels& output) override;
    /**
     * @return 0: it gives none of the priming frames of its speed changers
     */
    size_t OutputLatencyFrames(double speed) const override;
    /**
     * @return how many of the frames it took it has yet to give anything of, in frames at the speed that was set:
     * times that speed, it is how many it took of them. Where a speed changer takes over, it changes at once by how
     * much later or earlier that one is.
     */
    size_t NumFramesHeld() const override;
    /**
     * @return that of the later of its speed changers
     */
    size_t MaxPossibleLatency() const override;
    /**
     * @return for what it takes next: 0 where it passes through, at speed 1 until the speed was another
     */
    size_t MaxInputFramesWithoutOutput() const override;
    /**
     * @brief What it takes next goes to a speed changer that starts anew, as if nothing came before. But for this: if
     * it took something at another speed than 1 before, it doesn't pass through at speed 1.
     */
    void Reset() override;

private:
    ISpeedChanger& WantedSpeedChanger() const;
    void Start(ISpeedChanger& speedChanger);
    void Crossfade(Channels& output, size_t numFramesBefore);
    size_t Discard(Channels& output, size_t numFramesBefore);

    const SpeedChangerFactory mSpeedChangerFactory;
    const double mCrossfadeSeconds;
    std::atomic<bool> mPreservePitch { false };
    double mSpeed = 1.0;
    /**
     * @brief Whether it ever took something at another speed than 1: it stays so for as long as this lives, whatever
     * is reset, prepared or released.
     */
    bool mSpeedWasAnother = false;

    std::unique_ptr<ISpeedChanger> mPassthroughSpeedChanger;
    std::unique_ptr<ISpeedChanger> mResamplingSpeedChanger;
    std::unique_ptr<ISpeedChanger> mTimeStretchingSpeedChanger;
    /**
     * @brief The one that gives what this gives. Null until it took something, and after a reset.
     */
    ISpeedChanger* mSpeedChanger = nullptr;
    /**
     * @brief The one that is to take over, if any: it takes what this takes, until it gives something.
     */
    ISpeedChanger* mNextSpeedChanger = nullptr;
    /**
     * @brief What the one that is to take over gave, and what the other gave since, that didn't crossfade yet: one may
     * give much at a time where the other gives little.
     */
    Channels mNextOutput;
    Channels mOutputToFadeOut;
    size_t mNumFramesCrossfaded = 0;
    /**
     * @brief How many of the frames that the speed changer that started last gives next are to be thrown away: its
     * priming frames, and where it takes over, what it gives while it warms up.
     */
    size_t mNumFramesToDiscard = 0;
    size_t mNumWarmUpFrames = 0;
    size_t mMaxNumCrossfadeFrames = 0;
};
