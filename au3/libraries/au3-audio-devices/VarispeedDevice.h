/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "InterleavedSpeedChanger.h"

#include <atomic>
#include <cstddef>
#include <memory>
#include <vector>

/**
 * @brief Between an audio engine and a device callback, accelerates or slows down the stream.
 *
 * @details When asked for N frames by the device, pulls from the engine to feed the speed changer until
 * the changer has produced the N frames.
 * In practice, in the first pass, it likely will pull more from the engine than strictly necessary, as a speed changer
 * that starts takes much before it gives.
 * This means that the engine's volume meters must be synced with the beginning of the frame it's just produced,
 * which is a sensible thing to expect.
 *
 * What the engine gives doesn't play a constant time after it gave it: a speed changer holds more or less of what it
 * took according to the speed. What tells how much has played is what the engine gave less NumEngineFramesHeld().
 *
 * Speed 1 is a speed like another: it is for the speed changer to give what it takes as it is then, and to see to it
 * that nothing clicks where the speed becomes 1 or another, as SpeedChangerSwitch does.
 *
 * Every stream may go through it, but recording at another speed than 1 isn't supported yet: a callback that comes
 * with what the device recorded goes to the engine as it is, whatever the speed that was set.
 */
class AUDIO_DEVICES_API VarispeedDevice final
{
public:
    /**
     * @param speedChanger must give first what it took first: its priming frames would be played
     */
    explicit VarispeedDevice(std::shared_ptr<ISpeedChanger> speedChanger);

    /**
     * @brief The most frames the engine is asked for at a time, at speeds other than 1.
     *
     * An engine may allocate on the stack by the size it is asked for, as AudioIO does. At another speed, it is asked
     * for other than the size of the buffer of the device, and for much more as a speed changer starts: in several
     * times, then.
     */
    static constexpr size_t MaxEngineBlockSize = 1024;

    /**
     * @brief The most the engine may be asked for, per frame of the real device.
     */
    static constexpr double MaxSpeed = 3.0;

    /**
     * @brief What the engine does with a callback of the device; returns 0 to continue.
     * @param input what the device recorded, as the device gave it, or null
     * @param output interleaved floats
     */
    using EngineCallback = int (*)(void* context, const void* input, float* output, unsigned long numFrames);

    /**
     * @name Any thread
     * @{
     */
    void SetSpeed(double speed);
    /**
     * @brief That which was set last, within what it can do: what the clock ratio is, or is about to be, of a
     * stream that doesn't record.
     */
    double Speed() const;
    /**
     * @brief How many frames the engine gives per frame of the real device.
     */
    double ClockRatio() const;
    /** @} */

    /**
     * @brief Call before a stream opens; allocates.
     * @param numChannels that play. If any, the speed changer must be ready for as many. If none, the engine just
     * gets the callbacks of the device.
     */
    void Prepare(double sampleRate, size_t numChannels);

    /**
     * @brief The callback of the real device.
     * @param input what the device recorded, or null. With it, the engine gets the callback as it is.
     * @param output interleaved floats, or null for a stream that doesn't play
     * @return what the engine returned, once it was heard to its end; 0 to continue
     */
    int Process(const void* input, float* output, unsigned long numFrames, EngineCallback engine, void* context);

    /**
     * @brief Of what the engine gave, how many frames will not have played yet when what Process gave so far has
     * played: what is queued, and what the speed changer holds. To be called from where Process is.
     */
    double NumEngineFramesHeld() const;

    /**
     * @brief Frees what Prepare allocated: the clock ratio is 1 again.
     */
    void Release();

private:
    size_t NumQueuedFrames() const;
    double NumEngineFramesHeldBySpeedChanger() const;
    void FromEngineThroughSpeedChanger(size_t numFrames, double speed, const EngineCallback& engine, void* context);
    size_t FromQueueToDeviceOutput(size_t numFrames, float* output);
    void PullFromEngine(size_t numFrames, const EngineCallback& engine, void* context);
    bool EngineHasFinished() const;

    std::atomic<double> mSpeed { 1.0 };
    std::atomic<double> mClockRatio { 1.0 };

    InterleavedSpeedChanger mSpeedChanger;
    size_t mNumChannels = 0;

    int mEngineResult = 0;
    /**
     * @brief How many frames are yet to output after the engine finished, for it to be heard to its end.
     */
    long long mNumTailFrames = 0;

    /**
     * @name Interleaved
     * @{
     */
    std::vector<float> mEngineOutput;
    /**
     * @brief What the speed changer gave and didn't play yet.
     */
    std::vector<float> mQueue;
    /** @} */
    /**
     * @brief How many frames of the engine those are: not their number times the speed, which may have changed since.
     */
    double mNumEngineFramesQueued = 0.0;
};
