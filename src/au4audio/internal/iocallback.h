/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <atomic>
#include <chrono>
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include "audio/iaudioengine.h"

#include "au3-mixer/AudioIOSequences.h"
#include "au3-realtime-effects/RealtimeEffectManager.h"
#include "au3-utility/LockFreeQueue.h"

#include "audio/idevice.h"
#include "playedrange.h"
#include "playheadmapper.h"
#include "stereo.h"
#include "track.h"

class AudacityProject;
class ISequenceProcessingNode;

namespace au::au4audio {
class BlockContext;

//! A stream on a device: what it plays
/*!
 * It builds the tracks' chains and the master's, plays them as the playhead says, applies the playback volume, and
 * reports what plays.
 *
 * For now, the tracks' chains and the master's render in the device callback.
 */
class IoCallback final : public audio::IDeviceCallback
{
public:
    //! Plays what `playbackMapper` says. Reports what it plays to `callbackInfos` and `playedRanges`, and applies
    //! `playbackVolume`.
    IoCallback(AudacityProject& project, int token, std::unique_ptr<audio::IDevice> device,
               std::shared_ptr<audio::IPlaybackMapper> playbackMapper, LockFreeQueue<audio::AudioCallbackInfo>& callbackInfos, LockFreeQueue<PlayedRange>& playedRanges,
               const std::atomic<float>& playbackVolume);
    ~IoCallback() override;

    double sampleRate() const { return m_sampleRate; }

    //! The tracks and the master's chain, for `sequences`
    void build(const TransportSequences& sequences);
    //! Once built: plays from where the playback mapper was seeked to
    void prepareToPlay();

    //! Where in the timeline the device is
    double position() const { return toTime(m_mapper->position()); }
    //! How many seeks the device callback applied
    uint64_t seeks() const { return m_seeks.load(std::memory_order_acquire); }
    //! Where the device callback was seeked to last
    double seekTime() const { return m_seekTime.load(std::memory_order_relaxed); }
    void setPaused(bool paused) { m_paused = paused; }
    //! Once what it played last is heard: the device plays what it buffered first
    bool isFinished() const;

    void start();
    //! Once stopped, it doesn't start again
    void stop();

    RealtimeEffects::InitializationScope* effectsInitialization();

    // IDeviceCallback
    void process(const float* const* input, int numInputChannels, float* const* output, int numOutputChannels, int frames) override;

    AudacityProject& project;
    const int token;

private:
    int64_t toSamples(double time) const { return static_cast<int64_t>(std::llround(time * m_sampleRate)); }
    double toTime(int64_t samples) const { return samples / m_sampleRate; }

    //! Device thread: renders the `frames` frames of the stream from `index` into `stereo`. Returns how many, from the
    //! first, it rendered: the stream advances by as many.
    size_t render(float* const* stereo, int64_t index, size_t frames);
    //! Device thread: plays `frames` frames from `offset` on, at most the block size. Returns how many, at the end, it
    //! couldn't play, being silent instead: the transport doesn't advance by them.
    int renderChunk(float* const* output, int numOutputChannels, int offset, int frames);
    //! `stereo` goes out with the playback volume; a mono device gets the downmix
    void writeOutput(const float* const* stereo, float* const* output, int numOutputChannels, int offset, int frames) const;
    void reportPlayed(int64_t start, int64_t frames);
    //! Device thread: applies the seek requested last, if any
    void applyPendingSeek();

    const double m_sampleRate;
    const std::weak_ptr<AudacityProject> m_wProject;
    const int m_blockSize;
    LockFreeQueue<audio::AudioCallbackInfo>& m_callbackInfos;
    LockFreeQueue<PlayedRange>& m_playedRanges;
    const std::atomic<float>& m_playbackVolume;

    std::unique_ptr<audio::IDevice> m_device;

    const std::shared_ptr<PlayheadMapper> m_mapper;
    std::optional<RealtimeEffects::InitializationScope> m_effectsInitialization;
    std::unique_ptr<BlockContext> m_blockContext;
    std::vector<Track> m_tracks;
    //! What plays: the master's chain
    std::shared_ptr<ISequenceProcessingNode> m_top;

    std::atomic<bool> m_paused { false };
    //! Incremented once a seek is applied: a range played as of a count is played from where the seek moved it
    std::atomic<uint64_t> m_seeks { 0 };
    std::atomic<double> m_seekTime { 0.0 };
    //! It rendered what it plays last
    std::atomic<bool> m_finished { false };
    //! When what it played last is heard, once rendered
    std::atomic<std::chrono::steady_clock::time_point> m_endHeard { std::chrono::steady_clock::time_point::max() };

    // Device thread
    //! The seeks applied
    uint64_t m_seeksSeen = 0;
    std::vector<float> m_buffer[numChannels];
    float* m_bufferPointers[numChannels] {};
};
}
