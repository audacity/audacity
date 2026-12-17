/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <array>
#include <atomic>
#include <cstdint>
#include <limits>
#include <optional>
#include <type_traits>
#include <memory>
#include <vector>

#include "audio/audiotypes.h"
#include "audio/iaudiometer.h"

#include "au3-utility/MemoryX.h" // MessageBuffer.h needs it first
#include "au3-utility/MessageBuffer.h"

#include "au3-realtime-effects/RealtimeEffectManager.h"

#include "captureinput.h"
#include "audio/idevice.h"
#include "playheadmapper.h"
#include "stereo.h"

class AudacityProject;
class ISequenceProcessingNode;
struct PlayableSequence;

namespace au::au4audio {
class BlockContext;
class MonitoredInput;

//! Monitors the input of a device: meters it, and plays it through if asked, as it comes or through the effects
class MonitoringCallback final : public audio::IDeviceCallback
{
public:
    //! What the input is played through, if through the effects
    struct Effects {
        //! Whose effects, mute/solo and volume/pan, then the master's effects; only the master's if null
        std::shared_ptr<const PlayableSequence> track;
    };

    //! @param device opened, with input channels, and output channels for `playThrough`
    //! @param effects if played through the effects
    MonitoringCallback(AudacityProject& project, std::unique_ptr<audio::IDevice> device, bool playThrough, audio::IAudioMeterPtr meter,
                       const std::atomic<float>& inputVolume, std::optional<Effects> effects);
    ~MonitoringCallback() override;

    AudacityProject& project;
    const bool playThrough;
    //! The track played through, if through the effects
    const std::optional<Effects> effects;

    double sampleRate() const { return m_sampleRate; }
    //! If played through the effects
    RealtimeEffects::InitializationScope* effectsInitialization();

    void start();
    void stop();

    //! Any thread: the tracks whose meters show the input, as a recording would route it into them. Only the first
    //! MaxMeteredTracks are kept.
    void setMeteredTracks(const std::vector<audio::MonitoredTrack>& tracks);
    static constexpr size_t MaxMeteredTracks = 64;

    // IDeviceCallback
    void process(const float* const* input, int numInputChannels, float* const* output, int numOutputChannels, int frames) override;

private:
    std::unique_ptr<audio::IDevice> m_device;
    const int m_blockSize;
    const double m_sampleRate;
    const audio::IAudioMeterPtr m_meter;
    const std::atomic<float>& m_inputVolume;
    CaptureInput m_input;
    std::vector<const float*> m_inputPointers;

    struct MeteredTracks {
        std::array<audio::MonitoredTrack, MaxMeteredTracks> tracks {};
        size_t count = 0;
    };
    static_assert(std::is_trivially_copyable_v<MeteredTracks>, "MessageBuffer::Read moves from its slot");
    MessageBuffer<MeteredTracks> m_meteredTracks;
    //! Device thread: the channels of those tracks
    std::array<MeteredTrackChannel, MaxMeteredTracks * maxCaptureChannelsPerTrack> m_meteredTrackChannels {};

    // If played through the effects: the input's chain, then the master's effects, rendered as a block by stream index
    std::optional<RealtimeEffects::InitializationScope> m_effectsInitialization;
    PlayheadMapper m_mapper;
    std::atomic<int64_t> m_playEnd { std::numeric_limits<int64_t>::max() };
    std::unique_ptr<BlockContext> m_blockContext;
    std::shared_ptr<MonitoredInput> m_monitoredInput;
    std::shared_ptr<ISequenceProcessingNode> m_chain;
    int64_t m_index = 0;
    std::vector<float> m_stereo[numChannels];
};
}
