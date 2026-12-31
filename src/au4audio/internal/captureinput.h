/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <cstdint>
#include <span>
#include <vector>

#include "audio/iaudiometer.h"

#include "au3-recording/CaptureRouting.h"

class CaptureSink;

namespace au::au4audio {
//! As many channels as a track recorded into may have
constexpr size_t maxCaptureChannelsPerTrack = 2;

//! A channel of a track, and the input channels its meter shows, as a recording into it routes them
struct MeteredTrackChannel {
    int64_t trackId = 0;
    uint8_t channel = 0;
    CaptureChannelSources sources;
};

//! Those of the channels of what `sink` records into
std::vector<MeteredTrackChannel> meteredTrackChannels(const CaptureSink& sink);

//! The input of a device, as captured: with the input volume applied, and metered, as AudioIO does
class CaptureInput
{
public:
    //! @param maxFrames the most frames read at once
    CaptureInput(int numChannels, int maxFrames);

    int numChannels() const { return m_numChannels; }

    //! Device thread: reads `frames` frames of `input`, one buffer per channel, with `volume` applied. Returns them
    //! interleaved.
    const float* read(const float* const* input, int frames, float volume);

    //! Device thread: sends what was last read to `meter`, for each of `trackChannels`, and as a whole
    void sendToMeter(audio::IAudioMeter& meter, std::span<const MeteredTrackChannel> trackChannels, audio::TimePoint time);

private:
    const int m_numChannels;
    std::vector<float> m_interleaved;
    std::vector<float> m_mainMeter;
    //! Several input channels that go into one track channel, averaged
    std::vector<float> m_mixed;
    int m_frames = 0;
};
}
