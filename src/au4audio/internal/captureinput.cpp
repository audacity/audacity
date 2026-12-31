/*
* Audacity: A Digital Audio Editor
*/
#include "captureinput.h"

#include <algorithm>
#include <cmath>

#include "au3-recording/CaptureSink.h"

using namespace au::au4audio;

namespace {
//! The input meter shows at most stereo
constexpr size_t maxMainMeterChannels = 2;
}

std::vector<MeteredTrackChannel> au::au4audio::meteredTrackChannels(const CaptureSink& sink)
{
    // As AudioIO: each channel of a sequence recorded into, with the input channels routed to it
    std::vector<MeteredTrackChannel> result;
    const auto& sequences = sink.Sequences();
    const auto& layout = sink.ChannelLayout();
    const auto& sources = sink.TrackChannelSourceMap();
    for (size_t i = 0; i < std::min(layout.size(), sources.size()); ++i) {
        if (layout[i].sequenceIndex < sequences.size()) {
            result.push_back({ sequences[layout[i].sequenceIndex]->GetRecordableSequenceId(),
                               static_cast<uint8_t>(layout[i].channelIndex), sources[i] });
        }
    }
    return result;
}

CaptureInput::CaptureInput(int numChannels, int maxFrames)
    : m_numChannels{numChannels},
    m_interleaved(static_cast<size_t>(numChannels * maxFrames)),
    m_mainMeter(static_cast<size_t>(maxMainMeterChannels * maxFrames)),
    m_mixed(static_cast<size_t>(maxFrames))
{
}

const float* CaptureInput::read(const float* const* input, int frames, float volume)
{
    m_frames = frames;
    for (int ch = 0; ch < m_numChannels; ++ch) {
        for (int i = 0; i < frames; ++i) {
            m_interleaved[i * m_numChannels + ch] = input[ch] ? input[ch][i] * volume : 0.f;
        }
    }
    return m_interleaved.data();
}

void CaptureInput::sendToMeter(audio::IAudioMeter& meter, std::span<const MeteredTrackChannel> trackChannels,
                               audio::TimePoint time)
{
    const auto frames = static_cast<size_t>(m_frames);
    const auto numChannels = static_cast<size_t>(m_numChannels);
    const float* const samples = m_interleaved.data();

    // The meter of each track channel, with the input channels routed to it, as recorded
    for (const auto& trackChannel : trackChannels) {
        const auto id = audio::IAudioMeter::TrackId { trackChannel.trackId };
        const auto inputChannels = trackChannel.sources.inputChannels();
        if (inputChannels.size() == 1) {
            meter.push(trackChannel.channel, { samples + inputChannels.front(), frames, numChannels, time }, id);
        } else if (!inputChannels.empty()) {
            const float gain = 1.f / static_cast<float>(inputChannels.size());
            for (size_t i = 0; i < frames; ++i) {
                float sum = 0.f;
                for (const auto ch : inputChannels) {
                    sum += samples[i * numChannels + ch];
                }
                m_mixed[i] = sum * gain;
            }
            meter.push(trackChannel.channel, { m_mixed.data(), frames, 1, time }, id);
        }
    }

    // The main meter
    if (numChannels <= maxMainMeterChannels) {
        for (size_t ch = 0; ch < numChannels; ++ch) {
            meter.push(static_cast<uint8_t>(ch), { samples + ch, frames, numChannels, time });
        }
        return;
    }
    // The loudest of the input's channels, alternately left and right
    std::fill_n(m_mainMeter.begin(), maxMainMeterChannels * frames, 0.f);
    for (size_t i = 0; i < frames; ++i) {
        for (size_t ch = 0; ch < numChannels; ++ch) {
            auto& peak = m_mainMeter[(ch % maxMainMeterChannels) * frames + i];
            const auto sample = samples[i * numChannels + ch];
            if (std::abs(sample) > std::abs(peak)) {
                peak = sample;
            }
        }
    }
    for (size_t ch = 0; ch < maxMainMeterChannels; ++ch) {
        meter.push(static_cast<uint8_t>(ch), { m_mainMeter.data() + ch * frames, frames, 1, time });
    }
}
