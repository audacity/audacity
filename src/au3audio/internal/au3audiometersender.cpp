/*
 * Audacity: A Digital Audio Editor
 */
#include "au3audiometersender.h"

namespace au::au3audio {
void Au3AudioMeterSender::setTarget(audio::IAudioMeterPtr target)
{
    m_feed.setMeter(std::move(target));
}

void Au3AudioMeterSender::push(uint8_t channel, const InterleavedSampleData& au3SampleData, const std::optional<TrackId>& trackId)
{
    m_feed.push(channel, { au3SampleData.buffer, au3SampleData.frames, au3SampleData.nChannels, au3SampleData.dacTime },
                trackId ? std::make_optional<audio::IAudioMeter::TrackId>(trackId->value) : std::nullopt);
}

void Au3AudioMeterSender::start(double sampleRate)
{
    m_feed.start(sampleRate);
}

void Au3AudioMeterSender::stop()
{
    m_feed.stop();
}
}
