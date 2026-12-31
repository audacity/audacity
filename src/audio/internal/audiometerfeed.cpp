/*
 * Audacity: A Digital Audio Editor
 */
#include "audio/audiometerfeed.h"

#include "global/log.h"

#include <algorithm>
#include <cmath>

namespace au::audio {
void AudioMeterFeed::setMeter(IAudioMeterPtr meter)
{
    if (meter == m_meter) {
        return;
    }
    if (m_sampleRate) {
        if (m_meter) {
            m_meter->stop();
        }
        if (meter) {
            meter->start(*m_sampleRate, *this);
        }
    }
    m_meter = std::move(meter);
}

void AudioMeterFeed::start(double sampleRate)
{
    m_sampleRate = sampleRate;
    m_running.store(true);
    if (m_meter) {
        m_meter->start(sampleRate, *this);
    }
}

void AudioMeterFeed::stop()
{
    m_warningIssued = false;
    m_running.store(false);
    m_sampleRate.reset();
    m_queue.Clear();
    if (m_meter) {
        m_meter->stop();
    }
}

void AudioMeterFeed::push(audioch_t channel, const InterleavedSampleData& sampleData, const std::optional<IAudioMeter::TrackId>& trackId)
{
    if (!m_running.load()) {
        if (!m_warningIssued) {
            m_warningIssued = true;
            LOGW() << "AudioMeterFeed::push called while not running";
        }
        return;
    }

    const float* sptr = sampleData.buffer;
    float peak = 0.0f;
    float rms = 0.0f;
    for (size_t i = 0; i < sampleData.frames; ++i) {
        peak = std::max(peak, std::fabs(*sptr));
        rms += (*sptr) * (*sptr);
        sptr += sampleData.nChannels;
    }
    rms = std::sqrt(rms / static_cast<float>(sampleData.frames));

    m_queue.Put(IAudioMeter::Level {
        trackId.value_or(IAudioMeter::TrackId { IAudioMeter::MainMeterTrackId }),
        channel,
        std::min(peak, 1.0f),
        std::min(rms, 1.0f),
        sampleData.frames,
        sampleData.dacTime });
}

bool AudioMeterFeed::pop(IAudioMeter::Level& level)
{
    return m_queue.Get(level);
}
}
