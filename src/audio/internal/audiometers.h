/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "../iaudiometers.h"

namespace au::audio {
class AudioMeters : public IAudioMeters
{
public:
    AudioMeters()
        : m_playbackMeter{IAudioMeter::create()}, m_captureMeter{IAudioMeter::create()} {}

    IAudioMeterPtr playbackMeter() const override { return m_playbackMeter; }
    IAudioMeterPtr captureMeter() const override { return m_captureMeter; }

private:
    const IAudioMeterPtr m_playbackMeter;
    const IAudioMeterPtr m_captureMeter;
};
}
