/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include "audio/audiometerfeed.h"
#include "au3-audio-devices/IMeterSender.h"

namespace au::au3audio {
/**
 * @brief Adapter class to wrap an audio::AudioMeterFeed as an IMeterSender
 * @details Lives as long as the engine, so that AudioIO, which holds it weakly, never loses it.
 * What changes is the meter the feed gives to, even while a stream runs.
 */
class Au3AudioMeterSender : public IMeterSender
{
public:
    //! Main thread
    void setTarget(audio::IAudioMeterPtr target);

    void push(uint8_t channel, const InterleavedSampleData& sampleData, const std::optional<TrackId>&) override;
    void start(double sampleRate) override;
    void stop() override;

private:
    audio::AudioMeterFeed m_feed;
};
}
