/*
* Audacity: A Digital Audio Editor
*/

#include <algorithm>
#include <cmath>

#include "audiometer.h"
#include "auqttimer.h"

#include "global/types/ratio.h" // muse::linear_to_db

namespace au::audio {
namespace {
constexpr double updatePeriod = 1 / 60.0;
constexpr auto decayDbPerSecond = 36.0f;
}

std::unique_ptr<IAudioMeter> IAudioMeter::create()
{
    auto playingTimer = std::make_unique<AuQtTimer>(Qt::PreciseTimer);
    auto stoppingTimer = std::make_unique<AuQtTimer>(Qt::VeryCoarseTimer);
    return std::make_unique<AudioMeter>(std::move(playingTimer), std::move(stoppingTimer));
}

void AudioMeter::decay(LevelState& level)
{
    constexpr float decayDb = decayDbPerSecond * updatePeriod;
    if (level.hangover == 0) {
        level.db = std::max(level.db - decayDb, leastDb);
    } else {
        --level.hangover;
    }
}

bool AudioMeter::isSilent(const Levels& levels)
{
    return levels.peak.db <= leastDb && levels.peak.hangover == 0 && levels.rms.db <= leastDb && levels.rms.hangover == 0;
}

void AudioMeter::maybeBumpUp(LevelState& level, float newLinValue, int hangover)
{
    const auto newPeakDb = muse::linear_to_db(newLinValue);
    if (level.db < newPeakDb) {
        level.db = newPeakDb;
        level.hangover = hangover;
    }
}

AudioMeter::AudioMeter(std::unique_ptr<ITimer> playingTimer, std::unique_ptr<ITimer> stoppingTimer)
    : m_playingTimer{std::move(playingTimer)}, m_stoppingTimer{std::move(stoppingTimer)}
{
    constexpr int letRingMs = -1000 * leastDb / decayDbPerSecond;
    static_assert(letRingMs > 0);
    m_stoppingTimer->setSingleShot(true);
    m_stoppingTimer->setInterval(std::chrono::milliseconds { letRingMs });
    m_stoppingTimer->setCallback([this]() {
        m_playingTimer->stop();
        for (auto& [_, trackData] : m_trackData) {
            trackData.channelLevels.clear();
        }
    });

    m_playingTimer->setInterval(std::chrono::milliseconds { static_cast<int>(updatePeriod * 1000) });
    m_playingTimer->setCallback([this]() {
        for (auto& [_, trackData] : m_trackData) {
            for (auto& [_, levels] : trackData.channelLevels) {
                decay(levels.peak);
                decay(levels.rms);
            }
        }

        Level level;
        while (m_source && m_source->pop(level)) {
            if (static_cast<int>(level.frames) > m_maxFramesPerPush) {
                m_maxFramesPerPush = static_cast<int>(level.frames);
                const auto hangoverTime = m_maxFramesPerPush / m_sampleRate;
                m_hangoverCount = std::ceil(hangoverTime / updatePeriod);
            }
            m_mainThreadQueue.emplace(level);
        }

        const auto now = std::chrono::steady_clock::now();
        while (!m_mainThreadQueue.empty() && now >= m_mainThreadQueue.front().dacTime) {
            const Level& item = m_mainThreadQueue.front();
            auto& levels = m_trackData[item.trackId].channelLevels[item.channel];
            maybeBumpUp(levels.peak, item.peak, m_hangoverCount);
            maybeBumpUp(levels.rms, item.rms, m_hangoverCount);
            m_mainThreadQueue.pop();
        }

        for (std::pair<const TrackId, TrackData>& entry : m_trackData) {
            auto& trackData = entry.second;
            for (const std::pair<const audioch_t, Levels>& entry : trackData.channelLevels) {
                const auto& [channel, levels] = entry;
                trackData.notificationChannel.send(channel, MeterSignal {
                        { muse::db_to_linear(levels.peak.db), levels.peak.db },
                        { muse::db_to_linear(levels.rms.db), levels.rms.db } });
            }
            // Silence has been sent: stop sending it until the channel is pushed again
            std::erase_if(trackData.channelLevels, [](const auto& entry) {
                return isSilent(entry.second);
            });
        }
    });
}

void AudioMeter::start(double sampleRate, IAudioMeterSource& source)
{
    // Levels left from the previous stream keep decaying, so that meters no longer fed fall to silence
    m_stoppingTimer->stop();
    m_playingTimer->start();
    m_sampleRate = sampleRate;
    m_source = &source;
    m_maxFramesPerPush = 0;
}

void AudioMeter::stop()
{
    m_source = nullptr;
    decltype(m_mainThreadQueue) emptyQueue;
    m_mainThreadQueue.swap(emptyQueue);
    m_stoppingTimer->start();
}

muse::async::Channel<audioch_t, MeterSignal> AudioMeter::dataChanged(const std::optional<TrackId>& oTrackId)
{
    const auto trackId = oTrackId.value_or(TrackId { MainMeterTrackId });
    auto& channel = m_trackData[trackId].notificationChannel;
    channel.onClose(this, [this, trackId]() {
        m_trackData.erase(trackId);
    }, muse::async::Asyncable::Mode::SetReplace);

    return channel;
}
}
