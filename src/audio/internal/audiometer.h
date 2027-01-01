/*
* Audacity: A Digital Audio Editor
*/

#pragma once

#include "global/async/asyncable.h"
#include "global/async/channel.h"

#include "audio/iaudiometer.h"
#include "audio/internal/itimer.h"

#include <QTimer>

#include <map>
#include <unordered_map>
#include <queue>

namespace au::audio {
class AudioMeter : public IAudioMeter, public muse::async::Asyncable
{
public:
    /**
     * @param playingTimer For the update of the meters. Called very frequently and needs high precision to maximize smoothness of meter animation.
     * @param stoppingTimer After pressing stop, `playingTimer` will continue running for a while until the meters have decayed and become invisible.
     * The `stoppingTimer` will tell when `playingTimer` can definitely stop. May be very coarse.
     */
    AudioMeter(std::unique_ptr<ITimer> playingTimer, std::unique_ptr<ITimer> stoppingTimer);

    void start(double sampleRate, IAudioMeterSource& source) override;
    void stop() override;

    muse::async::Channel<audioch_t, MeterSignal> dataChanged(const std::optional<TrackId>& trackId) override;

private:
    static constexpr auto leastDb = -100.0f;

    struct LevelState {
        float db = leastDb;
        int hangover = 0;
    };

    struct Levels
    {
        LevelState peak;
        LevelState rms;
    };

    using LevelMap = std::unordered_map<audioch_t, Levels>;

    struct TrackData {
        muse::async::Channel<audioch_t, MeterSignal> notificationChannel;
        LevelMap channelLevels;
    };

    static void decay(LevelState&);
    static bool isSilent(const Levels&);
    static void maybeBumpUp(LevelState&, float newLinValue, int hangover);

    double m_sampleRate{ 44100.0 };
    int m_hangoverCount = 0;
    int m_maxFramesPerPush = 0;
    IAudioMeterSource* m_source = nullptr;
    std::queue<Level> m_mainThreadQueue;
    std::map<TrackId, TrackData> m_trackData;
    const std::unique_ptr<ITimer> m_playingTimer;
    const std::unique_ptr<ITimer> m_stoppingTimer;
};
}
