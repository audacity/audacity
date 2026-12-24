/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <optional>

#include "framework/global/types/secs.h" // IWYU pragma: export

#include "audio/audiotypes.h"
#include "audio/iplaybackmapper.h"

namespace au::playback {
using msecs_t = int64_t; //! TODO need to remove

using TrackId = int32_t;

using TrackSequenceId = int32_t;
using TrackSequenceIdList = std::vector<TrackSequenceId>;

constexpr double MIN_PLAYBACK_SPEED = 0.1;
constexpr double MAX_PLAYBACK_SPEED = 3.0;
constexpr double NORMAL_PLAYBACK_SPEED = 1.0;
inline const std::vector<double> PLAYBACK_SPEED_PRESETS { 0.1, 0.25, 0.5, 0.75, 1.0, 1.25, 1.5, 1.75, 2.0, 3.0 };

enum class PlaybackStatus {
    Stopped = 0,
    Paused,
    Running
};

//! Where a playback ran to, when it ended on its own
enum class PlaybackEnd {
    PlayableEnd,
    SelectionEnd
};

struct PlaybackRegion
{
    muse::secs_t start;
    muse::secs_t end;

    inline bool isValid() const { return start != end; }

    inline bool operator==(const PlaybackRegion& other) const { return start == other.start && end == other.end; }
    inline bool operator!=(const PlaybackRegion& other) const { return !this->operator==(other); }
};

static constexpr audio::volume_dbfs_t MAX_DISPLAYED_DBFS = 0.f; // 100%
static constexpr audio::volume_dbfs_t MIN_DISPLAYED_DBFS = -145.f; // 0%

struct PlayTracksOptions {
    bool selectedOnly = false;
    double mixerEndTime = -1.0;  // Time at which mixer stops producing, maybe > endTime, if not set then == endTime
    std::optional<double> streamStartTime;
    std::shared_ptr<audio::IPlaybackMapper> playbackMapper;
};

class DitherTypePrefs
{
    Q_GADGET
public:
    enum class DitherType {
        None = 0,
        Rectangle = 1,
        Triangle = 2,
        Shaped = 3
    };
    Q_ENUM(DitherType)
};

class PlaybackQualityPrefs
{
    Q_GADGET
public:
    enum class PlaybackQuality {
        LowQuality = 0,
        MediumQuality = 1,
        HighQuality = 2,
        BestQuality = 3
    };
    Q_ENUM(PlaybackQuality)
};

class PlaybackMeterType
{
    Q_GADGET
public:
    enum class MeterType {
        DbLog = 0,
        DbLinear = 1,
        Linear = 2,
    };
    Q_ENUM(MeterType)
};

class PlaybackMeterStyle
{
    Q_GADGET
public:
    enum class MeterStyle {
        Default,
        RMS,
        Gradient,
    };
    Q_ENUM(MeterStyle)
};

class PlaybackMeterPosition
{
    Q_GADGET
public:
    enum class MeterPosition {
        TopBar = 0,
        SideBar = 1,
    };
    Q_ENUM(MeterPosition)
};

class PlaybackMeterDbRange
{
    Q_GADGET
public:
    enum class DbRange: int {
        Range36 = 0,
        Range48 = 1,
        Range60 = 2,
        Range72 = 3,
        Range84 = 4,
        Range96 = 5,
        Range120 = 6,
        Range144 = 7,
    };

    static double toDouble(DbRange value)
    {
        switch (value) {
        case DbRange::Range36: return -36.0;
        case DbRange::Range48: return -48.0;
        case DbRange::Range60: return -60.0;
        case DbRange::Range72: return -72.0;
        case DbRange::Range84: return -84.0;
        case DbRange::Range96: return -96.0;
        case DbRange::Range120: return -120.0;
        case DbRange::Range144: return -144.0;
        default: return -60.0;
        }
    }

    Q_ENUM(DbRange)
};

//! The lowest level a meter of this type and range shows, in dB
inline double meterLowerBoundDb(PlaybackMeterType::MeterType type, PlaybackMeterDbRange::DbRange range)
{
    constexpr double LINEAR_METER_MIN_DB = -60.0;

    if (type == PlaybackMeterType::MeterType::Linear) {
        return LINEAR_METER_MIN_DB;
    }

    return PlaybackMeterDbRange::toDouble(range);
}
}
