/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "framework/global/async/notification.h"
#include "framework/global/modularity/imoduleinterface.h"
#include "framework/draw/types/color.h"

#include "playbacktypes.h"
#include "uicomponents/types/numerictypes.h"
#include "trackedit/trackedittypes.h"

namespace au::playback {
class IPlaybackConfiguration : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IPlaybackConfiguration)

public:
    virtual ~IPlaybackConfiguration() = default;

    virtual au::uicomponents::TimecodeFormatType playbackTimeItemFormat() const = 0;
    virtual void setPlaybackTimeItemFormat(au::uicomponents::TimecodeFormatType format) = 0;
    virtual muse::async::Notification playbackTimeItemFormatChanged() const = 0;

    virtual PlaybackMeterStyle::MeterStyle playbackMeterStyle() const = 0;
    virtual void setPlaybackMeterStyle(PlaybackMeterStyle::MeterStyle style) = 0;
    virtual muse::async::Notification playbackMeterStyleChanged() const = 0;

    virtual PlaybackMeterType::MeterType playbackMeterType() const = 0;
    virtual void setPlaybackMeterType(PlaybackMeterType::MeterType type) = 0;
    virtual muse::async::Notification playbackMeterTypeChanged() const = 0;

    virtual PlaybackMeterDbRange::DbRange playbackMeterDbRange() const = 0;
    virtual void setPlaybackMeterDbRange(PlaybackMeterDbRange::DbRange range) = 0;
    virtual muse::async::Notification playbackMeterDbRangeChanged() const = 0;

    virtual int playbackHorizontalMeterSize() const = 0;
    virtual void setPlaybackHorizontalMeterSize(int size) = 0;
    virtual muse::async::Notification playbackHorizontalMeterSizeChanged() const = 0;

    virtual std::vector<PlaybackQualityPrefs::PlaybackQuality> playbackQualityList() const = 0;
    virtual PlaybackQualityPrefs::PlaybackQuality currentPlaybackQuality() const = 0;
    virtual void setPlaybackQuality(PlaybackQualityPrefs::PlaybackQuality quality) = 0;
    virtual muse::async::Notification playbackQualityChanged() const = 0;

    virtual std::vector<DitherTypePrefs::DitherType> ditheringList() const = 0;
    virtual DitherTypePrefs::DitherType currentDithering() const = 0;
    virtual void setDithering(DitherTypePrefs::DitherType dithering) = 0;
    virtual muse::async::Notification ditheringChanged() const = 0;

    virtual trackedit::secs_t shortSkip() const = 0;
    virtual void setShortSkip(trackedit::secs_t seconds) = 0;
    virtual muse::async::Notification shortSkipChanged() const = 0;

    virtual trackedit::secs_t longSkip() const = 0;
    virtual void setLongSkip(trackedit::secs_t seconds) = 0;
    virtual muse::async::Notification longSkipChanged() const = 0;

    virtual bool selectionFollowsLoopRegion() const = 0;
    virtual void setSelectionFollowsLoopRegion(bool follows) = 0;
    virtual muse::async::Notification selectionFollowsLoopRegionChanged() const = 0;

    //! When on, and there is no time selection, the playback seek line follows the playhead
    //! during playback, so stopping leaves it where playback stopped and the next play resumes
    //! from there instead of from where the previous playback started
    virtual bool selectionPlayheadLock() const = 0;
    virtual void setSelectionPlayheadLock(bool locked) = 0;
    virtual muse::async::Notification selectionPlayheadLockChanged() const = 0;

    virtual double playbackSpeed() const = 0;
    virtual void setPlaybackSpeed(double speed) = 0;
    virtual muse::async::Notification playbackSpeedChanged() const = 0;

    //! The last speed set that was not the normal one, the normal one if there was none
    virtual double lastAlteredPlaybackSpeed() const = 0;

    virtual bool preservePitchAtSpeed() const = 0;
    virtual void setPreservePitchAtSpeed(bool preserve) = 0;
    virtual muse::async::Notification preservePitchAtSpeedChanged() const = 0;
};
}
