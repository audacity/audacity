/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "../iplaybackconfiguration.h"

namespace au::playback {
class PlaybackConfiguration : public IPlaybackConfiguration
{
public:
    void init();

    au::uicomponents::TimecodeFormatType playbackTimeItemFormat() const override;
    void setPlaybackTimeItemFormat(au::uicomponents::TimecodeFormatType format) override;
    muse::async::Notification playbackTimeItemFormatChanged() const override;

    PlaybackMeterStyle::MeterStyle playbackMeterStyle() const override;
    void setPlaybackMeterStyle(PlaybackMeterStyle::MeterStyle style) override;
    muse::async::Notification playbackMeterStyleChanged() const override;

    PlaybackMeterType::MeterType playbackMeterType() const override;
    void setPlaybackMeterType(PlaybackMeterType::MeterType type) override;
    muse::async::Notification playbackMeterTypeChanged() const override;

    PlaybackMeterDbRange::DbRange playbackMeterDbRange() const override;
    void setPlaybackMeterDbRange(PlaybackMeterDbRange::DbRange range) override;
    muse::async::Notification playbackMeterDbRangeChanged() const override;

    int playbackHorizontalMeterSize() const override;
    void setPlaybackHorizontalMeterSize(int size) override;
    muse::async::Notification playbackHorizontalMeterSizeChanged() const override;

    std::vector<PlaybackQualityPrefs::PlaybackQuality> playbackQualityList() const override;
    PlaybackQualityPrefs::PlaybackQuality currentPlaybackQuality() const override;
    void setPlaybackQuality(PlaybackQualityPrefs::PlaybackQuality quality) override;
    muse::async::Notification playbackQualityChanged() const override;

    std::vector<DitherTypePrefs::DitherType> ditheringList() const override;
    DitherTypePrefs::DitherType currentDithering() const override;
    void setDithering(DitherTypePrefs::DitherType dithering) override;
    muse::async::Notification ditheringChanged() const override;

    trackedit::secs_t shortSkip() const override;
    void setShortSkip(trackedit::secs_t seconds) override;
    muse::async::Notification shortSkipChanged() const override;

    trackedit::secs_t longSkip() const override;
    void setLongSkip(trackedit::secs_t seconds) override;
    muse::async::Notification longSkipChanged() const override;

    bool selectionFollowsLoopRegion() const override;
    void setSelectionFollowsLoopRegion(bool follows) override;
    muse::async::Notification selectionFollowsLoopRegionChanged() const override;

    bool selectionPlayheadLock() const override;
    void setSelectionPlayheadLock(bool locked) override;
    muse::async::Notification selectionPlayheadLockChanged() const override;

    double playbackSpeed() const override;
    void setPlaybackSpeed(double speed) override;
    muse::async::Notification playbackSpeedChanged() const override;

    double lastAlteredPlaybackSpeed() const override;

    bool preservePitchAtSpeed() const override;
    void setPreservePitchAtSpeed(bool preserve) override;
    muse::async::Notification preservePitchAtSpeedChanged() const override;

private:
    muse::async::Notification m_playbackTimeItemFormatChanged;
    muse::async::Notification m_playbackMeterStyleChanged;
    muse::async::Notification m_playbackMeterTypeChanged;
    muse::async::Notification m_playbackMeterDbRangeChanged;
    muse::async::Notification m_playbackHorizontalMeterSizeChanged;
    muse::async::Notification m_playbackQualityChanged;
    muse::async::Notification m_ditheringChanged;
    muse::async::Notification m_shortSkipChanged;
    muse::async::Notification m_longSkipChanged;
    muse::async::Notification m_selectionFollowsLoopRegionChanged;
    muse::async::Notification m_selectionPlayheadLockChanged;
    muse::async::Notification m_playbackSpeedChanged;
    muse::async::Notification m_preservePitchAtSpeedChanged;
};
}
