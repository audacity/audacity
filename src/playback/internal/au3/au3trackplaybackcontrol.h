/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "framework/global/modularity/ioc.h"

#include "context/iglobalcontext.h"

#include "trackedit/iprojecthistory.h"
#include "au3wrap/au3types.h"

#include "itrackplaybackcontrol.h"

namespace au::playback {
using au::audio::volume_dbfs_t;
using au::audio::pan_t;

class Au3TrackPlaybackControl : public ITrackPlaybackControl, public muse::Contextable
{
    muse::ContextInject<au::context::IGlobalContext> globalContext { this };
    muse::ContextInject<au::trackedit::IProjectHistory> projectHistory { this };

    friend class Au3TrackPlaybackControlTests;

public:
    Au3TrackPlaybackControl(const muse::modularity::ContextPtr& ctx)
        : muse::Contextable(ctx) {}
    volume_dbfs_t volume(long trackId) const override;
    void setVolume(long trackId, volume_dbfs_t vol, bool completed) override;

    pan_t pan(long trackId) const override;
    void setPan(long trackId, au::audio::pan_t pan, bool completed) override;

    bool solo(long trackId) const override;
    void setSolo(long trackId, bool solo, bool exclusive) override;
    void setSolo(const trackedit::TrackIdList& trackIds, bool solo) override;

    bool muted(long trackId) const override;
    void setMuted(long trackId, bool mute, bool exclusive) override;
    void setMuted(const trackedit::TrackIdList& trackIds, bool mute) override;

    muse::async::Channel<long> muteOrSoloChanged() const override;

private:
    enum class MuteOrSolo {
        Mute,
        Solo
    };

    au3::Au3Project& projectRef() const;
    bool setMuteOrSolo(long trackId, bool value, MuteOrSolo which, bool exclusive);
    void onMuteOrSoloChanged();

    muse::async::Channel<long> m_muteOrSoloChanged;
};
}
