/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <gmock/gmock.h>

#include "playback/itrackplaybackcontrol.h"

namespace au::playback {
class TrackPlaybackControlMock : public ITrackPlaybackControl
{
public:
    MOCK_METHOD(void, setVolume, (long, au::audio::volume_dbfs_t, bool), (override));
    MOCK_METHOD(au::audio::volume_dbfs_t, volume, (long), (const, override));

    MOCK_METHOD(void, setPan, (long, au::audio::pan_t, bool), (override));
    MOCK_METHOD(au::audio::pan_t, pan, (long), (const, override));

    MOCK_METHOD(void, setSolo, (long, bool, bool), (override));
    MOCK_METHOD(bool, solo, (long), (const, override));

    MOCK_METHOD(void, setMuted, (long, bool, bool), (override));
    MOCK_METHOD(void, setMuted, (const trackedit::TrackIdList&, bool), (override));
    MOCK_METHOD(bool, muted, (long), (const, override));

    MOCK_METHOD(muse::async::Channel<long>, muteOrSoloChanged, (), (const, override));
};
}
