/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>

#include <limits>

#include "../internal/recordingplaybackmapper.h"

using namespace au::record;

TEST(RecordingPlaybackMapperTests, PlaysOnWithoutEndFromAStartBeforeZero)
{
    //! [GIVEN] A recording whose playback starts a second before 0, at a sample a second
    RecordingPlaybackMapper mapper { -1.0 };
    au::audio::IPlaybackMapper& engine = mapper;
    engine.setSampleRate(1.0);

    //! [WHEN] The engine asks what to play from the start
    const auto period = engine.deviceToProjectPeriod({ 0 });

    //! [THEN] It plays from -1 on, without end
    EXPECT_EQ(period, (au::audio::ProjectPeriod { -1, std::numeric_limits<int64_t>::max(), false }));
}
