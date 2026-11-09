/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <memory>
#include <vector>

#include "playback/internal/playbackmapper.h"

#include "../internal/playheadmapper.h"

using namespace au::playback;

namespace {
//! One sample a second, so that positions read as times
constexpr double TEST_RATE = 1.0;
constexpr int64_t TEST_LOOP_START = 100;
constexpr int64_t TEST_LOOP_END = 200;
constexpr int64_t TEST_LOOP_LENGTH = TEST_LOOP_END - TEST_LOOP_START;
constexpr int64_t TEST_POSITION_IN_LOOP = TEST_LOOP_START + TEST_LOOP_LENGTH / 2;
constexpr int64_t TEST_POSITION_BEFORE_LOOP = TEST_LOOP_START / 2;
constexpr int64_t TEST_PLAYABLE_END = TEST_LOOP_END + TEST_LOOP_LENGTH;
//! Wraps around the loop several times
constexpr int64_t TEST_BLOCK_SIZE = 5 * TEST_LOOP_LENGTH + TEST_LOOP_LENGTH / 3;
constexpr int64_t TEST_DEVICE_ADVANCE = TEST_LOOP_LENGTH / 4;
}

namespace au::au4audio {
class PlayheadMapperTests : public ::testing::Test
{
protected:
    //! What the main thread sets
    const std::shared_ptr<PlaybackMapper> m_playbackMapper = std::make_shared<PlaybackMapper>();
    PlayheadMapper m_mapper { m_playbackMapper };

    void startAt(int64_t position)
    {
        m_playbackMapper->setPlayableEnd(TEST_PLAYABLE_END);
        m_playbackMapper->seek(position);
        m_mapper.start(TEST_RATE);
    }

    //! The timeline positions of `length` indices from `index`, segment by segment
    std::vector<int64_t> positions(int64_t index, int64_t length) const
    {
        std::vector<int64_t> positions;
        for (int64_t done = 0; done < length;) {
            const auto segment = m_mapper.Map(index + done, static_cast<size_t>(length - done));
            const auto segmentLength = static_cast<int64_t>(segment.len);
            EXPECT_GT(segmentLength, 0);
            for (int64_t i = 0; i < segmentLength; ++i) {
                positions.push_back(segment.position.as_long_long() + i);
            }
            done += segmentLength;
        }
        return positions;
    }

    //! The positions the mapper should give, looping from `from`
    static std::vector<int64_t> looped(int64_t from, int64_t length)
    {
        std::vector<int64_t> positions;
        for (auto position = from; static_cast<int64_t>(positions.size()) < length; ++position) {
            if (position == TEST_LOOP_END) {
                position = TEST_LOOP_START;
            }
            positions.push_back(position);
        }
        return positions;
    }
};

TEST_F(PlayheadMapperTests, StartsWhereThePlaybackMapperWasSeekedTo)
{
    startAt(TEST_POSITION_IN_LOOP);

    EXPECT_EQ(m_mapper.deviceIndex(), 0);
    EXPECT_EQ(m_mapper.position(), TEST_POSITION_IN_LOOP);
}

TEST_F(PlayheadMapperTests, LoopsAsThePlaybackMapperSays)
{
    m_playbackMapper->setLoop(Loop { static_cast<double>(TEST_LOOP_START), static_cast<double>(TEST_LOOP_END) });
    startAt(TEST_POSITION_IN_LOOP);

    EXPECT_EQ(positions(0, TEST_BLOCK_SIZE), looped(TEST_POSITION_IN_LOOP, TEST_BLOCK_SIZE));
}

TEST_F(PlayheadMapperTests, MapsOnPastTheEndAsIfItDidntEnd)
{
    startAt(TEST_POSITION_BEFORE_LOOP);
    const auto pastTheEnd = TEST_PLAYABLE_END - TEST_POSITION_BEFORE_LOOP + TEST_DEVICE_ADVANCE;

    const auto segment = m_mapper.Map(pastTheEnd, TEST_BLOCK_SIZE);

    EXPECT_EQ(segment.position.as_long_long(), TEST_PLAYABLE_END + TEST_DEVICE_ADVANCE);
    EXPECT_EQ(static_cast<int64_t>(segment.len), TEST_BLOCK_SIZE);
}

TEST_F(PlayheadMapperTests, MapsTheSameWhereverTheEndMoves)
{
    startAt(TEST_POSITION_BEFORE_LOOP);
    const auto before = positions(0, TEST_BLOCK_SIZE);

    m_playbackMapper->setPlayableEnd(TEST_PLAYABLE_END + TEST_DEVICE_ADVANCE);
    m_mapper.advance(0);

    EXPECT_EQ(positions(0, TEST_BLOCK_SIZE), before);
}

TEST_F(PlayheadMapperTests, AppliesASeekOnce)
{
    startAt(TEST_POSITION_BEFORE_LOOP);
    m_mapper.advance(TEST_DEVICE_ADVANCE);

    m_playbackMapper->seek(TEST_POSITION_IN_LOOP);

    EXPECT_TRUE(m_mapper.applyPendingSeek());
    EXPECT_FALSE(m_mapper.applyPendingSeek());
    EXPECT_EQ(m_mapper.deviceIndex(), TEST_DEVICE_ADVANCE);
    EXPECT_EQ(m_mapper.position(), TEST_POSITION_IN_LOOP);
}

TEST_F(PlayheadMapperTests, TakesChangesAsTheDeviceAdvances)
{
    startAt(TEST_POSITION_IN_LOOP);
    const auto version = m_mapper.version();

    m_playbackMapper->setLoop(Loop { static_cast<double>(TEST_LOOP_START), static_cast<double>(TEST_LOOP_END) });
    EXPECT_EQ(m_mapper.version(), version);
    m_mapper.advance(TEST_DEVICE_ADVANCE);

    EXPECT_NE(m_mapper.version(), version);
    EXPECT_EQ(positions(m_mapper.deviceIndex(), TEST_BLOCK_SIZE), looped(m_mapper.position(), TEST_BLOCK_SIZE));
}
}
