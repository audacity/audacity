/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "testing/testcontext.h"

#include "projectscene/view/trackspanel/wavetrackitem.h"

#include "playback/tests/mocks/trackplaybackcontrolmock.h"

using namespace ::testing;

namespace au::projectscene {
class WaveTrackItemTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_ctx = testutils::makeTestContext();
        m_trackPlaybackControl = std::make_shared<NiceMock<playback::TrackPlaybackControlMock> >();
        muse::modularity::ioc(m_ctx)->registerExport<playback::ITrackPlaybackControl>("utests", m_trackPlaybackControl);

        m_item = std::make_unique<WaveTrackItem>();
        m_item->setContext(m_ctx);
    }

    void TearDown() override
    {
        m_item.reset();
        muse::modularity::ioc(m_ctx)->unregister<playback::ITrackPlaybackControl>("utests");
    }

    muse::modularity::ContextPtr m_ctx;
    std::shared_ptr<NiceMock<playback::TrackPlaybackControlMock> > m_trackPlaybackControl;
    std::unique_ptr<WaveTrackItem> m_item;
};

TEST_F(WaveTrackItemTests, PanReadsBackEveryValueItWasSetTo)
{
    for (int pan = -100; pan <= 100; ++pan) {
        m_item->setPan(pan, false);
        EXPECT_EQ(m_item->pan(), pan);
    }
}

TEST_F(WaveTrackItemTests, SteppingPanOneUnitAtATimeReachesBothEnds)
{
    m_item->setPan(0, false);
    for (int i = 0; i < 100; ++i) {
        m_item->setPan(m_item->pan() + 1, false);
    }
    EXPECT_EQ(m_item->pan(), 100);

    m_item->setPan(0, false);
    for (int i = 0; i < 100; ++i) {
        m_item->setPan(m_item->pan() - 1, false);
    }
    EXPECT_EQ(m_item->pan(), -100);
}
}
