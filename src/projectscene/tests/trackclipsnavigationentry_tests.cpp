/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "projectscene/view/tracksitemsview/trackclipslistmodel.h"
#include "projectscene/view/tracksitemsview/trackclipitem.h"

namespace au::projectscene {
//! Keyboard navigation enters a track only through a clip that has a ClipItem
class TrackClipsNavigationEntryTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_model = new TrackClipsListModel();
    }

    void TearDown() override
    {
        delete m_model;
    }

    TrackClipItem* addClip(double x, bool inView)
    {
        auto* item = new TrackClipItem(m_model);
        item->setX(x);
        item->setWidth(10.0);
        item->setInView(inView);
        m_model->m_items.append(item);
        return item;
    }

    void updateMetrics()
    {
        m_model->onItemsMetricsUpdated();
    }

    TrackClipsListModel* m_model = nullptr;
};

TEST_F(TrackClipsNavigationEntryTests, FirstAndLastClipInViewAreEntries)
{
    TrackClipItem* before = addClip(-100.0, false);
    TrackClipItem* first = addClip(0.0, true);
    TrackClipItem* middle = addClip(20.0, true);
    TrackClipItem* last = addClip(40.0, true);
    TrackClipItem* after = addClip(1000.0, false);

    updateMetrics();

    EXPECT_FALSE(before->navigationEntry());
    EXPECT_TRUE(first->navigationEntry());
    EXPECT_FALSE(middle->navigationEntry());
    EXPECT_TRUE(last->navigationEntry());
    EXPECT_FALSE(after->navigationEntry());
}

TEST_F(TrackClipsNavigationEntryTests, EntriesFollowTheView)
{
    TrackClipItem* first = addClip(0.0, true);
    TrackClipItem* second = addClip(20.0, true);
    TrackClipItem* third = addClip(40.0, true);
    updateMetrics();

    first->setInView(false);
    updateMetrics();

    EXPECT_FALSE(first->navigationEntry());
    EXPECT_TRUE(second->navigationEntry());
    EXPECT_TRUE(third->navigationEntry());
}

TEST_F(TrackClipsNavigationEntryTests, OneClipInViewIsTheEntry)
{
    TrackClipItem* only = addClip(0.0, true);
    TrackClipItem* outside = addClip(1000.0, false);

    updateMetrics();

    EXPECT_TRUE(only->navigationEntry());
    EXPECT_FALSE(outside->navigationEntry());
}
}
