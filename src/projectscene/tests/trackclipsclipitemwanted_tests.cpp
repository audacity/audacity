/*
 * Audacity: A Digital Audio Editor
 */
#include <functional>

#include <gtest/gtest.h>

#include "projectscene/view/tracksitemsview/trackclipslistmodel.h"
#include "projectscene/view/tracksitemsview/trackclipitem.h"

namespace au::projectscene {
//! When a clip needs a full ClipItem instead of being drawn by the view of the track
class TrackClipsClipItemWantedTests : public ::testing::Test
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

    void setKeyboardNavigation(bool on)
    {
        m_model->m_keyboardNavigation = on;
        m_model->updateReachableByKeyboard();
    }

    void updateMetrics()
    {
        m_model->onItemsMetricsUpdated();
    }

    TrackClipsListModel* m_model = nullptr;
};

TEST_F(TrackClipsClipItemWantedTests, IdleClipIsDrawnByTheViewOfTheTrack)
{
    TrackClipItem* clip = addClip(0.0, true);
    updateMetrics();

    EXPECT_FALSE(clip->clipItemWanted());
}

TEST_F(TrackClipsClipItemWantedTests, EachUseOfTheClipWantsAClipItem)
{
    const std::vector<std::pair<const char*, std::function<void(TrackClipItem*, bool)> > > uses {
        { "needsFullView", [](TrackClipItem* c, bool on) { c->setNeedsFullView(on); } },
        { "delegateRequested", [](TrackClipItem* c, bool on) { c->setDelegateRequested(on); } },
        { "selected", [](TrackClipItem* c, bool on) { c->setSelected(on); } },
        { "focused", [](TrackClipItem* c, bool on) { c->setFocused(on); } },
        { "dragged", [](TrackClipItem* c, bool on) { c->setDragged(on); } },
        { "dragGhost", [](TrackClipItem* c, bool on) { c->setDragGhost(on); } },
        { "titleEditRequested", [](TrackClipItem* c, bool on) { c->setTitleEditRequested(on); } },
    };

    for (const auto& [name, set] : uses) {
        TrackClipItem* clip = addClip(0.0, true);
        set(clip, true);
        EXPECT_TRUE(clip->clipItemWanted()) << name;
        set(clip, false);
        EXPECT_FALSE(clip->clipItemWanted()) << name;
    }
}

TEST_F(TrackClipsClipItemWantedTests, ClipMovingWithTheTimeSelectionIsDrawnByTheViewOfTheTrack)
{
    TrackClipItem* clip = addClip(0.0, true);
    clip->setMovesWithSelection(true);

    EXPECT_FALSE(clip->clipItemWanted());
}

TEST_F(TrackClipsClipItemWantedTests, KeyboardEntersTheTrackThroughTheFirstAndLastClipInView)
{
    TrackClipItem* first = addClip(0.0, true);
    TrackClipItem* middle = addClip(20.0, true);
    TrackClipItem* last = addClip(40.0, true);
    updateMetrics();

    setKeyboardNavigation(true);

    EXPECT_TRUE(first->clipItemWanted());
    EXPECT_FALSE(middle->clipItemWanted());
    EXPECT_TRUE(last->clipItemWanted());
}

TEST_F(TrackClipsClipItemWantedTests, KeyboardInTheTrackReachesEachClipInView)
{
    TrackClipItem* first = addClip(0.0, true);
    TrackClipItem* middle = addClip(20.0, true);
    TrackClipItem* outside = addClip(1000.0, false);
    updateMetrics();
    setKeyboardNavigation(true);

    m_model->setNavigationPanelActive(true);

    EXPECT_TRUE(first->clipItemWanted());
    EXPECT_TRUE(middle->clipItemWanted());
    EXPECT_FALSE(outside->clipItemWanted());
}

TEST_F(TrackClipsClipItemWantedTests, WithoutKeyboardNavigationNoClipIsKeptForIt)
{
    TrackClipItem* first = addClip(0.0, true);
    TrackClipItem* middle = addClip(20.0, true);
    updateMetrics();
    m_model->setNavigationPanelActive(true);

    setKeyboardNavigation(false);

    EXPECT_FALSE(first->clipItemWanted());
    EXPECT_FALSE(middle->clipItemWanted());
}
}
