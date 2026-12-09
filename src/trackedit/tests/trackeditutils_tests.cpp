/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "trackedit/trackeditutils.h"

using namespace au::trackedit;

TEST(TrackeditUtilsTests, ItemTrackIdsListsEachTrackOnceInItemOrder)
{
    //! [GIVEN] Clips on wave tracks 3 and 1, and labels on label tracks 5 and 6, each listed more than once
    const ItemKeys items {
        ClipKeyList { { 3, 10 }, { 1, 11 }, { 3, 12 } },
        LabelKeyList { { 5, 20 }, { 6, 21 }, { 5, 22 } }
    };

    //! [THEN] Every track appears once, clips' tracks first, in the order the items list them
    EXPECT_EQ(utils::itemTrackIds(items), (TrackIdList { 3, 1, 5, 6 }));
}

TEST(TrackeditUtilsTests, ItemTrackIdsIsEmptyWithoutItems)
{
    EXPECT_TRUE(utils::itemTrackIds(ItemKeys {}).empty());
}

TEST(TrackeditUtilsTests, FirstItemOnTrackReturnsTheFirstItemListedForThatTrack)
{
    //! [GIVEN] Two clips on wave track 1 and two labels on label track 2
    const TrackItemKey firstClip { 1, 10 };
    const TrackItemKey firstLabel { 2, 20 };
    const ItemKeys items {
        ClipKeyList { firstClip, { 1, 11 } },
        LabelKeyList { firstLabel, { 2, 21 } }
    };

    //! [THEN] Each track yields its first listed item, and a track without items nothing
    EXPECT_EQ(utils::firstItemOnTrack(items, 1), firstClip);
    EXPECT_EQ(utils::firstItemOnTrack(items, 2), firstLabel);
    EXPECT_FALSE(utils::firstItemOnTrack(items, 3).has_value());
}

TEST(TrackeditUtilsTests, MergedTimeSpansKeepsSpansThatAreApartInTheOrderOfTheirStarts)
{
    //! [GIVEN] Two spans with time between them, the later one first
    const std::vector<TimeSpan> spans { { 5.0, 6.0 }, { 1.0, 2.0 } };

    //! [THEN] Both are kept, the earlier one first
    EXPECT_EQ(utils::mergedTimeSpans(spans), (std::vector<TimeSpan> { { 1.0, 2.0 }, { 5.0, 6.0 } }));
}

TEST(TrackeditUtilsTests, MergedTimeSpansMakesOneOfSpansThatOverlapOrTouch)
{
    //! [GIVEN] Spans that overlap, one that lies within another, and two that touch
    const std::vector<TimeSpan> spans { { 1.0, 3.0 }, { 2.0, 4.0 }, { 2.5, 3.5 }, { 6.0, 7.0 }, { 7.0, 8.0 } };

    //! [THEN] One span is left of each run
    EXPECT_EQ(utils::mergedTimeSpans(spans), (std::vector<TimeSpan> { { 1.0, 4.0 }, { 6.0, 8.0 } }));
}

TEST(TrackeditUtilsTests, MergedTimeSpansIsEmptyWithoutSpans)
{
    EXPECT_TRUE(utils::mergedTimeSpans({}).empty());
}
