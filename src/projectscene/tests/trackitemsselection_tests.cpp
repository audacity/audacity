/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "projectscene/view/tracksitemsview/trackclipslistmodel.h"
#include "projectscene/view/tracksitemsview/tracklabelslistmodel.h"
#include "projectscene/view/tracksitemsview/tracklabelitem.h"
#include "projectscene/view/timeline/timelinecontext.h"

#include "global/tests/mocks/applicationmock.h"

#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "trackedit/tests/mocks/tracknavigationcontrollermock.h"
#include "trackedit/tests/mocks/trackeditinteractionmock.h"

#include "testing/testcontext.h"

using namespace ::testing;

namespace au::projectscene {
static TrackItemKey makeKey(trackedit::TrackId trackId, trackedit::TrackItemId itemId)
{
    return TrackItemKey(trackedit::TrackItemKey(trackId, itemId));
}

// =====================================================================
// Clip selection tests
// =====================================================================

class TrackClipsSelectionTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_model = new TrackClipsListModel();
        m_selectionController = std::make_shared<NiceMock<trackedit::SelectionControllerMock> >();
        m_trackNavController = std::make_shared<NiceMock<trackedit::TrackNavigationControllerMock> >();
        m_trackeditInteraction = std::make_shared<NiceMock<trackedit::TrackeditInteractionMock> >();

        m_model->selectionController.set(m_selectionController);
        m_model->trackNavigationController.set(m_trackNavController);
        m_model->trackeditInteraction.set(m_trackeditInteraction);

        ON_CALL(*m_trackeditInteraction, itemGroupId(_))
        .WillByDefault(Return(int64_t(-1)));
    }

    void TearDown() override
    {
        delete m_model;
    }

    TrackClipsListModel* m_model = nullptr;
    std::shared_ptr<NiceMock<trackedit::SelectionControllerMock> > m_selectionController;
    std::shared_ptr<NiceMock<trackedit::TrackNavigationControllerMock> > m_trackNavController;
    std::shared_ptr<NiceMock<trackedit::TrackeditInteractionMock> > m_trackeditInteraction;
};

TEST_F(TrackClipsSelectionTests, SelectClip_SelectsClip_WhenNothingSelected)
{
    //! CASE Selecting a clip should select it
    auto key = makeKey(1, 42);

    ON_CALL(*m_selectionController, selectedClips())
    .WillByDefault(Return(trackedit::ClipKeyList {}));

    EXPECT_CALL(*m_selectionController, setSelectedClips(trackedit::ClipKeyList { key.key }, true))
    .Times(1);

    m_model->selectClip(key);
}

TEST_F(TrackClipsSelectionTests, SelectClip_SetsFocusedItem)
{
    //! CASE Selecting a clip should update focus
    auto key = makeKey(1, 42);

    ON_CALL(*m_selectionController, selectedClips())
    .WillByDefault(Return(trackedit::ClipKeyList {}));

    EXPECT_CALL(*m_trackNavController, setFocus(trackedit::TrackFocus::item(key.key), _)).Times(1);
    m_model->selectClip(key);
}

TEST_F(TrackClipsSelectionTests, SelectClip_SetsFocusedItem_WhenAlreadySelected)
{
    //! CASE Selecting an already selected clip should also update focus
    auto key = makeKey(1, 42);

    ON_CALL(*m_selectionController, selectedClips())
    .WillByDefault(Return(trackedit::ClipKeyList { key.key }));

    EXPECT_CALL(*m_trackNavController, setFocus(trackedit::TrackFocus::item(key.key), _)).Times(1);
    m_model->selectClip(key);
}

TEST_F(TrackClipsSelectionTests, SelectClip_SetsFocusedItem_GroupedClip)
{
    //! CASE Selecting a grouped clip should update focus
    auto key = makeKey(1, 42);
    auto other = makeKey(1, 43);
    int64_t groupId = 7;

    ON_CALL(*m_trackeditInteraction, itemGroupId(_))
    .WillByDefault(Return(groupId));
    ON_CALL(*m_trackeditInteraction, itemsInGroup(groupId))
    .WillByDefault(Return(trackedit::ItemKeys { { key.key, other.key }, {} }));

    EXPECT_CALL(*m_selectionController, setSelectedItems(trackedit::ItemKeys { { key.key, other.key }, {} }, true)).Times(1);
    EXPECT_CALL(*m_trackNavController, setFocus(trackedit::TrackFocus::track(key.key.trackId), _)).Times(1);
    EXPECT_CALL(*m_trackNavController, setFocus(trackedit::TrackFocus::item(key.key), _)).Times(1);
    m_model->selectClip(key);
}

// =====================================================================
// Label selection tests
// =====================================================================

class TrackLabelsSelectionTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_model = new TrackLabelsListModel();
        m_model->m_trackId = 1;

        m_selectionController = std::make_shared<NiceMock<trackedit::SelectionControllerMock> >();
        m_trackNavController = std::make_shared<NiceMock<trackedit::TrackNavigationControllerMock> >();
        m_trackeditInteraction = std::make_shared<NiceMock<trackedit::TrackeditInteractionMock> >();

        m_model->selectionController.set(m_selectionController);
        m_model->trackNavigationController.set(m_trackNavController);
        m_model->trackeditInteraction.set(m_trackeditInteraction);

        ON_CALL(*m_trackeditInteraction, itemGroupId(_))
        .WillByDefault(Return(int64_t(-1)));
    }

    void TearDown() override
    {
        delete m_model;
    }

    TrackItemKey addLabel(trackedit::TrackItemId itemId, double startTime, double endTime)
    {
        trackedit::Label label;
        label.key = trackedit::LabelKey(1, itemId);

        TrackItemTime time;
        time.startTime = startTime;
        time.endTime = endTime;

        auto* item = new TrackLabelItem(m_model);
        item->setLabel(label);
        item->setTime(time);
        m_model->m_items.append(item);

        return item->key();
    }

    void holdCtrl()
    {
        m_application = std::make_shared<NiceMock<muse::ApplicationMock> >();
        ON_CALL(*m_application, keyboardModifiers()).WillByDefault(Return(Qt::KeyboardModifiers(Qt::ControlModifier)));
        m_model->application.set(m_application);
    }

    std::shared_ptr<NiceMock<muse::ApplicationMock> > m_application;
    TrackLabelsListModel* m_model = nullptr;
    std::shared_ptr<NiceMock<trackedit::SelectionControllerMock> > m_selectionController;
    std::shared_ptr<NiceMock<trackedit::TrackNavigationControllerMock> > m_trackNavController;
    std::shared_ptr<NiceMock<trackedit::TrackeditInteractionMock> > m_trackeditInteraction;
};

TEST_F(TrackLabelsSelectionTests, SelectLabel_SetsRangeAnchor_GroupedLabel)
{
    //! CASE Clicking a grouped label anchors later range selections at it, as a grouped clip click does
    TimelineContext context;
    m_model->setTimelineContext(&context);
    auto key = makeKey(1, 42);
    auto other = makeKey(1, 43);
    ON_CALL(*m_trackeditInteraction, itemGroupId(_)).WillByDefault(Return(int64_t(7)));
    ON_CALL(*m_trackeditInteraction, itemsInGroup(int64_t(7))).WillByDefault(Return(trackedit::ItemKeys { {}, { key.key, other.key } }));

    EXPECT_CALL(*m_selectionController, setItemSelectionAnchor(_, key.key)).Times(1);
    m_model->selectLabel(key);
    m_model->setTimelineContext(nullptr);
}

TEST_F(TrackLabelsSelectionTests, SelectLabel_SelectsLabel_WhenNothingSelected)
{
    //! CASE Selecting a label should select it
    //!
    auto key = makeKey(1, 10);

    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(trackedit::LabelKeyList {}));

    EXPECT_CALL(*m_selectionController, setSelectedLabels(trackedit::LabelKeyList { key.key }, true))
    .Times(1);

    m_model->selectLabel(key);
}

TEST_F(TrackLabelsSelectionTests, SelectLabel_SetsFocusedItem)
{
    //! CASE Selecting a label should update focus
    auto key = makeKey(1, 10);

    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(trackedit::LabelKeyList {}));

    EXPECT_CALL(*m_trackNavController, setFocus(trackedit::TrackFocus::item(key.key), _)).Times(1);
    m_model->selectLabel(key);
}

TEST_F(TrackLabelsSelectionTests, SelectLabel_SetsFocusedItem_WhenAlreadySelected)
{
    //! CASE Selecting an already selected label should also update focus
    auto key = makeKey(1, 10);

    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(trackedit::LabelKeyList { key.key }));

    EXPECT_CALL(*m_trackNavController, setFocus(trackedit::TrackFocus::item(key.key), _)).Times(1);
    m_model->selectLabel(key);
}

TEST_F(TrackLabelsSelectionTests, SelectLabelWithSharedStalk_ReplacesTheSelection_WithoutModifier)
{
    //! [GIVEN] Two labels that meet at one edge
    TimelineContext context;
    m_model->setTimelineContext(&context);
    const TrackItemKey left = addLabel(10, 10.0, 20.0);
    const TrackItemKey right = addLabel(11, 20.0, 30.0);

    //! [EXPECT] Both become the selection
    EXPECT_CALL(*m_selectionController, setSelectedLabels(trackedit::LabelKeyList { left.key, right.key }, true)).Times(1);

    //! [WHEN] The stalk they share is pressed
    m_model->selectLabelWithSharedStalk(left, true);
    m_model->setTimelineContext(nullptr);
}

TEST_F(TrackLabelsSelectionTests, SelectLabelWithSharedStalk_AddsToTheSelection_WithCtrl)
{
    //! [GIVEN] Two labels that meet at one edge, neither of them selected
    TimelineContext context;
    m_model->setTimelineContext(&context);
    const TrackItemKey left = addLabel(10, 10.0, 20.0);
    const TrackItemKey right = addLabel(11, 20.0, 30.0);
    holdCtrl();
    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(trackedit::LabelKeyList { trackedit::LabelKey(1, 12) }));
    ON_CALL(*m_selectionController, timeSelectionIsEmpty()).WillByDefault(Return(true));

    //! [EXPECT] Both are added, and what was selected stays
    EXPECT_CALL(*m_selectionController, addSelectedLabel(left.key)).Times(1);
    EXPECT_CALL(*m_selectionController, addSelectedLabel(right.key)).Times(1);
    EXPECT_CALL(*m_selectionController, setSelectedLabels(_, _)).Times(0);
    EXPECT_CALL(*m_selectionController, resetSelectedLabels()).Times(0);
    EXPECT_CALL(*m_selectionController, resetDataSelection()).Times(0);

    //! [WHEN] The stalk they share is pressed with Ctrl
    m_model->selectLabelWithSharedStalk(left, true);
    m_model->setTimelineContext(nullptr);
}

TEST_F(TrackLabelsSelectionTests, SelectLabelWithSharedStalk_DeselectsOnRelease_WithCtrlOnSelectedLabels)
{
    //! [GIVEN] Two selected labels that meet at one edge
    TimelineContext context;
    m_model->setTimelineContext(&context);
    const TrackItemKey left = addLabel(10, 10.0, 20.0);
    const TrackItemKey right = addLabel(11, 20.0, 30.0);
    holdCtrl();
    ON_CALL(*m_selectionController, selectedLabels())
    .WillByDefault(Return(trackedit::LabelKeyList { left.key, right.key }));

    //! [EXPECT] Nothing changes on the press, so that the labels can still be dragged
    EXPECT_CALL(*m_selectionController, removeLabelSelection(_)).Times(0);

    //! [WHEN] The stalk they share is pressed with Ctrl
    m_model->selectLabelWithSharedStalk(left, true);
    Mock::VerifyAndClearExpectations(m_selectionController.get());

    //! [EXPECT] Both are deselected
    EXPECT_CALL(*m_selectionController, removeLabelSelection(left.key)).Times(1);
    EXPECT_CALL(*m_selectionController, removeLabelSelection(right.key)).Times(1);

    //! [WHEN] The press is released without a drag
    m_model->toggleTracksDataSelectionByLabel(left);
    m_model->setTimelineContext(nullptr);
}
TEST_F(TrackLabelsSelectionTests, SelectLabel_KeepsTheTimeSelection_WhenPressedWithinIt)
{
    //! [GIVEN] A time selection that a label lies in
    auto key = makeKey(1, 10);
    ON_CALL(*m_selectionController, timeSelectionIsEmpty()).WillByDefault(Return(false));
    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(trackedit::TrackIdList { 1 }));
    ON_CALL(*m_selectionController, labelsIntersectingRangeSelection())
    .WillByDefault(Return(trackedit::LabelKeyList { key.key }));

    //! [EXPECT] The label is not selected and the time selection stays, so that a drag moves it
    EXPECT_CALL(*m_selectionController, setSelectedLabels(_, _)).Times(0);
    EXPECT_CALL(*m_selectionController, addSelectedLabel(_)).Times(0);
    EXPECT_CALL(*m_selectionController, resetDataSelection()).Times(0);
    //! [EXPECT] The label is focused, so that its context menu acts on it
    EXPECT_CALL(*m_trackNavController, setFocus(trackedit::TrackFocus::item(key.key), _)).Times(1);

    //! [WHEN] The label is pressed
    m_model->selectLabel(key);
}

TEST_F(TrackLabelsSelectionTests, SelectLabel_ResetsTheTimeSelection_WhenSelectedOutsideIt)
{
    //! [GIVEN] A time selection that a label lies outside of
    auto key = makeKey(1, 10);
    ON_CALL(*m_selectionController, timeSelectionIsEmpty()).WillByDefault(Return(false));
    ON_CALL(*m_selectionController, labelsIntersectingRangeSelection())
    .WillByDefault(Return(trackedit::LabelKeyList {}));

    //! [EXPECT] The label is selected in place of the time selection
    EXPECT_CALL(*m_selectionController, resetDataSelection()).Times(1);
    EXPECT_CALL(*m_selectionController, setSelectedLabels(trackedit::LabelKeyList { key.key }, true)).Times(1);

    //! [WHEN] The label is pressed
    m_model->selectLabel(key);
}

TEST_F(TrackLabelsSelectionTests, SelectLabel_ResetsTheTimeSelection_WhenAddedWithCtrl)
{
    //! [GIVEN] A time selection that a label lies outside of
    auto key = makeKey(1, 10);
    holdCtrl();
    ON_CALL(*m_selectionController, timeSelectionIsEmpty()).WillByDefault(Return(false));
    ON_CALL(*m_selectionController, labelsIntersectingRangeSelection())
    .WillByDefault(Return(trackedit::LabelKeyList {}));

    //! [EXPECT] The label is selected in place of the time selection
    EXPECT_CALL(*m_selectionController, resetDataSelection()).Times(1);
    EXPECT_CALL(*m_selectionController, addSelectedLabel(key.key)).Times(1);

    //! [WHEN] The label is pressed with Ctrl
    m_model->selectLabel(key);
}
TEST_F(TrackLabelsSelectionTests, SelectLabel_SelectsTheLabel_WhenItsTrackIsNoLongerInTheTimeSelection)
{
    //! [GIVEN] A time selection, and a label still listed as lying in it though its track was deselected
    auto key = makeKey(1, 10);
    ON_CALL(*m_selectionController, timeSelectionIsEmpty()).WillByDefault(Return(false));
    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(trackedit::TrackIdList { 2 }));
    ON_CALL(*m_selectionController, labelsIntersectingRangeSelection())
    .WillByDefault(Return(trackedit::LabelKeyList { key.key }));

    //! [EXPECT] The label is selected in place of the time selection
    EXPECT_CALL(*m_selectionController, resetDataSelection()).Times(1);
    EXPECT_CALL(*m_selectionController, setSelectedLabels(trackedit::LabelKeyList { key.key }, true)).Times(1);

    //! [WHEN] The label is pressed
    m_model->selectLabel(key);
}
}
