/*
 * Audacity: A Digital Audio Editor
 */
#include <utility>
#include <vector>

#include <gtest/gtest.h>
#include <gmock/gmock.h>

#include "projectscene/view/tracksitemsview/trackclipslistmodel.h"
#include "projectscene/view/tracksitemsview/trackclipitem.h"
#include "projectscene/internal/projectviewstate.h"

#include "context/tests/mocks/globalcontextmock.h"
#include "context/tests/mocks/playbackstatemock.h"
#include "global/tests/mocks/applicationmock.h"
#include "playback/tests/mocks/playbackmock.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "trackedit/tests/mocks/tracknavigationcontrollermock.h"
#include "trackedit/tests/mocks/trackeditinteractionmock.h"
#include "trackedit/internal/tracksviewrequestsservice.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"

#include "snaptestaccess.h"

using namespace ::testing;

namespace au::projectscene {
namespace {
const ClipKey CLIP { trackedit::TrackItemKey(1, 10) };

//! The view shows this part of the timeline, at a pixel for each second
constexpr double FRAME_START = 100.0;
constexpr double FRAME_END = 1100.0;
//! Auto-scroll runs for what is this near to a border of the view
constexpr double SCROLL_ZONE = 40.0;

constexpr double CLIP_START = 200.0;
constexpr double CLIP_END = 300.0;
//! The clip has no more audio before this time
constexpr double TRIM_LIMIT = 120.0;
}

//! A drag of the left edge of a clip through the model. As the real interaction, the mock tells that
//! the drag changed the clip from the first step that moved the edge on, and stops the edge at a limit.
class TrackClipsBoundaryEditTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_project = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        m_trackeditProject = std::make_shared<NiceMock<trackedit::TrackeditProjectMock> >();
        m_viewState = std::make_shared<ProjectViewState>(muse::modularity::globalCtx());
        m_playbackState = std::make_shared<NiceMock<context::PlaybackStateMock> >();
        m_playback = std::make_shared<NiceMock<playback::PlaybackMock> >();
        m_interaction = std::make_shared<NiceMock<trackedit::TrackeditInteractionMock> >();
        m_selectionController = std::make_shared<NiceMock<trackedit::SelectionControllerMock> >();
        m_application = std::make_shared<NiceMock<muse::ApplicationMock> >();

        ON_CALL(*m_globalContext, currentProject()).WillByDefault(Return(m_project));
        ON_CALL(*m_globalContext, currentTrackeditProject()).WillByDefault(Return(m_trackeditProject));
        ON_CALL(*m_globalContext, playbackState()).WillByDefault(Return(m_playbackState));
        ON_CALL(*m_project, viewState()).WillByDefault(Return(m_viewState));
        ON_CALL(*m_trackeditProject, clip(_)).WillByDefault([this](const trackedit::ClipKey& key) {
            trackedit::Clip clip;
            clip.key = key;
            clip.startTime = m_clipStart;
            clip.endTime = CLIP_END;
            clip.speed = 1.0;
            return clip;
        });
        ON_CALL(*m_interaction, trimClipsLeft(_, _, _, _, _))
        .WillByDefault([this](const trackedit::ClipKeyList&, trackedit::secs_t delta, trackedit::secs_t, bool, trackedit::UndoPushType) {
            const double before = m_clipStart;
            m_clipStart = std::max(m_clipStart + delta.to_double(), m_trimLimit);
            m_gestureChanged = m_gestureChanged || m_clipStart != before;
            return m_gestureChanged;
        });
        ON_CALL(*m_selectionController, selectedClips()).WillByDefault(Return(trackedit::ClipKeyList {}));
        ON_CALL(*m_application, keyboardModifiers()).WillByDefault(Return(Qt::NoModifier));

        m_context = new TimelineContext();
        SnapTestAccess::wireContext(m_context, m_globalContext, m_playback);
        SnapTestAccess::setFrame(m_context, FRAME_START, FRAME_END);

        m_model = new TrackClipsListModel();
        m_model->globalContext.set(m_globalContext);
        m_model->TrackItemsListModel::globalContext.set(m_globalContext);
        m_model->trackeditInteraction.set(m_interaction);
        m_model->selectionController.set(m_selectionController);
        m_model->application.set(m_application);
        m_model->tracksViewRequestsService.set(m_requests);
        m_model->trackNavigationController.set(m_navigation);
        m_model->m_context = m_context;

        auto* item = new TrackClipItem(m_model);
        item->setClip(m_trackeditProject->clip(CLIP.key));
        m_model->m_items.append(item);

        // A drag with the mouse, not an edit with the keyboard
        m_viewState->setIsSnapEnabled(false);
        m_viewState->setItemEditStartTimeOffset(0.0);
    }

    void TearDown() override
    {
        delete m_model;
        delete m_context;
    }

    TrackClipItem* addClip()
    {
        auto* item = new TrackClipItem(m_model);
        m_model->m_items.append(item);
        return item;
    }

    TrackClipItem* firstClip() const
    {
        return static_cast<TrackClipItem*>(m_model->m_items.first());
    }

    void setClips(const std::vector<trackedit::Clip>& clips)
    {
        m_model->m_allClipList.clear();
        for (const trackedit::Clip& clip : clips) {
            m_model->m_allClipList.push_back(clip);
        }
        m_model->update();
    }

    void releaseUnusedDelegates()
    {
        m_model->releaseUnusedDelegates();
    }

    void dragLeftEdgeTo(double time)
    {
        m_context->updateMousePositionTime(m_context->timeToPosition(time));
        m_model->trimLeftClip(CLIP, false);
    }

    //! As a step of the auto-scroll: the view moves, and the drag goes on from where the pointer then is
    void scrollViewBy(double secs, double pointerTime)
    {
        SnapTestAccess::setFrame(m_context, m_context->frameStartTime() + secs, m_context->frameEndTime() + secs);
        dragLeftEdgeTo(pointerTime + secs);
    }

    bool isAutoScrolling() const
    {
        return SnapTestAccess::isAutoScrolling(m_context);
    }

    TrackClipsListModel* m_model = nullptr;
    TimelineContext* m_context = nullptr;
    std::shared_ptr<NiceMock<context::GlobalContextMock> > m_globalContext;
    std::shared_ptr<NiceMock<project::AudacityProjectMock> > m_project;
    std::shared_ptr<NiceMock<trackedit::TrackeditProjectMock> > m_trackeditProject;
    std::shared_ptr<ProjectViewState> m_viewState;
    std::shared_ptr<NiceMock<context::PlaybackStateMock> > m_playbackState;
    std::shared_ptr<NiceMock<playback::PlaybackMock> > m_playback;
    std::shared_ptr<NiceMock<trackedit::TrackeditInteractionMock> > m_interaction;
    std::shared_ptr<NiceMock<trackedit::SelectionControllerMock> > m_selectionController;
    std::shared_ptr<NiceMock<muse::ApplicationMock> > m_application;
    std::shared_ptr<NiceMock<trackedit::TrackNavigationControllerMock> > m_navigation
        = std::make_shared<NiceMock<trackedit::TrackNavigationControllerMock> >();
    std::shared_ptr<trackedit::TracksViewRequestsService> m_requests
        = std::make_shared<trackedit::TracksViewRequestsService>(muse::modularity::globalCtx());

    double m_clipStart = CLIP_START;
    double m_trimLimit = TRIM_LIMIT;
    bool m_gestureChanged = false;
};

TEST_F(TrackClipsBoundaryEditTests, ViewScrollsWhileTheDraggedEdgeIsAtItsBorder)
{
    //! [WHEN] The left edge is dragged to the left border of the view, to a time the clip has audio for
    dragLeftEdgeTo(FRAME_START + 30.0);

    //! [THEN] The edge is there, and the view scrolls
    EXPECT_DOUBLE_EQ(m_clipStart, FRAME_START + 30.0);
    EXPECT_TRUE(isAutoScrolling());
}

TEST_F(TrackClipsBoundaryEditTests, ViewStopsWhenTheEdgeStaysBehindAtTheTrimLimit)
{
    //! [GIVEN] The pointer at the left border of the view, past the start of the audio of the clip
    const double pointerTime = FRAME_START + 5.0;
    dragLeftEdgeTo(pointerTime);
    ASSERT_DOUBLE_EQ(m_clipStart, TRIM_LIMIT);
    ASSERT_TRUE(isAutoScrolling());

    //! [WHEN] The view has scrolled so far that the edge is no longer at its border
    scrollViewBy(-SCROLL_ZONE, pointerTime);

    //! [THEN] The edge is at the limit still, and the view stops
    EXPECT_DOUBLE_EQ(m_clipStart, TRIM_LIMIT);
    EXPECT_FALSE(isAutoScrolling());
}

TEST_F(TrackClipsBoundaryEditTests, ViewStaysWhenThePointerIsAtTheBorderAndTheEdgeIsNot)
{
    //! [GIVEN] A clip with no audio before a time that is away from the border of the view
    m_trimLimit = FRAME_START + SCROLL_ZONE + 5.0;

    //! [WHEN] The pointer goes to the border
    dragLeftEdgeTo(FRAME_START + 5.0);

    //! [THEN] The edge stops at the limit, and the view does not scroll
    EXPECT_DOUBLE_EQ(m_clipStart, m_trimLimit);
    EXPECT_FALSE(isAutoScrolling());
}

TEST_F(TrackClipsBoundaryEditTests, HoverNearAnEdgeTakesTheNearestClip)
{
    TrackClipItem* left = firstClip();
    left->setX(100.0);
    left->setWidth(100.0);
    TrackClipItem* right = addClip();
    right->setWidth(100.0);

    //! [GIVEN] Two clips that touch, or with a gap of 6 px, and the pointer on the second one or just before it
    for (const auto& [rightX, pointerX] : { std::pair { 200.0, 203.0 }, std::pair { 206.0, 204.0 } }) {
        right->setX(rightX);
        left->setDelegateRequested(false);
        right->setDelegateRequested(false);

        //! [WHEN] The pointer moves there
        m_model->requestDelegateAt(pointerX);

        //! [THEN] The second clip gets its ClipItem
        EXPECT_FALSE(left->delegateRequested()) << rightX;
        EXPECT_TRUE(right->delegateRequested()) << rightX;
    }

    //! [WHEN] The pointer is beyond the trim area of a clip
    right->setDelegateRequested(false);
    m_model->requestDelegateAt(312.0);

    //! [THEN] No clip gets a ClipItem
    EXPECT_FALSE(right->delegateRequested());
}

TEST_F(TrackClipsBoundaryEditTests, ClipRemovedWhileInUseIsReleasedWhenItComesBack)
{
    //! [GIVEN] A clip that left the track while its ClipItem was in use
    setClips({ m_trackeditProject->clip(CLIP.key) });
    m_model->holdDelegate(CLIP);
    setClips({});

    //! [WHEN] The clip is in the track again, as after an undo, and the pointer has left it
    setClips({ m_trackeditProject->clip(CLIP.key) });
    firstClip()->setDelegateRequested(true);
    releaseUnusedDelegates();

    //! [THEN] It gives its ClipItem back
    EXPECT_FALSE(firstClip()->delegateRequested());
}

TEST_F(TrackClipsBoundaryEditTests, HeaderPressOnAClipWithoutClipItemSelectsIt)
{
    //! [GIVEN] A narrow clip that has no ClipItem yet, and is in no group
    TrackClipItem* clip = firstClip();
    clip->setX(100.0);
    clip->setWidth(10.0);
    ON_CALL(*m_interaction, itemGroupId(_)).WillByDefault(Return(int64_t(-1)));

    //! [THEN] A press on its header selects it
    EXPECT_CALL(*m_selectionController, setSelectedClips(trackedit::ClipKeyList { CLIP.key }, true));

    //! [WHEN] Its header is pressed
    const QVariantMap press = m_model->pressHeaderWithoutClipItem(105.0, false);

    //! [THEN] It gets its ClipItem, and the press tells its key
    EXPECT_TRUE(clip->delegateRequested());
    EXPECT_TRUE(press.value("selected").toBool());
    EXPECT_EQ(press.value("key").value<ClipKey>(), CLIP);
}

TEST_F(TrackClipsBoundaryEditTests, HeaderPressInSelectedDataKeepsTheTimeSelection)
{
    //! [GIVEN] A clip without a ClipItem, its data selected from 2 to 8 px
    TrackClipItem* clip = firstClip();
    clip->setX(100.0);
    clip->setWidth(10.0);
    clip->setSelectionPixels(2.0, 6.0);

    //! [THEN] The clip selection does not change
    EXPECT_CALL(*m_selectionController, setSelectedClips(_, _)).Times(0);

    //! [WHEN] Its header is pressed in the selected data
    const QVariantMap press = m_model->pressHeaderWithoutClipItem(105.0, true);

    //! [THEN] It gets its ClipItem, and is not selected
    EXPECT_TRUE(clip->delegateRequested());
    EXPECT_FALSE(press.value("selected").toBool());
}

TEST_F(TrackClipsBoundaryEditTests, HeaderPressOnAClipWithAClipItemIsLeftToIt)
{
    //! [GIVEN] A clip whose ClipItem is shown
    TrackClipItem* clip = firstClip();
    clip->setX(100.0);
    clip->setWidth(10.0);
    clip->setFullViewShown(true);

    //! [THEN] Nothing is selected here: the header of the ClipItem takes the press
    EXPECT_CALL(*m_selectionController, setSelectedClips(_, _)).Times(0);

    //! [WHEN] Its header is pressed
    const QVariantMap press = m_model->pressHeaderWithoutClipItem(105.0, false);

    //! [THEN] The press tells no key
    EXPECT_TRUE(press.isEmpty());
}
}
