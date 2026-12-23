/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "../internal/trackeditoperationcontroller.h"
#include "../internal/au3/au3clipsinteraction.h"
#include "../internal/au3/au3labelsinteraction.h"
#include "../internal/au3/au3notesinteraction.h"
#include "../internal/au3/au3tracksinteraction.h"
#include "../internal/au3/au3trackdata.h"
#include "../internal/au3/au3projecthistory.h"
#include "../internal/au3/au3selectioncontroller.h"
#include "au3interactiontestbase.h"
#include "mocks/projecthistorymock.h"
#include "mocks/clipsinteractionmock.h"
#include "mocks/clipboardmock.h"
#include "mocks/tracknavigationcontrollermock.h"
#include "mocks/trackeditconfigurationmock.h"
#include "interactive/tests/mocks/interactivemock.h"
#include "trackediterrors.h"
#include "spectrogram/internal/frequencyselectioncontroller.h"
#include "spectrogram/internal/au3/au3frequencyselectionrestorer.h"
#include "au3-label-track/LabelTrack.h"
#include "au3-track/PendingTracks.h"

using namespace ::testing;

namespace au::trackedit {
class TrackeditOperationMoveTests : public Au3InteractionTestBase, public WithParamInterface<bool>
{
public:
    void SetUp() override
    {
        m_testCtx = std::make_shared<muse::modularity::Context>(1001);
        const auto ctx = m_testCtx;
        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_currentProject = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        m_trackEditProject = std::make_shared<NiceMock<TrackeditProjectMock> >();
        ON_CALL(*m_globalContext, currentProject()).WillByDefault(Return(m_currentProject));
        ON_CALL(*m_globalContext, currentTrackeditProject()).WillByDefault(Return(m_trackEditProject));
        initTestProject();

        m_selection = std::make_shared<Au3SelectionController>(ctx);
        m_history = std::make_shared<NiceMock<ProjectHistoryMock> >();
        m_realHistory = std::make_unique<Au3ProjectHistory>(ctx);
        ON_CALL(*m_history, historyChanged()).WillByDefault(Return(m_realHistory->historyChanged()));
        ON_CALL(*m_history, pushHistoryState(_, _)).WillByDefault([this](const std::string& description, const std::string& action) {
            m_realHistory->pushHistoryState(description, action);
        });
        m_clips = std::make_shared<Au3ClipsInteraction>(ctx);
        m_labels = std::make_shared<Au3LabelsInteraction>(ctx);
        m_operation = std::make_unique<TrackeditOperationController>(ctx, nullptr);
        auto* ioc = muse::modularity::ioc(ctx);
        ioc->registerExport<context::IGlobalContext>("utests", m_globalContext);
        ioc->registerExport<ISelectionController>("utests", m_selection);
        ioc->registerExport<IClipsInteraction>("utests", m_clips);
        ioc->registerExport<ILabelsInteraction>("utests", m_labels);
        ioc->registerExport<INotesInteraction>("utests", std::make_shared<Au3NotesInteraction>(ctx));
        ioc->registerExport<ITracksInteraction>("utests", std::make_shared<Au3TracksInteraction>(ctx));
        m_clipboard = std::make_shared<NiceMock<ClipboardMock> >();
        ioc->registerExport<ITrackeditClipboard>("utests", m_clipboard);
        ioc->registerExport<IProjectHistory>("utests", m_history);
        m_navigation = std::make_shared<NiceMock<TrackNavigationControllerMock> >();
        ioc->registerExport<ITrackNavigationController>("utests", m_navigation);
        m_configuration = std::make_shared<NiceMock<TrackeditConfigurationMock> >();
        muse::modularity::globalIoc()->registerExport<ITrackeditConfiguration>("utests", m_configuration);
        m_interactive = std::make_shared<NiceMock<muse::InteractiveMock> >();
        ioc->registerExport<muse::IInteractive>("utests", m_interactive);
        auto frequencyRestorer = std::make_unique<spectrogram::FrequencySelectionRestorer>(ctx);
        auto frequencySelection = std::make_shared<spectrogram::FrequencySelectionController>(ctx, std::move(frequencyRestorer));
        ioc->registerExport<spectrogram::IFrequencySelectionController>("utests", frequencySelection);

        TrackTemplateFactory factory(projectRef(), DEFAULT_SAMPLE_RATE);
        const auto source = factory.createTrackFromTemplate("source", { { 1.0, { { 0.1, TrackTemplateFactory::createNoise } } } });
        const auto sourceId = factory.addTrackToProject(source);
        m_destinationClipTrack = factory.addTrackFromTemplate("destination", {});
        m_sourceClip = { sourceId, source->GetSortedClipByIndex(0)->GetId() };
        auto& tracks = Au3TrackList::Get(projectRef());
        auto* sourceLabelTrack = ::LabelTrack::Create(tracks);
        m_destinationLabelTrack = ::LabelTrack::Create(tracks)->GetId();
        m_sourceLabel = { sourceLabelTrack->GetId(), sourceLabelTrack->AddLabel(SelectedRegion(2.0, 3.0), wxString()) };
        ON_CALL(*m_trackEditProject, label(_)).WillByDefault([this](const LabelKey& key) {
            auto* track = DomAccessor::findLabelTrack(projectRef(), Au3TrackId(key.trackId));
            const auto* label = track ? DomAccessor::findLabel(track, key.itemId) : nullptr;
            return label ? DomConverter::label(track, label) : Label {};
        });
        ON_CALL(*m_trackEditProject, clip(_)).WillByDefault([this](const ClipKey& key) {
            auto* track = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(key.trackId));
            const auto clip = track ? DomAccessor::findWaveClip(track, key.itemId) : nullptr;
            return clip ? DomConverter::clip(track, clip.get()) : Clip {};
        });

        muse::async::Notification projectChanged;
        ON_CALL(*m_globalContext, currentTrackeditProjectChanged()).WillByDefault(Return(projectChanged));
        m_selection->init();
        projectChanged.notify();

        if (GetParam()) {
            m_selection->setSelectedClips({ m_sourceClip }, true);
            m_selection->setSelectedLabels({ m_sourceLabel }, true);
        } else {
            m_selection->setSelectedLabels({ m_sourceLabel }, true);
            m_selection->setSelectedClips({ m_sourceClip }, true);
        }
        ON_CALL(*m_trackEditProject, notifyAboutTrackChanged(_)).WillByDefault([this](const Track&) { checkSelection(); });
        ON_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).WillByDefault([this](const Clip&) { checkSelection(); });
        ON_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).WillByDefault([this](const Clip&) { checkSelection(); });
        ON_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).WillByDefault([this](const Clip&) { checkSelection(); });
        m_realHistory->init();
    }

    void TearDown() override
    {
        Au3InteractionTestBase::TearDown();
        m_operation.reset();
        muse::modularity::globalIoc()->unregister<ITrackeditConfiguration>("utests");
        muse::modularity::removeIoC(m_testCtx);
    }

    SelectedRegion labelRegion()
    {
        auto* track = DomAccessor::findLabelTrack(projectRef(), Au3TrackId(m_sourceLabel.trackId));
        return DomAccessor::findLabel(track, m_sourceLabel.itemId)->selectedRegion;
    }

    void checkSelection()
    {
        for (const auto& key : m_selection->selectedClips()) {
            auto* track = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(key.trackId));
            ASSERT_NE(track, nullptr);
            EXPECT_NE(DomAccessor::findWaveClip(track, key.itemId), nullptr);
        }
        for (const auto& key : m_selection->selectedLabels()) {
            auto* track = DomAccessor::findLabelTrack(projectRef(), Au3TrackId(key.trackId));
            ASSERT_NE(track, nullptr);
            EXPECT_NE(DomAccessor::findLabel(track, key.itemId), nullptr);
        }
    }

    muse::RetVal<TrackItemKeyList> move(secs_t offset, int tracks)
    {
        return GetParam() ? m_operation->moveLabels(m_selection->selectedLabels(), offset, tracks)
               : m_operation->moveClips(m_selection->selectedClips(), offset, tracks);
    }

    muse::modularity::ContextPtr m_testCtx;
    std::shared_ptr<Au3SelectionController> m_selection;
    std::shared_ptr<Au3ClipsInteraction> m_clips;
    std::shared_ptr<Au3LabelsInteraction> m_labels;
    std::shared_ptr<ProjectHistoryMock> m_history;
    std::shared_ptr<TrackNavigationControllerMock> m_navigation;
    std::shared_ptr<TrackeditConfigurationMock> m_configuration;
    std::shared_ptr<ClipboardMock> m_clipboard;
    std::shared_ptr<muse::InteractiveMock> m_interactive;
    std::unique_ptr<Au3ProjectHistory> m_realHistory;
    std::unique_ptr<TrackeditOperationController> m_operation;
    ClipKey m_sourceClip;
    LabelKey m_sourceLabel;
    TrackId m_destinationClipTrack;
    TrackId m_destinationLabelTrack;
};

TEST_P(TrackeditOperationMoveTests, GroupItemsJoinsClipAndLabelUnderOneId)
{
    //! [GIVEN] The project resolves track types and hands out group id 7
    ON_CALL(*m_trackEditProject, track(_)).WillByDefault([this](TrackId id) -> std::optional<Track> {
        const auto* track = DomAccessor::findTrack(projectRef(), Au3TrackId(id));
        return track ? std::optional<Track>(DomConverter::track(track)) : std::nullopt;
    });
    ON_CALL(*m_trackEditProject, createNewGroupID(_)).WillByDefault(Return(int64_t(7)));

    //! [WHEN] The clip and the label are grouped
    m_operation->groupItems({ m_sourceClip, m_sourceLabel });

    //! [THEN] Both share the id and the group lists each of them
    EXPECT_EQ(m_operation->itemGroupId(m_sourceClip), 7);
    EXPECT_EQ(m_operation->itemGroupId(m_sourceLabel), 7);
    const ItemKeys group = m_operation->itemsInGroup(7);
    EXPECT_EQ(group.clips, ClipKeyList { m_sourceClip });
    EXPECT_EQ(group.labels, LabelKeyList { m_sourceLabel });

    //! [WHEN] The label is ungrouped on its own
    m_operation->ungroupItems({ m_sourceLabel });

    //! [THEN] It leaves the group and the clip stays
    EXPECT_EQ(m_operation->itemGroupId(m_sourceLabel), -1);
    EXPECT_EQ(m_operation->itemGroupId(m_sourceClip), 7);
    EXPECT_TRUE(m_operation->itemsInGroup(7).labels.empty());
}

TEST_P(TrackeditOperationMoveTests, MixedMoveUpdatesBothSelectionsBeforeHistory)
{
    EXPECT_CALL(*m_history, pushHistoryState(_, _)).WillOnce([this](const std::string& description, const std::string& action) {
        EXPECT_EQ(description, "Items moved");
        EXPECT_EQ(action, "Move items");
        checkSelection();
        ASSERT_EQ(m_selection->selectedClips().size(), 1u);
        ASSERT_EQ(m_selection->selectedLabels().size(), 1u);
        EXPECT_EQ(m_selection->selectedClips().front().trackId, m_destinationClipTrack);
        EXPECT_EQ(m_selection->selectedLabels().front().trackId, m_destinationLabelTrack);
        EXPECT_EQ(DomAccessor::findSelectedClips(projectRef()), m_selection->selectedClips());
        EXPECT_EQ(DomAccessor::findSelectedLabels(projectRef()), m_selection->selectedLabels());
        m_realHistory->pushHistoryState(description, action);
    });

    const auto result = move(0.5, 1);
    ASSERT_TRUE(result.ret);
    EXPECT_EQ(result.val, GetParam() ? m_selection->selectedLabels() : m_selection->selectedClips());
    checkSelection();
    EXPECT_EQ(m_selection->leftMostSelectedClipStartTime(), 1.5);
    EXPECT_EQ(m_selection->leftMostSelectedLabelStartTime(), 2.5);
    EXPECT_EQ(m_selection->selectedTracks(), (TrackIdList { m_destinationClipTrack, m_destinationLabelTrack }));

    const auto movedClips = m_selection->selectedClips();
    ASSERT_TRUE(m_realHistory->undoAvailable());
    m_realHistory->undo();
    checkSelection();
    EXPECT_EQ(DomAccessor::findSelectedClips(projectRef()), (ClipKeyList { m_sourceClip }));
    ASSERT_EQ(m_selection->selectedLabels().size(), 1u);
    EXPECT_EQ(m_selection->selectedLabels().front().trackId, m_sourceLabel.trackId);
    EXPECT_EQ(m_selection->leftMostSelectedLabelStartTime(), 2.0);
    EXPECT_EQ(DomAccessor::findSelectedLabels(projectRef()), m_selection->selectedLabels());
    ASSERT_TRUE(m_realHistory->redoAvailable());
    m_realHistory->redo();
    checkSelection();
    EXPECT_EQ(DomAccessor::findSelectedClips(projectRef()), movedClips);
    ASSERT_EQ(m_selection->selectedLabels().size(), 1u);
    EXPECT_EQ(m_selection->selectedLabels().front().trackId, m_destinationLabelTrack);
    EXPECT_EQ(m_selection->leftMostSelectedLabelStartTime(), 2.5);
    EXPECT_EQ(DomAccessor::findSelectedLabels(projectRef()), m_selection->selectedLabels());
}

TEST_P(TrackeditOperationMoveTests, MixedMoveUpWithMonoMixdownPublishesExistingClips)
{
    //! [GIVEN] A mono track holding a clip above a stereo track holding two grouped clips, and two grouped labels
    TrackTemplateFactory factory(projectRef(), DEFAULT_SAMPLE_RATE);
    const auto upper = factory.createTrackFromTemplate("upper", { { 3.0, { { 0.1, TrackTemplateFactory::createNoise } } } });
    auto lower = factory.createTrackFromTemplate("lower", {
            { 0.0, { { 0.1, TrackTemplateFactory::createNoise } } },
            { 1.0, { { 0.1, TrackTemplateFactory::createNoise } } }
        });
    lower = lower->MonoToStereo();
    const TrackId upperId = factory.addTrackToProject(upper);
    const TrackId lowerId = factory.addTrackToProject(lower);
    const ClipKeyList clips {
        { lowerId, lower->GetSortedClipByIndex(0)->GetId() },
        { lowerId, lower->GetSortedClipByIndex(1)->GetId() }
    };
    Au3LabelTrack* labelTrack = DomAccessor::findLabelTrack(projectRef(), Au3TrackId(m_sourceLabel.trackId));
    const LabelKey secondLabel { m_sourceLabel.trackId, labelTrack->AddLabel(SelectedRegion(4.0, 5.0), wxString()) };
    ON_CALL(*m_trackEditProject, track(_)).WillByDefault([this](TrackId id) -> std::optional<Track> {
        const auto* track = DomAccessor::findTrack(projectRef(), Au3TrackId(id));
        return track ? std::optional<Track>(DomConverter::track(track)) : std::nullopt;
    });
    ON_CALL(*m_trackEditProject, createNewGroupID(_)).WillByDefault(Return(int64_t(7)));
    m_operation->groupItems({ clips.at(0), clips.at(1), m_sourceLabel, secondLabel });
    m_selection->setSelectedClips(clips, true);
    m_selection->setSelectedLabels({ m_sourceLabel, secondLabel }, true);
    ON_CALL(*m_navigation, focus()).WillByDefault(Return(TrackFocus::item(clips.front())));

    //! [GIVEN] Every published clip key must name an existing clip
    int publications = 0;
    m_selection->clipsSelected().onReceive(m_operation.get(), [&](const ClipKeyList& keys) {
        ++publications;
        for (const ClipKey& key : keys) {
            auto* track = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(key.trackId));
            ASSERT_NE(track, nullptr) << "track " << key.trackId;
            EXPECT_NE(DomAccessor::findWaveClip(track, key.itemId), nullptr) << "clip " << key.itemId << " on track " << key.trackId;
        }
    });

    //! [WHEN] The group is moved up by one track, which mixes the clips down to mono
    const auto result = m_operation->moveClips(clips, 0.2, -1);
    ASSERT_TRUE(result.ret);

    //! [THEN] The clips landed on the upper track and stayed grouped with the labels
    ASSERT_EQ(result.val.size(), 2u);
    for (const ClipKey& key : result.val) {
        EXPECT_EQ(key.trackId, upperId);
        EXPECT_EQ(m_operation->itemGroupId(key), m_operation->itemGroupId(m_sourceLabel));
    }
    EXPECT_GE(publications, 1);
    checkSelection();
}

TEST_P(TrackeditOperationMoveTests, MoveIgnoresDragCancelArrivingWhileAskingAboutMixdown)
{
    //! [GIVEN] A mono track holding a clip above a stereo track holding two clips, saved as the drag's starting state
    TrackTemplateFactory factory(projectRef(), DEFAULT_SAMPLE_RATE);
    const auto upper = factory.createTrackFromTemplate("upper", { { 3.0, { { 0.1, TrackTemplateFactory::createNoise } } } });
    auto lower = factory.createTrackFromTemplate("lower", {
            { 0.0, { { 0.1, TrackTemplateFactory::createNoise } } },
            { 1.0, { { 0.1, TrackTemplateFactory::createNoise } } }
        });
    lower = lower->MonoToStereo();
    const TrackId upperId = factory.addTrackToProject(upper);
    const TrackId lowerId = factory.addTrackToProject(lower);
    const ClipKeyList clips {
        { lowerId, lower->GetSortedClipByIndex(0)->GetId() },
        { lowerId, lower->GetSortedClipByIndex(1)->GetId() }
    };
    m_realHistory->modifyState(false);
    ON_CALL(*m_history, interactionOngoing()).WillByDefault(Return(true));
    ON_CALL(*m_history, rollbackState()).WillByDefault([this]() { m_realHistory->rollbackState(); });
    m_selection->setSelectedClips(clips, true);
    m_selection->setSelectedLabels({}, true);

    //! [GIVEN] Opening the mixdown question cancels the drag's mouse grab, which the view answers with a drag-edit cancel
    ON_CALL(*m_configuration, askBeforeConvertingToMonoOrStereo()).WillByDefault(Return(true));
    ON_CALL(*m_interactive, buttonData(_)).WillByDefault([](muse::IInteractive::Button button) {
        return muse::IInteractive::ButtonData(static_cast<int>(button), "");
    });
    ON_CALL(*m_interactive, warningSync(_, _, _, _, _, _)).WillByDefault([this](auto&&...) {
        m_operation->cancelItemDragEdit();
        return muse::IInteractive::Result(static_cast<int>(muse::IInteractive::Button::Yes), true);
    });

    //! [GIVEN] Every published clip key must name an existing clip
    m_selection->clipsSelected().onReceive(m_operation.get(), [&](const ClipKeyList& keys) {
        for (const ClipKey& key : keys) {
            auto* track = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(key.trackId));
            ASSERT_NE(track, nullptr) << "track " << key.trackId;
            EXPECT_NE(DomAccessor::findWaveClip(track, key.itemId), nullptr) << "clip " << key.itemId;
        }
    });

    //! [WHEN] The clips are moved up, which asks about the mixdown while the move is under way
    const auto result = m_operation->moveClips(clips, 0.2, -1);
    ASSERT_TRUE(result.ret);

    //! [THEN] The stray cancel changed nothing and the clips landed on the upper track
    const Au3WaveTrack* upperTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(upperId));
    ASSERT_NE(upperTrack, nullptr);
    EXPECT_EQ(upperTrack->NIntervals(), 3u);
    for (const ClipKey& key : result.val) {
        EXPECT_EQ(key.trackId, upperId);
    }
    checkSelection();
}

TEST_P(TrackeditOperationMoveTests, CopyItemsCopiesEachTrackOfTheItemsShiftedToTheLeftmostItem)
{
    //! [GIVEN] Only the clip's track is selected: the label is focused, not selected, as the keyboard leaves it
    m_selection->setSelectedTracks({ m_sourceClip.trackId }, true);

    //! [EXPECT] The clipboard is cleared and gets one copy per track that holds an item, without touching the history
    std::vector<ITrackDataPtr> copies;
    EXPECT_CALL(*m_clipboard, clearTrackData()).Times(1);
    EXPECT_CALL(*m_clipboard, addTrackData(_)).WillRepeatedly([&copies](ITrackDataPtr data) { copies.push_back(data); });
    EXPECT_CALL(*m_history, pushHistoryState(_, _)).Times(0);

    //! [WHEN] The selected clip and label are copied
    ASSERT_TRUE(m_operation->copyItems({ m_sourceClip }, { m_sourceLabel }));

    //! [THEN] The clip at 1.0 and the label at 2.0 are shifted so the clip starts the clipboard at 0.0
    ASSERT_EQ(copies.size(), 2u);
    std::vector<double> startTimes;
    for (const ITrackDataPtr& data : copies) {
        startTimes.push_back(std::static_pointer_cast<Au3TrackData>(data)->track()->GetStartTime());
    }
    std::sort(startTimes.begin(), startTimes.end());
    EXPECT_DOUBLE_EQ(startTimes.at(0), 0.0);
    EXPECT_DOUBLE_EQ(startTimes.at(1), 1.0);
    checkSelection();
}

TEST_P(TrackeditOperationMoveTests, CopyItemsShiftsToTheLeftmostCopiedItemEvenWhenNothingIsSelected)
{
    //! [GIVEN] Nothing is selected: the items reach copyItems only because they are focused
    m_selection->resetSelectedClips();
    m_selection->resetSelectedLabels();
    m_selection->setSelectedTracks({ m_sourceClip.trackId }, true);

    std::vector<ITrackDataPtr> copies;
    ON_CALL(*m_clipboard, addTrackData(_)).WillByDefault([&copies](ITrackDataPtr data) { copies.push_back(data); });

    //! [WHEN] The clip and the label are copied
    ASSERT_TRUE(m_operation->copyItems({ m_sourceClip }, { m_sourceLabel }));

    //! [THEN] The offset comes from the copied items, so the clip at 1.0 still starts the clipboard at 0.0
    ASSERT_EQ(copies.size(), 2u);
    std::vector<double> startTimes;
    for (const ITrackDataPtr& data : copies) {
        startTimes.push_back(std::static_pointer_cast<Au3TrackData>(data)->track()->GetStartTime());
    }
    std::sort(startTimes.begin(), startTimes.end());
    EXPECT_DOUBLE_EQ(startTimes.at(0), 0.0);
    EXPECT_DOUBLE_EQ(startTimes.at(1), 1.0);
}

TEST_P(TrackeditOperationMoveTests, CutItemsCopiesRemovesAndPushesOneCutState)
{
    //! [GIVEN] Only the clip's track is selected, so the label must still reach the clipboard before it is removed
    m_selection->setSelectedTracks({ m_sourceClip.trackId }, true);

    //! [EXPECT] One copy per track that holds an item and a single history state naming the cut
    EXPECT_CALL(*m_clipboard, addTrackData(_)).Times(2);
    EXPECT_CALL(*m_history, pushHistoryState(_, _)).WillOnce([](const std::string& description, const std::string& action) {
        EXPECT_EQ(description, "Cut to the clipboard");
        EXPECT_EQ(action, "Cut multiple items");
    });

    //! [WHEN] The selected clip and label are cut
    ASSERT_TRUE(m_operation->cutItems({ m_sourceClip }, { m_sourceLabel }, false));

    //! [THEN] Both items are gone from the project and nothing stays selected
    auto* clipTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(m_sourceClip.trackId));
    auto* labelTrack = DomAccessor::findLabelTrack(projectRef(), Au3TrackId(m_sourceLabel.trackId));
    ASSERT_NE(clipTrack, nullptr);
    ASSERT_NE(labelTrack, nullptr);
    EXPECT_EQ(DomAccessor::findWaveClip(clipTrack, m_sourceClip.itemId), nullptr);
    EXPECT_EQ(DomAccessor::findLabel(labelTrack, m_sourceLabel.itemId), nullptr);
    EXPECT_TRUE(m_selection->selectedClips().empty());
    EXPECT_TRUE(m_selection->selectedLabels().empty());
}

TEST_P(TrackeditOperationMoveTests, MixedHorizontalMoveClampsBothTypesTogether)
{
    EXPECT_CALL(*m_history, pushHistoryState(_, _)).Times(1);

    const auto result = move(-10.0, 0);

    ASSERT_TRUE(result.ret);
    checkSelection();
    EXPECT_EQ(m_selection->leftMostSelectedClipStartTime(), 0.0);
    EXPECT_EQ(m_selection->leftMostSelectedLabelStartTime(), 1.0);
}

TEST_P(TrackeditOperationMoveTests, ClipMoveFailureRollsBackLabelsAndBothSelections)
{
    const auto originalTracks = m_selection->selectedTracks();
    auto failedClips = std::make_shared<NiceMock<ClipsInteractionMock> >();
    auto* ioc = muse::modularity::ioc(m_testCtx);
    ioc->unregister<IClipsInteraction>("utests");
    ioc->registerExport<IClipsInteraction>("utests", failedClips);
    ON_CALL(*failedClips, clipStartTime(_)).WillByDefault(Return(1.0));
    EXPECT_CALL(*failedClips, moveClips(_, _, _))
    .WillOnce(Return(muse::RetVal<ClipKeyList>::make_ret(make_ret(Err::DownmixingIsNotAllowed))));
    EXPECT_CALL(*m_history, pushHistoryState(_, _)).Times(0);
    EXPECT_CALL(*m_history, rollbackState()).WillOnce([this] { m_realHistory->rollbackState(); });
    EXPECT_CALL(*m_trackEditProject, reload()).WillOnce([this] { checkSelection(); });

    const auto result = move(0.5, 1);

    EXPECT_EQ(result.ret.code(), static_cast<int>(Err::DownmixingIsNotAllowed));
    EXPECT_EQ(m_selection->selectedClips(), (ClipKeyList { m_sourceClip }));
    ASSERT_EQ(m_selection->selectedLabels().size(), 1u);
    EXPECT_EQ(m_selection->selectedLabels().front().trackId, m_sourceLabel.trackId);
    EXPECT_EQ(DomAccessor::findSelectedLabels(projectRef()), m_selection->selectedLabels());
    EXPECT_EQ(m_selection->selectedTracks(), originalTracks);
    checkSelection();
    EXPECT_EQ(m_selection->leftMostSelectedClipStartTime(), 1.0);
    EXPECT_EQ(m_selection->leftMostSelectedLabelStartTime(), 2.0);
}

TEST_P(TrackeditOperationMoveTests, RangeSelectionMoveTakesTheWholeGroupAlong)
{
    //! [GIVEN] The source clip, a clip on another track and the label are grouped
    TrackTemplateFactory factory(projectRef(), DEFAULT_SAMPLE_RATE);
    const auto other = factory.createTrackFromTemplate("other", { { 3.0, { { 0.1, TrackTemplateFactory::createNoise } } } });
    const TrackId otherId = factory.addTrackToProject(other);
    const ClipKey otherClip { otherId, other->GetSortedClipByIndex(0)->GetId() };
    ON_CALL(*m_trackEditProject, track(_)).WillByDefault([this](TrackId id) -> std::optional<Track> {
        const auto* track = DomAccessor::findTrack(projectRef(), Au3TrackId(id));
        return track ? std::optional<Track>(DomConverter::track(track)) : std::nullopt;
    });
    ON_CALL(*m_trackEditProject, createNewGroupID(_)).WillByDefault(Return(int64_t(7)));
    m_operation->groupItems({ m_sourceClip, otherClip, m_sourceLabel });

    //! [GIVEN] A time selection lies within the source clip only
    m_selection->setDataSelectedStartTime(1.02, true);
    m_selection->setDataSelectedEndTime(1.08, true);
    m_selection->setClipsIntersectingRangeSelection({ m_sourceClip });
    m_selection->setLabelsIntersectingRangeSelection({});

    //! [WHEN] The range selection is moved
    ASSERT_TRUE(m_operation->moveRangeSelection(0.5, true));

    //! [THEN] The whole group moved by the same offset, not only the clip under the selection
    EXPECT_EQ(m_clips->clipStartTime(m_sourceClip), 1.5);
    EXPECT_EQ(m_clips->clipStartTime(otherClip), 3.5);
    EXPECT_EQ(m_trackEditProject->label(m_sourceLabel).startTime, 2.5);
}

TEST_P(TrackeditOperationMoveTests, RangeSelectionMoveItemsIncludeTheWholeGroup)
{
    //! [GIVEN] The source clip and a clip on another track are grouped, the label is not
    TrackTemplateFactory factory(projectRef(), DEFAULT_SAMPLE_RATE);
    const auto other = factory.createTrackFromTemplate("other", { { 3.0, { { 0.1, TrackTemplateFactory::createNoise } } } });
    const TrackId otherId = factory.addTrackToProject(other);
    const ClipKey otherClip { otherId, other->GetSortedClipByIndex(0)->GetId() };
    ON_CALL(*m_trackEditProject, track(_)).WillByDefault([this](TrackId id) -> std::optional<Track> {
        const auto* track = DomAccessor::findTrack(projectRef(), Au3TrackId(id));
        return track ? std::optional<Track>(DomConverter::track(track)) : std::nullopt;
    });
    ON_CALL(*m_trackEditProject, createNewGroupID(_)).WillByDefault(Return(int64_t(7)));
    m_operation->groupItems({ m_sourceClip, otherClip });

    //! [GIVEN] A time selection lies within the source clip only
    m_selection->setClipsIntersectingRangeSelection({ m_sourceClip });
    m_selection->setLabelsIntersectingRangeSelection({});

    //! [WHEN] The items a range move would take are asked for
    const ItemKeys items = m_operation->rangeSelectionMoveItems();

    //! [THEN] They are the clip under the selection and the rest of its group, without the ungrouped label
    EXPECT_EQ(items.clips, (ClipKeyList { m_sourceClip, otherClip }));
    EXPECT_TRUE(items.labels.empty());
}

TEST_P(TrackeditOperationMoveTests, BoundaryDragReleasedWithoutAFinalMovePushesOneState)
{
    //! [GIVEN] A trim drag that changes the clip, then a move and the release that change nothing
    auto clips = std::make_shared<NiceMock<ClipsInteractionMock> >();
    auto* ioc = muse::modularity::ioc(m_testCtx);
    ioc->unregister<IClipsInteraction>("utests");
    ioc->registerExport<IClipsInteraction>("utests", clips);
    EXPECT_CALL(*clips, trimClipsRight(_, _, _, false)).WillOnce(Return(secs_t(-0.01))).WillOnce(Return(std::nullopt));
    EXPECT_CALL(*clips, trimClipsRight(_, _, _, true)).WillOnce(Return(std::nullopt));

    //! [EXPECT] The drag is recorded as one history state
    EXPECT_CALL(*m_history, pushHistoryState(_, _, _)).Times(1);

    //! [WHEN] The drag is reported step by step
    //! [THEN] Every step reports that the drag changed the clip
    EXPECT_TRUE(m_operation->trimClipsRight({ m_sourceClip }, 0.01, 0.001, false, UndoPushType::NONE));
    EXPECT_TRUE(m_operation->trimClipsRight({ m_sourceClip }, 0.0, 0.001, false, UndoPushType::NONE));
    EXPECT_TRUE(m_operation->trimClipsRight({ m_sourceClip }, 0.0, 0.001, true, UndoPushType::NONE));
}

TEST_P(TrackeditOperationMoveTests, BoundaryClickWithoutMovingPushesNoState)
{
    //! [GIVEN] A stretch handle clicked and released without changing the clip
    auto clips = std::make_shared<NiceMock<ClipsInteractionMock> >();
    auto* ioc = muse::modularity::ioc(m_testCtx);
    ioc->unregister<IClipsInteraction>("utests");
    ioc->registerExport<IClipsInteraction>("utests", clips);
    EXPECT_CALL(*clips, stretchClipsLeft(_, _, _, true)).WillOnce(Return(std::nullopt));

    //! [EXPECT] Nothing is recorded
    EXPECT_CALL(*m_history, pushHistoryState(_, _, _)).Times(0);

    //! [WHEN] The release is reported
    //! [THEN] It reports no change
    EXPECT_FALSE(m_operation->stretchClipsLeft({ m_sourceClip }, 0.0, 0.001, true, UndoPushType::NONE));
}

TEST_P(TrackeditOperationMoveTests, CoTrimThatLeavesTheClipLeavesTheLabels)
{
    //! [GIVEN] A trim released while the clip stays where it is, e.g. on its sample boundary, and a label is selected
    auto clips = std::make_shared<NiceMock<ClipsInteractionMock> >();
    auto* ioc = muse::modularity::ioc(m_testCtx);
    ioc->unregister<IClipsInteraction>("utests");
    ioc->registerExport<IClipsInteraction>("utests", clips);
    EXPECT_CALL(*clips, trimClipsLeft(_, _, _, true)).WillOnce(Return(std::nullopt));

    //! [EXPECT] Nothing is recorded
    EXPECT_CALL(*m_history, pushHistoryState(_, _, _)).Times(0);

    //! [WHEN] The release is reported with a move
    //! [THEN] It reports no change, and the label is where it was
    EXPECT_FALSE(m_operation->trimClipsLeft({ m_sourceClip }, 0.25, 0.001, true, UndoPushType::NONE));
    EXPECT_DOUBLE_EQ(labelRegion().t0(), 2.0);
}

TEST_P(TrackeditOperationMoveTests, LabelsOfACoTrimFollowTheLeftEdgeOfTheClip)
{
    //! [GIVEN] A clip that moves its left edge by less than it is asked to, as one at the start of its audio does
    auto clips = std::make_shared<NiceMock<ClipsInteractionMock> >();
    auto* ioc = muse::modularity::ioc(m_testCtx);
    ioc->unregister<IClipsInteraction>("utests");
    ioc->registerExport<IClipsInteraction>("utests", clips);
    ON_CALL(*clips, trimClipsLeft(_, _, _, _)).WillByDefault(Return(secs_t(-0.3)));

    //! [WHEN] Its left edge is dragged a second to the left, with a label from 2 to 3 selected
    m_operation->trimClipsLeft({ m_sourceClip }, -1.0, 0.001, false, UndoPushType::NONE);

    //! [THEN] The label starts 0.3 earlier, as the clip does, and not a second earlier
    EXPECT_NEAR(labelRegion().t0(), 1.7, 1e-9);
    EXPECT_DOUBLE_EQ(labelRegion().t1(), 3.0);
}

TEST_P(TrackeditOperationMoveTests, LabelsOfACoTrimFollowTheRightEdgeOfTheClip)
{
    //! [GIVEN] A clip that moves its right edge by less than it is asked to
    auto clips = std::make_shared<NiceMock<ClipsInteractionMock> >();
    auto* ioc = muse::modularity::ioc(m_testCtx);
    ioc->unregister<IClipsInteraction>("utests");
    ioc->registerExport<IClipsInteraction>("utests", clips);
    ON_CALL(*clips, trimClipsRight(_, _, _, _)).WillByDefault(Return(secs_t(0.2)));

    //! [WHEN] Its right edge is dragged a second to the right, with a label from 2 to 3 selected
    m_operation->trimClipsRight({ m_sourceClip }, -1.0, 0.001, false, UndoPushType::NONE);

    //! [THEN] The label ends 0.2 later, as the clip does, and not a second later
    EXPECT_DOUBLE_EQ(labelRegion().t0(), 2.0);
    EXPECT_NEAR(labelRegion().t1(), 3.2, 1e-9);
}

TEST_P(TrackeditOperationMoveTests, ChangingTheTitleOfATrackAddedForARecordingPushesNoHistoryState)
{
    //! [GIVEN] A track added for a recording, which the current state doesn't have
    auto& pendingTracks = PendingTracks::Get(projectRef());
    pendingTracks.RegisterAddedForRecording(*DomAccessor::findTrack(projectRef(), Au3TrackId(m_destinationClipTrack)));
    m_realHistory->pushHistoryState("recording", "recording");

    const size_t stateCount = m_realHistory->undoRedoActionCount();

    //! [WHEN] Its title changes
    EXPECT_TRUE(m_operation->changeTrackTitle(m_destinationClipTrack, muse::String(u"Take")));

    //! [THEN] No history state is pushed
    EXPECT_EQ(m_realHistory->undoRedoActionCount(), stateCount);

    pendingTracks.ApplyPendingTracks();
}

TEST_P(TrackeditOperationMoveTests, ChangingTheTitleOfATrackOfTheHistoryPushesAHistoryState)
{
    const size_t stateCount = m_realHistory->undoRedoActionCount();

    //! [WHEN] The title of a track of the history changes
    EXPECT_TRUE(m_operation->changeTrackTitle(m_destinationClipTrack, muse::String(u"Take")));

    //! [THEN] A history state is pushed
    EXPECT_EQ(m_realHistory->undoRedoActionCount(), stateCount + 1);
}

INSTANTIATE_TEST_SUITE_P(SelectionOrder, TrackeditOperationMoveTests, Bool());
}
