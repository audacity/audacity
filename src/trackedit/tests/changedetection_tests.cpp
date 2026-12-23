/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "../internal/changedetection.h"

#include "mocks/trackeditprojectmock.h"

using ::testing::NiceMock;
using ::testing::Return;
using ::testing::Truly;
using ::testing::_;

namespace au::trackedit {
class ChangeDetectionTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_trackEditProject = std::make_shared<NiceMock<TrackeditProjectMock> >();

        std::srand(std::time({}));
    }

    void TearDown() override
    {
    }

    static TracksAndItems buildTracksAndClips()
    {
        constexpr int trackCount = 5;

        TracksAndItems structure;

        // Adding tracks and clips vectors:
        for (int i = 0; i < trackCount; ++i) {
            addOneTrack(structure, i);
        }

        // Adding an increasing number of clips to each track:
        for (int i = 0; i < trackCount; ++i) {
            for (int j = 0; j <= i; ++j) {
                addClipToTrack(structure, i, j);
            }
        }

        // Adding an increasing number of labels to each track:
        for (int i = 0; i < trackCount; ++i) {
            for (int j = 0; j <= i; ++j) {
                addLabelToTrack(structure, i, j);
            }
        }

        return structure;
    }

    static void addOneTrack(TracksAndItems& structure, int id)
    {
        structure.tracks.emplace_back();
        structure.clips.emplace_back();
        structure.labels.emplace_back();
        structure.notes.emplace_back();
        structure.tracks.back().id = id;

        // None of the below should cause a change trigger:
        structure.tracks.back().title = std::to_string(id).c_str();

        switch (id % 2) {
        case 1:
            structure.tracks.back().type = TrackType::Mono;
            break;
        default:
            structure.tracks.back().type = TrackType::Stereo;
            break;

            // The below are unused in the tests. If they're used we can introduce them.
            // structure.tracks.back().type = TrackType::Label;
            // structure.tracks.back().type = TrackType::Undefined;
        }

        structure.tracks.back().colorIndex = (std::rand() % 9) + 1;
    }

    static void addClipToTrack(TracksAndItems& structure, TrackId trackId, int j)
    {
        auto& newClip = structure.clips[trackId].emplace_back();
        newClip.key.itemId = j;
        newClip.key.trackId = trackId;

        // None of the below should cause a change trigger:
        newClip.title = std::to_string(j).c_str();

        if (j % 2 == 0) {
            newClip.colorIndex = (std::rand() % 9) + 1;
            newClip.optimizeForVoice = false;
            newClip.stretchToMatchTempo = true;
        } else {
            newClip.colorIndex = CLIP_COLOR_INDEX_NONE;
            newClip.optimizeForVoice = true;
            newClip.stretchToMatchTempo = false;
        }
    }

    static void addLabelToTrack(TracksAndItems& structure, TrackId trackId, int j)
    {
        auto& newLabel = structure.labels[trackId].emplace_back();
        newLabel.key.itemId = j;
        newLabel.key.trackId = trackId;

        // None of the below should cause a change trigger:
        newLabel.title = std::to_string(j).c_str();
        newLabel.startTime = j * 10.0;
        newLabel.endTime = (j + 1) * 10.0;
        newLabel.colorIndex = (std::rand() % 9) + 1;
    }

    std::shared_ptr<TrackeditProjectMock> m_trackEditProject;
};

TEST_F(ChangeDetectionTests, TestNotificationsWhenTheresNoChanges)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    //! The above are equal. No change notifications are expected.

    EXPECT_EQ(before.tracks.size(), after.tracks.size());

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);

    //! If there are no changes detected,
    //  change detection will reload the project so that it's not out of sync with mode.
    EXPECT_CALL(*m_trackEditProject, reload()).Times(1);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

////////////////////////////////////////////////
/// Tests for track change notification:
////////////////////////////////////////////////

TEST_F(ChangeDetectionTests, TestTrackNotificationsForAddingOneTrack)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    addOneTrack(after, after.tracks.size());

    EXPECT_NE(before.tracks.size(), after.tracks.size());

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(1);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestTrackNotificationsForAddingTwoTracks)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    addOneTrack(after, static_cast<int>(after.tracks.size()));
    addOneTrack(after, static_cast<int>(after.tracks.size()));

    EXPECT_NE(before.tracks.size(), after.tracks.size());

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(2);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestTrackNotificationsForRemovingOneTrack)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.tracks.pop_back();
    after.clips.pop_back();
    after.labels.pop_back();

    const auto removedClips = before.clips[before.tracks.size() - 1].size();

    EXPECT_NE(before.tracks.size(), after.tracks.size());

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(1);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(static_cast<int>(removedClips));
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestTrackNotificationsForRemovingTwoTracks)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.tracks.pop_back();
    after.clips.pop_back();
    after.labels.pop_back();

    after.tracks.pop_back();
    after.clips.pop_back();
    after.labels.pop_back();

    const auto removedClips = before.clips[before.clips.size() - 1].size() + before.clips[before.clips.size() - 2].size();

    EXPECT_NE(before.tracks.size(), after.tracks.size());

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(2);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(static_cast<int>(removedClips));
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestTrackNotificationsForReordering)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    EXPECT_EQ(before.tracks.size(), after.tracks.size());

    // Swapping the ID's
    before.tracks.back().id = 0;

    for (Clip& clip : before.clips.back()) {
        clip.key.trackId = 0;
    }

    before.tracks.front().id = 4;

    for (Clip& clip : before.clips.front()) {
        clip.key.trackId = 4;
    }

    // Reordering is detected indirectly, as removal and addition.
    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(1);

    // With the added side effect,
    // that since the ID's pre-existed, clip addition/removal is triggered.
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestTrackNotificationForTitleChange)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    EXPECT_EQ(before.tracks.size(), after.tracks.size());

    before.tracks.back().title = "new title";

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(1);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

////////////////////////////////////////////////
/// Tests for clip change notification:
////////////////////////////////////////////////

TEST_F(ChangeDetectionTests, TestClipNotificationAddingOne)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    addClipToTrack(after, after.tracks.back().id, static_cast<int>(after.clips.back().size()));

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationAddingTwo)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    addClipToTrack(after, after.tracks.front().id, static_cast<int>(after.clips.front().size()));
    addClipToTrack(after, after.tracks.back().id, static_cast<int>(after.clips.back().size()));

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationRemovingOne)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().pop_back();

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationRemovingTwo)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.front().pop_back();
    after.clips.back().pop_back();

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangeStartTime)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().back().startTime += 200;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(1);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangeEndTime)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().back().endTime += after.clips.back().back().startTime + 200;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(1);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangeStereo)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    if (after.tracks.back().type == TrackType::Stereo) {
        after.tracks.back().type = TrackType::Mono;
    } else {
        after.tracks.back().type = TrackType::Stereo;
    }

    for (auto& clip : after.clips.back()) {
        clip.stereo = !clip.stereo;
    }

    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(5);

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangePitch)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().back().pitch = 100;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(1);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangeSpeed)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().back().speed = 10.0;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(1);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangeGroup)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().back().groupId = 2;
    after.clips.back().front().groupId = 2;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(2);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangeVersion)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().back().clipVersion++;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(1);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

////////////////////////////////////////////////
/// Compound changes:
////////////////////////////////////////////////

TEST_F(ChangeDetectionTests, TestNotificationsForAddingOneTrackAndOneClip)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    addOneTrack(after, after.tracks.size());

    addClipToTrack(after, after.tracks.front().id, static_cast<int>(after.clips.front().size()));

    EXPECT_NE(before.tracks.size(), after.tracks.size());

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(1);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationAddingTwoAndRemovingTwo)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.front().pop_back();
    after.clips.back().pop_back();

    int newClipIdNumber = static_cast<int>(after.clips.back().size()) + 1;

    addClipToTrack(after, after.tracks.front().id, newClipIdNumber);
    addClipToTrack(after, after.tracks.back().id, newClipIdNumber + 1);

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestClipNotificationChangeTitle)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.clips.back().back().title = "new clip title";

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(1);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

////////////////////////////////////////////////
/// Tests for label change notification:
////////////////////////////////////////////////

TEST_F(ChangeDetectionTests, TestLabelNotificationAddingOne)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    addLabelToTrack(after, after.tracks.back().id, static_cast<int>(after.labels.back().size()));

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestLabelNotificationAddingTwo)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    addLabelToTrack(after, after.tracks.front().id, static_cast<int>(after.labels.front().size()));
    addLabelToTrack(after, after.tracks.back().id, static_cast<int>(after.labels.back().size()));

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestLabelNotificationRemovingOne)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.labels.back().pop_back();

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestLabelNotificationRemovingTwo)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.labels.front().pop_back();
    after.labels.back().pop_back();

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestLabelNotificationChangeStartTime)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.labels.back().back().startTime += 200;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(1);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestLabelNotificationChangeEndTime)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.labels.back().back().endTime += 200;

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(1);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestLabelNotificationChangeTitle)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.labels.back().back().title = "new label title";

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(1);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, TestLabelNotificationAddingTwoAndRemovingTwo)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    after.labels.front().pop_back();
    after.labels.back().pop_back();

    int newLabelIdNumber = static_cast<int>(after.labels.back().size()) + 1;

    addLabelToTrack(after, after.tracks.front().id, newLabelIdNumber);
    addLabelToTrack(after, after.tracks.back().id, newLabelIdNumber + 1);

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackRemoved()).Times(0);
    EXPECT_CALL(*m_trackEditProject, trackChanged()).Times(0);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutClipAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutClipChanged(_)).Times(0);

    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelAdded(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelRemoved(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, notifyAboutLabelChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

namespace {
Note makeTestNote(int trackId, int64_t itemId, int pitch = 60, double start = 0.5, double dur = 0.25, int velocity = 100)
{
    Note n;
    n.key = NoteKey { trackId, itemId };
    n.pitch = pitch;
    n.startTime = start;
    n.duration = dur;
    n.velocity = velocity;
    return n;
}
}

TEST_F(ChangeDetectionTests, NoteAddedTriggersNoteAddedNotificationWithoutReload)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    const Note note = makeTestNote(1, 1001, 64, 1.0, 0.5, 110);
    after.notes[1].push_back(note);

    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteAdded(_)).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, NoteRemovedTriggersNoteRemovedNotificationWithoutReload)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    before.notes[2].push_back(makeTestNote(2, 2002));
    before.notes[2].push_back(makeTestNote(2, 2003, 62));
    after.notes[2].push_back(makeTestNote(2, 2002));

    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteRemoved(_)).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteChanged(_)).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, NoteFieldChangeTriggersNoteChangedNotification)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    before.notes[0].push_back(makeTestNote(0, 3003, 60, 0.5, 0.25, 100));
    after.notes[0].push_back(makeTestNote(0, 3003, 60, 0.75, 0.5, 80)); // moved & velocity changed

    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteChanged(_)).Times(1);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, UnchangedNotesDoNotTriggerNoteNotifications)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    before.notes[1].push_back(makeTestNote(1, 4004, 61, 1.5, 0.25, 95));
    after.notes[1].push_back(makeTestNote(1, 4004, 61, 1.5, 0.25, 95));

    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteAdded(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteRemoved(_)).Times(0);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteChanged(_)).Times(0);
    // No item changes detected triggers a full UI reload (same as existing unchanged tests)
    EXPECT_CALL(*m_trackEditProject, reload()).Times(1);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

TEST_F(ChangeDetectionTests, AddedMidiTrackAlsoNotifiesItsInitialNotes)
{
    TracksAndItems before = buildTracksAndClips();
    TracksAndItems after = buildTracksAndClips();

    const int newIndex = static_cast<int>(after.tracks.size());
    addOneTrack(after, newIndex);
    after.notes[newIndex].push_back(makeTestNote(newIndex, 5001, 60));
    after.notes[newIndex].push_back(makeTestNote(newIndex, 5002, 64, 1.0));

    EXPECT_CALL(*m_trackEditProject, trackInserted()).Times(1);
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteAdded(_)).Times(2);
    EXPECT_CALL(*m_trackEditProject, reload()).Times(0);

    changeDetection::notifyOfUndoRedo(before, after, m_trackEditProject);
}

}
