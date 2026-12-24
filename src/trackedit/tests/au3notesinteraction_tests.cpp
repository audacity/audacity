/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <algorithm>
#include <memory>
#include <vector>

#include "../internal/au3/au3notesinteraction.h"
#include "../internal/au3/au3tracksinteraction.h"
#include "../internal/au3/au3clipsinteraction.h"
#include "../internal/au3/au3trackdata.h"
#include "../internal/au3/au3trackeditproject.h"
#include "../internal/au3/au3projecthistory.h"
#include "../internal/trackeditoperationcontroller.h"
#include "../internal/undomanager.h"

#include "au3interactiontestbase.h"
#include "mocks/selectioncontrollermock.h"
#include "mocks/tracknavigationcontrollermock.h"

#include "trackediterrors.h"
#include "au3-midi-track/MidiTrack.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/internal/wxtypes_convert.h"

#include <QTemporaryDir>

using ::testing::_;
using ::testing::NiceMock;
using ::testing::Return;

namespace au::trackedit
{
using namespace au::au3;
class Au3NotesInteractionTests : public Au3InteractionTestBase
{
public:
    void SetUp() override
    {
        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock>>();
        m_currentProject = std::make_shared<NiceMock<project::AudacityProjectMock>>();
        m_trackEditProject = std::make_shared<NiceMock<TrackeditProjectMock>>();
        m_selectionController = std::make_shared<NiceMock<SelectionControllerMock>>();
        m_trackNavigationController = std::make_shared<NiceMock<TrackNavigationControllerMock>>();

        m_notesInteraction = std::make_shared<Au3NotesInteraction>(muse::modularity::globalCtx());
        m_notesInteraction->globalContext.set(m_globalContext);

        ON_CALL(*m_globalContext, currentTrackeditProject()).WillByDefault(Return(m_trackEditProject));
        ON_CALL(*m_globalContext, currentProject()).WillByDefault(Return(m_currentProject));
        ON_CALL(*m_currentProject, trackeditProject()).WillByDefault(Return(m_trackEditProject));

        initTestProject();
    }

protected:
    MidiTrack* createMidiTrack()
    {
        return ::MidiTrack::Create(Au3TrackList::Get(projectRef()));
    }

    Note makeNote(double start, double duration, int pitch, int velocity = 100)
    {
        Note n;
        n.pitch = pitch;
        n.startTime = start;
        n.duration = duration;
        n.velocity = velocity;
        return n;
    }

    std::shared_ptr<Au3NotesInteraction> m_notesInteraction;
    std::shared_ptr<SelectionControllerMock> m_selectionController;
    std::shared_ptr<TrackNavigationControllerMock> m_trackNavigationController;
};

TEST_F(Au3NotesInteractionTests, AddNotesAssignsUniqueIdsClampsAndNotifies)
{
    MidiTrack* track = createMidiTrack();
    ASSERT_NE(track, nullptr);

    Notes input { makeNote(0.0, 0.5, 60, 100), makeNote(1.0, 0.25, 62, 90), makeNote(-2.0, 0.0001, 500, 0) };

    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteAdded(_)).Times(3);

    const auto result = m_notesInteraction->addNotes(track->GetId(), input);
    ASSERT_TRUE(result.ret.success());
    ASSERT_EQ(result.val.size(), 3u);

    EXPECT_EQ(result.val[0].trackId, track->GetId());
    EXPECT_NE(result.val[0].itemId, result.val[1].itemId);
    EXPECT_NE(result.val[1].itemId, result.val[2].itemId);
    EXPECT_NE(result.val[0].itemId, result.val[2].itemId);
    EXPECT_EQ(track->GetNotes().size(), 3u);

    int64_t lastId = result.val[2].itemId;
    const MidiNote* last = track->FindNote(lastId);
    ASSERT_NE(last, nullptr);
    EXPECT_EQ(last->pitch, MIDI_PITCH_MAX);
    EXPECT_EQ(last->velocity, MIDI_VELOCITY_MIN);
    EXPECT_DOUBLE_EQ(last->startTime, 0.0);
    EXPECT_DOUBLE_EQ(last->duration, MIN_NOTE_DURATION);
}

TEST_F(Au3NotesInteractionTests, AddNotesOnMissingTrackFailsWithoutNotifications)
{
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteAdded(_)).Times(0);

    const auto result = m_notesInteraction->addNotes(999999, { makeNote(0.0, 0.5, 60) });
    EXPECT_FALSE(result.ret.success());
    EXPECT_EQ(result.ret.code(), static_cast<int>(Err::TrackNotFound));
}

TEST_F(Au3NotesInteractionTests, SetNotesUpdatesMatchingNotesOnly)
{
    MidiTrack* track = createMidiTrack();
    const auto added = m_notesInteraction->addNotes(track->GetId(), { makeNote(0.0, 0.5, 60), makeNote(1.0, 0.5, 64) });
    ASSERT_TRUE(added.ret.success());
    ASSERT_EQ(added.val.size(), 2u);

    std::vector<Note> notified;
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteChanged(_))
    .WillRepeatedly([&notified](const Note& n) { notified.push_back(n); });

    Note updated;
    updated.key = added.val[0];
    updated.pitch = 72;
    updated.velocity = 115;
    updated.startTime = 2.5;
    updated.duration = 0.75;

    Note untouched = makeNote(1.0, 0.5, 64);
    untouched.key = added.val[1];

    EXPECT_TRUE(m_notesInteraction->setNotes({ updated, untouched }));

    ASSERT_EQ(notified.size(), 2u);
    EXPECT_EQ(track->GetNotes().size(), 2u);
    const MidiNote* stored0 = track->FindNote(added.val[0].itemId);
    ASSERT_NE(stored0, nullptr);
    EXPECT_EQ(stored0->pitch, 72);
    EXPECT_EQ(stored0->velocity, 115);
    EXPECT_DOUBLE_EQ(stored0->startTime, 2.5);
    EXPECT_DOUBLE_EQ(stored0->duration, 0.75);

    Note missing = updated;
    missing.key.itemId = 999999;
    EXPECT_FALSE(m_notesInteraction->setNotes({ missing }));
    EXPECT_EQ(notified.size(), 2u);
}

TEST_F(Au3NotesInteractionTests, RemoveNotesRemovesMatchingAndNotifiesRemovedData)
{
    MidiTrack* track = createMidiTrack();
    const auto added = m_notesInteraction->addNotes(track->GetId(),
                                                    { makeNote(0.0, 0.5, 60), makeNote(1.0, 0.5, 64), makeNote(2.0, 0.5, 67) });
    ASSERT_TRUE(added.ret.success());
    ASSERT_EQ(track->GetNotes().size(), 3u);

    std::vector<int64_t> removedIds;
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteRemoved(_))
    .WillRepeatedly([&removedIds](const Note& n) { removedIds.push_back(n.key.itemId); });

    const NoteKeyList toRemove { added.val[0], added.val[2], NoteKey { track->GetId(), 987654 } };
    EXPECT_TRUE(m_notesInteraction->removeNotes(toRemove));
    EXPECT_EQ(track->GetNotes().size(), 1u);
    ASSERT_EQ(removedIds.size(), 2u);
    EXPECT_NE(std::find(removedIds.begin(), removedIds.end(), added.val[0].itemId), removedIds.end());
    EXPECT_NE(std::find(removedIds.begin(), removedIds.end(), added.val[2].itemId), removedIds.end());
}

TEST_F(Au3NotesInteractionTests, TrackAndNoteEditsUndoRedoEndToEnd)
{
    struct Listener : muse::async::Asyncable
    {
        int added = 0;
        int removed = 0;
        int changed = 0;
    } listener;

    auto ctx = std::make_shared<muse::modularity::Context>(3001);
    auto* ioc = muse::modularity::ioc(ctx);
    ioc->registerExport<context::IGlobalContext>("utests", m_globalContext);
    ioc->registerExport<ISelectionController>("utests", m_selectionController);
    ioc->registerExport<ITrackNavigationController>("utests", m_trackNavigationController);

    auto realPrj = std::make_shared<Au3TrackeditProject>(ctx, m_au3ProjectAccessor);
    ON_CALL(*m_globalContext, currentTrackeditProject()).WillByDefault(Return(realPrj));
    ON_CALL(*m_currentProject, trackeditProject()).WillByDefault(Return(realPrj));

    auto realHistory = std::make_shared<Au3ProjectHistory>(ctx);
    ioc->registerExport<IProjectHistory>("utests", realHistory);
    realHistory->init();

    auto notesInteraction = std::make_shared<Au3NotesInteraction>(ctx);
    ioc->registerExport<INotesInteraction>("utests", notesInteraction);
    ioc->registerExport<ITracksInteraction>("utests", std::make_shared<Au3TracksInteraction>(ctx));

    auto undoManager = std::make_unique<UndoManager>(ctx);
    TrackeditOperationController controller(ctx, std::make_unique<UndoManager>(ctx));

    const size_t initialTrackCount = realPrj->trackList().size();

    // 1. Create MIDI track and undo/redo its creation
    const auto newTrackRet = controller.newMidiTrack(muse::String::fromUtf8("Test MIDI"));
    ASSERT_TRUE(newTrackRet.ret.success());
    const TrackId trackId = newTrackRet.val;
    EXPECT_EQ(realPrj->trackList().size(), initialTrackCount + 1);
    ASSERT_TRUE(realPrj->track(trackId).has_value());
    EXPECT_EQ(realPrj->track(trackId)->type, TrackType::Midi);

    ASSERT_TRUE(undoManager->undo());
    EXPECT_EQ(realPrj->trackList().size(), initialTrackCount);
    EXPECT_FALSE(realPrj->track(trackId).has_value());

    ASSERT_TRUE(undoManager->redo());
    ASSERT_TRUE(realPrj->track(trackId).has_value());
    EXPECT_EQ(realPrj->track(trackId)->type, TrackType::Midi);

    // 2. Add notes, verify undo removes them with per-note notifications, and redo restores with same IDs
    const auto addRet = controller.addNotes(trackId, { makeNote(0.5, 0.25, 60, 100), makeNote(1.0, 0.5, 64, 80) });
    ASSERT_TRUE(addRet.ret.success());
    ASSERT_EQ(addRet.val.size(), 2u);
    ASSERT_EQ(realPrj->noteList(trackId).size(), 2u);

    auto noteList = realPrj->noteList(trackId);
    noteList.onItemAdded(&listener, [&listener](const Note&) { ++listener.added; });
    noteList.onItemRemoved(&listener, [&listener](const Note&) { ++listener.removed; });
    noteList.onItemChanged(&listener, [&listener](const Note&) { ++listener.changed; });

    ASSERT_TRUE(undoManager->undo());
    EXPECT_EQ(realPrj->noteList(trackId).size(), 0u);
    EXPECT_EQ(listener.removed, 2);

    ASSERT_TRUE(undoManager->redo());
    EXPECT_EQ(realPrj->noteList(trackId).size(), 2u);
    EXPECT_EQ(listener.added, 2);
    const NoteKey key0 = addRet.val[0];
    EXPECT_TRUE(realPrj->note(key0).isValid());
    EXPECT_EQ(realPrj->note(key0).pitch, 60);

    // 3. Edit note fields and undo/redo
    Note modified = realPrj->note(key0);
    modified.pitch = 71;
    modified.velocity = 55;
    modified.startTime = 2.0;
    modified.duration = 1.25;
    EXPECT_TRUE(controller.setNotes({ modified }, false));
    EXPECT_EQ(realPrj->note(key0).pitch, 71);

    ASSERT_TRUE(undoManager->undo());
    EXPECT_EQ(realPrj->note(key0).pitch, 60);
    EXPECT_DOUBLE_EQ(realPrj->note(key0).startTime, 0.5);
    EXPECT_GE(listener.changed, 2);

    ASSERT_TRUE(undoManager->redo());
    EXPECT_EQ(realPrj->note(key0).pitch, 71);
    EXPECT_EQ(realPrj->note(key0).velocity, 55);
    EXPECT_DOUBLE_EQ(realPrj->note(key0).duration, 1.25);

    // 4. Remove note and undo restores exact note identity
    ASSERT_TRUE(controller.removeNotes({ key0 }));
    EXPECT_EQ(realPrj->noteList(trackId).size(), 1u);

    ASSERT_TRUE(undoManager->undo());
    ASSERT_EQ(realPrj->noteList(trackId).size(), 2u);
    EXPECT_EQ(realPrj->note(key0).pitch, 71);

    // Release references held by mocks before locals destruct at end of scope
    ON_CALL(*m_globalContext, currentTrackeditProject()).WillByDefault(Return(trackedit::ITrackeditProjectPtr {}));
    ON_CALL(*m_currentProject, trackeditProject()).WillByDefault(Return(trackedit::ITrackeditProjectPtr {}));
    realPrj.reset();
}

TEST_F(Au3NotesInteractionTests, SetTrackInstrumentNotifiesAndRejectsNonMidi)
{
    MidiTrack* track = createMidiTrack();
    ASSERT_NE(track, nullptr);

    EXPECT_CALL(*m_trackEditProject, notifyAboutTrackChanged(_)).Times(2);

    auto ctx = std::make_shared<muse::modularity::Context>(3003);
    muse::modularity::ioc(ctx)->registerExport<context::IGlobalContext>("utests", m_globalContext);
    Au3TracksInteraction scopedTracks(ctx);

    EXPECT_TRUE(scopedTracks.setTrackInstrument(track->GetId(), muse::String::fromStdString("proc:5")));
    EXPECT_EQ(track->GetInstrumentRef(), "proc:5");

    EXPECT_TRUE(scopedTracks.setTrackInstrument(track->GetId(), muse::String::fromStdString("proc:6")));
    EXPECT_EQ(track->GetInstrumentRef(), "proc:6");

    EXPECT_FALSE(scopedTracks.setTrackInstrument(999999, muse::String::fromStdString("proc:2")));
}

TEST_F(Au3NotesInteractionTests, ImportAndExportMidiFileThroughTracksInteraction)
{
    QTemporaryDir dir;
    ASSERT_TRUE(dir.isValid());
    const std::string midiPath = (dir.path() + "/import_export_test.mid").toStdString();

    auto ctx = std::make_shared<muse::modularity::Context>(3002);
    auto* ioc = muse::modularity::ioc(ctx);
    ioc->registerExport<context::IGlobalContext>("utests", m_globalContext);
    ioc->registerExport<ISelectionController>("utests", m_selectionController);
    ioc->registerExport<ITrackNavigationController>("utests", m_trackNavigationController);

    Au3TracksInteraction tracksInteraction(ctx);

    const auto newTrack = tracksInteraction.newMidiTrack(muse::String::fromUtf8("Export Me"));
    ASSERT_TRUE(newTrack.ret.success());

    MidiTrack* track = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(newTrack.val));
    ASSERT_NE(track, nullptr);
    MidiNote n1;
    n1.pitch = 60; n1.startTime = 0.0; n1.duration = 0.5; n1.velocity = 100;
    MidiNote n2;
    n2.pitch = 67; n2.startTime = 0.5; n2.duration = 0.5; n2.velocity = 90;
    track->AddNote(n1);
    track->AddNote(n2);

    // newMidiTrack() above already notified once before this expectation was set;
    // only importMidiTrack() should notify once from here on.
    EXPECT_CALL(*m_trackEditProject, notifyAboutTrackAdded(_)).Times(1);
    ASSERT_TRUE(tracksInteraction.exportMidiTrack(track->GetId(), midiPath).success());

    const auto imported = tracksInteraction.importMidiTrack(midiPath);
    ASSERT_TRUE(imported.ret.success());
    ASSERT_NE(imported.val, track->GetId());

    const MidiTrack* importedTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(imported.val));
    ASSERT_NE(importedTrack, nullptr);
    ASSERT_EQ(importedTrack->GetNotes().size(), 2u);

    auto importedNotes = importedTrack->GetNotes();
    std::sort(importedNotes.begin(), importedNotes.end(), [](const MidiNote& a, const MidiNote& b) { return a.startTime < b.startTime; });
    EXPECT_EQ(importedNotes[0].pitch, 60);
    EXPECT_EQ(importedNotes[1].pitch, 67);
    EXPECT_NEAR(importedNotes[0].startTime, 0.0, 1e-6);
    EXPECT_NEAR(importedNotes[1].startTime, 0.5, 1e-6);
    EXPECT_NEAR(importedNotes[0].duration, 0.5, 1e-6);
    EXPECT_NEAR(importedNotes[1].duration, 0.5, 1e-6);

    // Missing file fails cleanly without creating a track
    EXPECT_FALSE(tracksInteraction.importMidiTrack((dir.path() + "/missing.mid").toStdString()).ret.success());
}

TEST_F(Au3NotesInteractionTests, MidiClipsCopyCutPasteMoveAndRemoveThroughInteractions)
{
    MidiTrack* track = createMidiTrack();
    ASSERT_NE(track, nullptr);

    auto mkNote = [](double start, int pitch) {
        MidiNote n;
        n.pitch = pitch;
        n.startTime = start;
        n.duration = 0.25;
        n.velocity = 100;
        return n;
    };
    track->CreateRegion(0.0, 0.6);
    track->CreateRegion(5.0, 0.6);
    track->AddNotes({ mkNote(0.0, 60), mkNote(0.25, 64), mkNote(5.0, 72) });
    track->EnsureClipSpans();

    const auto spans = track->GetClipSpans();
    ASSERT_EQ(spans.size(), 2u);

    auto ctx = std::make_shared<muse::modularity::Context>(3004);
    auto* ioc = muse::modularity::ioc(ctx);
    ioc->registerExport<context::IGlobalContext>("utests", m_globalContext);
    ioc->registerExport<ISelectionController>("utests", m_selectionController);
    ioc->registerExport<ITrackNavigationController>("utests", m_trackNavigationController);

    Au3ClipsInteraction clipsInt(ctx);
    const TrackId tid = static_cast<TrackId>(track->GetId());


    // Move first clip +2 seconds in time via moveClips (keeps key, shifts notes)
    const ClipKey key0 { tid, spans[0].id };
    const auto moveRet = clipsInt.moveClips({ key0 }, secs_t(2.0), 0);
    ASSERT_TRUE(moveRet.ret.success());
    EXPECT_NEAR(clipsInt.clipStartTime(key0), spans[0].startTime + 2.0, 1e-6);

    // Copy first clip via copyClip -> paste via Au3TracksInteraction::paste on same track
    const ITrackDataPtr copiedData = clipsInt.copyClip(key0);
    ASSERT_NE(copiedData, nullptr);

    ON_CALL(*m_selectionController, selectedTracks()).WillByDefault(Return(TrackIdList { tid }));

    Au3TracksInteraction tracksInt(ctx);
    bool projectModified = false;
    std::vector<ITrackDataPtr> pasteList { copiedData };
    const auto pasteRet = tracksInt.paste(pasteList, 12.0, false, false, false, projectModified);
    ASSERT_TRUE(pasteRet.success());

    // Original 3 notes + 2 pasted notes = 5 notes on track
    EXPECT_EQ(track->GetNotes().size(), 5u);
    bool foundPastedNoteAt12 = false;
    for (const auto& n : track->GetNotes()) {
        if (std::abs(n.startTime - 12.0) < 0.05) {
            foundPastedNoteAt12 = true;
        }
    }
    EXPECT_TRUE(foundPastedNoteAt12);

    // Remove original moved clip -> its 2 notes removed with noteRemoved notifications, others remain
    EXPECT_CALL(*m_trackEditProject, notifyAboutNoteRemoved(_)).Times(2);
    const auto removedSpan = clipsInt.removeClip(key0);
    ASSERT_TRUE(removedSpan.has_value());
    EXPECT_EQ(track->GetNotes().size(), 3u);
}

}
