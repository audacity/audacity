/*
 * Audacity: A Digital Audio Editor
 */
#include <algorithm>
#include <cfloat>
#include <map>
#include <regex>

#include <gtest/gtest.h>
#include <gmock/gmock.h>
#include <sqlite3.h>

#include "../internal/au3/au3record.h"

#include "global/defer.h"
#include "interactive/tests/mocks/interactivemock.h"
#include "rcommand/tests/mocks/commanddispatchermock.h"
#include "testing/testcontext.h"
#include "context/tests/mocks/globalcontextmock.h"
#include "context/tests/mocks/playbackstatemock.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "project/tests/testtools.h"
#include "trackedit/tests/mocks/projecthistorymock.h"
#include "trackedit/tests/mocks/selectioncontrollermock.h"
#include "trackedit/tests/mocks/trackeditprojectmock.h"
#include "trackedit/tests/mocks/tracknavigationcontrollermock.h"

#include "au3audio/tests/mocks/audioenginemock.h"
#include "playback/tests/mocks/playbackconfigurationmock.h"
#include "audio/tests/mocks/audiodrivercontrollermock.h"
#include "mocks/recordconfigurationmock.h"

#include "au3wrap/internal/au3project.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/au3types.h"

#include "playback/playbackcommands.h"

#include "au3-mixer/AudioIOSequences.h"
#include "au3-project-file-io/DBConnection.h"
#include "au3-project-file-io/ProjectFileIO.h"
#include "au3-project-history/UndoManager.h"
#include "au3-track/PendingTracks.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-wave-track/WaveClip.h"
#include "au3-xml/XMLWriter.h"
#include "au3-clip-processing/ClipFades.h"

using ::testing::_;
using ::testing::DoAll;
using ::testing::DoubleNear;
using ::testing::ElementsAre;
using ::testing::InSequence;
using ::testing::Invoke;
using ::testing::NiceMock;
using ::testing::Pair;
using ::testing::Return;
using ::testing::SaveArg;
using ::testing::Truly;
using ::testing::UnorderedElementsAre;

using namespace au::au3;

namespace au::record {
constexpr static double TEST_SAMPLE_RATE = 44100.0;

class Au3RecordTests : public ::testing::Test
{
public:
    void SetUp() override
    {
        m_record = std::make_shared<Au3Record>(muse::modularity::globalCtx());

        m_globalContext = std::make_shared<NiceMock<context::GlobalContextMock> >();
        m_commandDispatcher = std::make_shared<NiceMock<muse::rcommand::CommandDispatcherMock> >();
        ON_CALL(*m_commandDispatcher, dispatch(_, _))
        .WillByDefault([](const muse::rcommand::Request& request, bool) {
            return muse::async::make_promise<muse::rcommand::Response>([request](auto resolve) {
                return resolve(muse::rcommand::make_response(request, muse::make_ok()));
            });
        });
        m_selectionController = std::make_shared<NiceMock<trackedit::SelectionControllerMock> >();
        m_trackNavigationController = std::make_shared<NiceMock<trackedit::TrackNavigationControllerMock> >();
        ON_CALL(*m_trackNavigationController, focusedTrack())
        .WillByDefault(Return(trackedit::INVALID_TRACK));
        m_playbackState = std::make_shared<NiceMock<context::PlaybackStateMock> >();
        m_audioEngine = std::make_shared<NiceMock<audio::AudioEngineMock> >();
        m_recordConfiguration = std::make_shared<NiceMock<RecordConfigurationMock> >();
        m_audioDriverController = std::make_shared<NiceMock<audio::AudioDriverControllerMock> >();
        m_playbackConfiguration = std::make_shared<NiceMock<playback::PlaybackConfigurationMock> >();
        m_trackeditProject = std::make_shared<NiceMock<trackedit::TrackeditProjectMock> >();
        m_currentProject = std::make_shared<NiceMock<project::AudacityProjectMock> >();

        m_projectHistory = std::make_shared<NiceMock<trackedit::ProjectHistoryMock> >();
        m_record->globalContext.set(m_globalContext);
        m_record->projectHistory.set(m_projectHistory);
        m_record->commandDispatcher.set(m_commandDispatcher);
        m_record->selectionController.set(m_selectionController);
        m_record->trackNavigationController.set(m_trackNavigationController);
        m_record->audioEngine.set(m_audioEngine);
        m_record->recordConfiguration.set(m_recordConfiguration);
        m_record->audioDriverController.set(m_audioDriverController);
        m_record->playbackConfiguration.set(m_playbackConfiguration);

        ON_CALL(*m_globalContext, currentProject())
        .WillByDefault(Return(m_currentProject));
        ON_CALL(*m_globalContext, playbackState())
        .WillByDefault(Return(m_playbackState));
        ON_CALL(*m_globalContext, currentTrackeditProject())
        .WillByDefault(Return(m_trackeditProject));

        ON_CALL(*m_audioEngine, isBusy())
        .WillByDefault(Invoke([this]() { return m_engineBusy; }));
        ON_CALL(*m_audioEngine, isCapturing())
        .WillByDefault(Return(false));
        ON_CALL(*m_audioEngine, stopTransport())
        .WillByDefault(Invoke([this]() { m_engineBusy = false; }));
        ON_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
        .WillByDefault(Return(1));

        ON_CALL(*m_audioDriverController, inputDevices())
        .WillByDefault(Return(std::vector<std::string> { "Test Input Device" }));
        ON_CALL(*m_audioDriverController, inputChannelsAvailable())
        .WillByDefault(Return(2));

        audio::AudioConfiguration audioConfiguration;
        audioConfiguration.inputChannels = 2;
        ON_CALL(*m_audioDriverController, configuration())
        .WillByDefault(Return(audioConfiguration));

        ON_CALL(*m_recordConfiguration, leadInTimeDuration())
        .WillByDefault(Return(2.0));
        ON_CALL(*m_recordConfiguration, crossfadeDuration())
        .WillByDefault(Return(0.0));
        ON_CALL(*m_recordConfiguration, isOverdubOn())
        .WillByDefault(Return(true));

        ON_CALL(*m_playbackConfiguration, playbackMeterType())
        .WillByDefault(Return(playback::PlaybackMeterType::MeterType::DbLog));
        ON_CALL(*m_playbackConfiguration, playbackMeterDbRange())
        .WillByDefault(Return(playback::PlaybackMeterDbRange::DbRange::Range60));

        initTestProject();
    }

    void TearDown() override
    {
        // Guard against a fatal failure during setup leaving the project
        // uninitialized; projectRef() would otherwise dereference a null pointer
        if (m_au3ProjectAccessor && m_au3ProjectAccessor->au3ProjectPtr()) {
            PendingTracks::Get(projectRef()).ClearPendingTracks();
            Au3TrackList::Get(projectRef()).Clear();

            m_au3ProjectAccessor->clearSavedState();
            m_au3ProjectAccessor->close();
        }

        testtools::removeProjectIfExists(m_workingProjectPath);
    }

    void initTestProject()
    {
        m_au3ProjectAccessor = std::make_shared<Au3ProjectAccessor>(muse::modularity::globalCtx());

        // Load a working copy of the empty-project fixture shared with the trackedit tests
        const std::string source = std::string(record_tests_DATA_ROOT) + "/../../trackedit/tests/data/empty.aup4";
        m_workingProjectPath = std::string(record_tests_DATA_ROOT) + "/empty_working.aup4";
        testtools::removeProjectIfExists(m_workingProjectPath);
        ASSERT_TRUE(testtools::copyFile(source, m_workingProjectPath));

        constexpr auto discardAutosave = false;
        muse::Ret ret = m_au3ProjectAccessor->load(muse::io::path_t(m_workingProjectPath), discardAutosave);
        ASSERT_TRUE(ret);

        ON_CALL(*m_currentProject, au3ProjectPtr())
        .WillByDefault(Return(m_au3ProjectAccessor->au3ProjectPtr()));
    }

    Au3Project& projectRef() const
    {
        return *reinterpret_cast<Au3Project*>(m_au3ProjectAccessor->au3ProjectPtr());
    }

    //! Sets the mock that receives the message of a failed autosave
    std::shared_ptr<NiceMock<muse::InteractiveMock> > expectAutoSaveError()
    {
        auto interactive = std::make_shared<NiceMock<muse::InteractiveMock> >();
        m_record->interactive.set(interactive);
        EXPECT_CALL(*interactive, error(_, _, _, _, _, _))
        .WillOnce(Return(muse::async::make_promise<muse::IInteractive::Result>(
                             [](const auto& resolve) { return resolve(muse::IInteractive::Result {}); },
                             muse::async::PromiseType::AsyncByBody)));
        return interactive;
    }

    void initRecordingCallbacks()
    {
        m_record->init();
    }

    void commitRecording()
    {
        m_record->commitRecording();
    }

    Au3WaveTrack* addMonoTrack(bool selected)
    {
        return addTrack(1, selected);
    }

    Au3WaveTrack* addTrack(size_t channels, bool selected)
    {
        auto& trackFactory = Au3WaveTrackFactory::Get(projectRef());
        auto track = trackFactory.Create(channels, sampleFormat::floatSample, TEST_SAMPLE_RATE);
        Au3TrackList::Get(projectRef()).Add(track, ::TrackList::DoAssignId::Yes,
                                            ::TrackList::EventPublicationSynchrony::Synchronous);
        track->SetSelected(selected);
        return track.get();
    }

    Au3WaveTrack* addSelectedMonoTrack()
    {
        return addMonoTrack(true);
    }

    static bool plays(const TransportSequences& sequences, const Au3WaveTrack* track)
    {
        return std::any_of(sequences.playbackSequences.begin(), sequences.playbackSequences.end(), [track](const auto& sequence) {
            return sequence->FindChannelGroup() == track;
        });
    }

    void focusTrack(const Au3WaveTrack* track)
    {
        ON_CALL(*m_trackNavigationController, focusedTrack())
        .WillByDefault(Return(trackedit::TrackId(track->GetId())));
    }

    void setInputChannels(int channels)
    {
        audio::AudioConfiguration audioConfiguration;
        audioConfiguration.inputChannels = channels;
        ON_CALL(*m_audioDriverController, configuration())
        .WillByDefault(Return(audioConfiguration));
        ON_CALL(*m_audioDriverController, inputChannelsAvailable())
        .WillByDefault(Return(channels));
    }

    std::vector<trackedit::TrackId> recordedTrackIds() const
    {
        std::vector<trackedit::TrackId> ids;
        for (const auto& key : m_record->recordingClipKeys()) {
            ids.push_back(key.trackId);
        }
        return ids;
    }

    std::vector<size_t> recordedTrackChannels() const
    {
        std::vector<size_t> channels;
        for (const auto& id : recordedTrackIds()) {
            const Au3WaveTrack* track = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(id));
            channels.push_back(track ? track->NChannels() : 0);
        }
        return channels;
    }

    static trackedit::TrackId idOf(const Au3WaveTrack* track)
    {
        return trackedit::TrackId(track->GetId());
    }

    std::shared_ptr<Au3Record> m_record;

    std::shared_ptr<context::GlobalContextMock> m_globalContext;
    std::shared_ptr<muse::rcommand::CommandDispatcherMock> m_commandDispatcher;
    std::shared_ptr<trackedit::SelectionControllerMock> m_selectionController;
    std::shared_ptr<trackedit::TrackNavigationControllerMock> m_trackNavigationController;
    std::shared_ptr<context::PlaybackStateMock> m_playbackState;
    std::shared_ptr<audio::AudioEngineMock> m_audioEngine;
    std::shared_ptr<RecordConfigurationMock> m_recordConfiguration;
    std::shared_ptr<audio::AudioDriverControllerMock> m_audioDriverController;
    std::shared_ptr<playback::PlaybackConfigurationMock> m_playbackConfiguration;
    std::shared_ptr<trackedit::ProjectHistoryMock> m_projectHistory;
    std::shared_ptr<trackedit::TrackeditProjectMock> m_trackeditProject;
    std::shared_ptr<project::AudacityProjectMock> m_currentProject;

    std::shared_ptr<Au3ProjectAccessor> m_au3ProjectAccessor;
    std::string m_workingProjectPath;

    bool m_engineBusy = false;
};

TEST_F(Au3RecordTests, LeadInRecordingStartsAtPlayheadPosition)
{
    //! [GIVEN] A selected track, the playhead at 8s and a stale selection start at 5s
    //! (e.g. left behind by a previous recording)
    addSelectedMonoTrack();
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(8.0)));
    ON_CALL(*m_selectionController, selectionStartTime())
    .WillByDefault(Return(trackedit::secs_t(5.0)));

    double startedAt = -1.0;
    audio::IAudioEngine::StartTransportOptions transportOptions;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<1>(&startedAt), SaveArg<5>(&transportOptions), Return(1)));

    //! [THEN] The playhead is repositioned to the start of the lead-in (8s - 2s pre-roll)
    EXPECT_CALL(*m_commandDispatcher,
                dispatch(Truly([](const muse::rcommand::Request& request) {
        return request.command == playback::PLAYBACK_SEEK_COMMAND
               && request.params.at(playback::PLAYBACK_SEEK_TIME_PARAM).toDouble() == 6.0;
    }), _));

    //! [WHEN] Lead-in recording is initiated
    muse::Ret ret = m_record->leadInRecording();
    EXPECT_TRUE(ret);

    //! [THEN] The stream starts recording at the playhead position, not at the
    //! stale selection start
    EXPECT_DOUBLE_EQ(startedAt, 8.0);
    EXPECT_DOUBLE_EQ(transportOptions.leadInTime, 2.0);
}

TEST_F(Au3RecordTests, LeadInRecordingAtZeroPlayheadFails)
{
    //! [GIVEN] A selected track and the playhead at 0s — there is nothing to pre-roll
    addSelectedMonoTrack();
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(0.0)));

    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .Times(0);

    //! [WHEN] Lead-in recording is initiated
    muse::Ret ret = m_record->leadInRecording();

    //! [THEN] It fails and no stream is started
    EXPECT_FALSE(ret);
}

TEST_F(Au3RecordTests, RecordingToNewTrackUsesConfiguredTrackName)
{
    //! [GIVEN] No recordable track exists and a custom recording track name
    //! with the track number suffix is configured
    RecordingTrackNameOptions nameOptions;
    nameOptions.useCustomName = true;
    nameOptions.customName = "MyTake";
    nameOptions.addTrackNumber = true;
    ON_CALL(*m_recordConfiguration, recordingTrackNameOptions())
    .WillByDefault(Return(nameOptions));

    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(Return(1));

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] Recording goes to a new track named after the configured scheme
    const auto tracks = Au3TrackList::Get(projectRef()).Any<Au3WaveTrack>();
    ASSERT_EQ(tracks.size(), 1u);
    EXPECT_EQ((*tracks.begin())->NChannels(), 2u);
    EXPECT_EQ((*tracks.begin())->GetName(), wxString("MyTake_1"));
}

TEST_F(Au3RecordTests, FailedAutosaveStopsRecordingAndKeepsPreviousAutosave)
{
    const auto ctx = testutils::makeTestContext();
    m_record->setContext(ctx);
    muse::modularity::ioc(ctx)->registerExport<context::IGlobalContext>("record_tests", m_globalContext);
    DEFER {
        m_record.reset();
        muse::modularity::removeIoC(ctx);
    };

    //! [GIVEN] A recording, and a project database that refuses the next autosave
    muse::async::Notification newBlocks;
    ON_CALL(*m_audioEngine, recordingNewBlocks()).WillByDefault(Return(newBlocks));
    ON_CALL(*m_audioEngine, canStopTransport(::testing::Ref(projectRef()))).WillByDefault(Return(true));
    const auto interactive = expectAutoSaveError();
    initRecordingCallbacks();

    auto& fileIO = ProjectFileIO::Get(projectRef());
    ASSERT_TRUE(fileIO.AutoSave());
    std::vector<uint8_t> dict, previous, current;
    ASSERT_TRUE(fileIO.ReadDoc("autosave", dict, previous));
    ASSERT_TRUE(m_record->start());
    ASSERT_FALSE(m_record->recordingClipKeys().empty());
    auto db = fileIO.GetConnection().DB();
    ASSERT_EQ(sqlite3_exec(db, "CREATE TEMP TRIGGER fail_autosave BEFORE INSERT ON autosave"
                               " BEGIN SELECT RAISE(ABORT, 'Autosave failed'); END;", nullptr, nullptr, nullptr), SQLITE_OK);

    //! [THEN] The recording stops, and the undo entry is added without a second autosave
    EXPECT_CALL(*m_currentProject, autoSave()).WillOnce([this]() -> muse::Ret { return m_au3ProjectAccessor->autoSave(); });
    EXPECT_CALL(*m_audioEngine, stopTransport());
    EXPECT_CALL(*m_projectHistory, pushHistoryState(_, _, trackedit::UndoPushType::NOAUTOSAVE));

    //! [WHEN] The engine reports new blocks, and then the recording is committed
    newBlocks.notify();
    commitRecording();

    //! [THEN] The previous autosave is unchanged
    ASSERT_TRUE(fileIO.ReadDoc("autosave", dict, current));
    EXPECT_EQ(current, previous);
}

TEST_F(Au3RecordTests, FailedFinalAutosaveKeepsTheUndoEntry)
{
    //! [GIVEN] The autosave fails for the first time when the recording is committed
    const auto interactive = expectAutoSaveError();
    EXPECT_CALL(*m_currentProject, autoSave()).WillOnce(Return(muse::Ret(false)));

    //! [THEN] The undo entry is still added
    EXPECT_CALL(*m_projectHistory, pushHistoryState(_, _, trackedit::UndoPushType::NOAUTOSAVE));

    //! [WHEN] The recording is committed
    commitRecording();
}

TEST_F(Au3RecordTests, RecordingWithBusyEngineStartsUnpausedAtPlayhead)
{
    //! [GIVEN] A selected track, the playhead at 8s and the engine still holding
    //! a (possibly paused) playback stream
    addSelectedMonoTrack();
    m_engineBusy = true;
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(8.0)));

    double startedAt = -1.0;

    //! [THEN] The old stream is stopped, the engine pause flag (which survives
    //! stream restarts) is cleared, and only then recording starts
    InSequence seq;
    EXPECT_CALL(*m_audioEngine, stopTransport());
    EXPECT_CALL(*m_audioEngine, pauseTransport(false));
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<1>(&startedAt), Return(1)));

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] Recording starts at the playhead position
    EXPECT_DOUBLE_EQ(startedAt, 8.0);
}

TEST_F(Au3RecordTests, SoundActivationLevelIsClampedToTheMeterRange)
{
    //! [GIVEN] Sound activated recording at the default level and a meter showing only down to -36 dB
    addSelectedMonoTrack();
    ON_CALL(*m_recordConfiguration, isSoundActivatedRecordingOn())
    .WillByDefault(Return(true));
    ON_CALL(*m_recordConfiguration, soundActivationLevel())
    .WillByDefault(Return(audio::DEFAULT_SOUND_ACTIVATION_LEVEL_DB));
    ON_CALL(*m_playbackConfiguration, playbackMeterDbRange())
    .WillByDefault(Return(playback::PlaybackMeterDbRange::DbRange::Range36));

    audio::IAudioEngine::StartTransportOptions transportOptions;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<5>(&transportOptions), Return(1)));

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The engine gets the level the meter can show
    EXPECT_TRUE(transportOptions.soundActivatedRecording);
    EXPECT_DOUBLE_EQ(transportOptions.soundActivationLevelDb, -36.0);
}

TEST_F(Au3RecordTests, SoundActivationLevelWithinTheMeterRangeIsKept)
{
    //! [GIVEN] Sound activated recording at the default level and a meter showing down to -60 dB
    addSelectedMonoTrack();
    ON_CALL(*m_recordConfiguration, isSoundActivatedRecordingOn())
    .WillByDefault(Return(true));
    ON_CALL(*m_recordConfiguration, soundActivationLevel())
    .WillByDefault(Return(audio::DEFAULT_SOUND_ACTIVATION_LEVEL_DB));

    audio::IAudioEngine::StartTransportOptions transportOptions;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<5>(&transportOptions), Return(1)));

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The engine gets the configured level
    EXPECT_DOUBLE_EQ(transportOptions.soundActivationLevelDb, audio::DEFAULT_SOUND_ACTIVATION_LEVEL_DB);
}

TEST_F(Au3RecordTests, FailingToStartRecordingWithinAClipLeavesTheClipAsItWas)
{
    //! [GIVEN] A selected track with a clip that has fades, and the playhead within the clip
    constexpr double clipDuration = 2.0;
    constexpr double fadeIn = 1.0;
    constexpr double fadeOut = 0.5;
    constexpr double recordingStart = fadeIn / 2;
    Au3WaveTrack* track = addSelectedMonoTrack();
    const auto clip = track->CreateClip(0.0, "clip");
    const std::vector<float> samples(static_cast<size_t>(clipDuration * TEST_SAMPLE_RATE), 0.0f);
    constSamplePtr buffer = reinterpret_cast<constSamplePtr>(samples.data());
    clip->Append(&buffer, sampleFormat::floatSample, samples.size(), 1, sampleFormat::floatSample);
    clip->Flush();
    track->InsertInterval(clip, true);
    ClipFades::Get(*clip).setFadeIn(fadeIn);
    ClipFades::Get(*clip).setFadeOut(fadeOut);
    ON_CALL(*m_playbackState, playbackPosition()).WillByDefault(Return(muse::secs_t(recordingStart)));

    //! [WHEN] Recording fails to start
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _)).WillOnce(Return(0 /* failure */));
    const muse::Ret ret = m_record->start();
    EXPECT_FALSE(ret);

    //! [THEN] The clip keeps its length and its fades, and is the only one of the track
    EXPECT_EQ(track->NIntervals(), 1u);
    EXPECT_DOUBLE_EQ(clip->GetPlayEndTime(), clipDuration);
    EXPECT_DOUBLE_EQ(ClipFades::Get(*clip).fadeIn(), fadeIn);
    EXPECT_DOUBLE_EQ(ClipFades::Get(*clip).fadeOut(), fadeOut);
}

TEST_F(Au3RecordTests, RecordingWithOverdubPlaysOnlyTheTracksNotRecordedInto)
{
    //! [GIVEN] Overdub is on, a selected track to record into and another track
    Au3WaveTrack* armedTrack = addSelectedMonoTrack();
    Au3WaveTrack* otherTrack = addMonoTrack(false);

    TransportSequences sequences;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<0>(&sequences), Return(1)));

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The other track plays, the one recorded into does not
    EXPECT_TRUE(plays(sequences, otherTrack));
    EXPECT_FALSE(plays(sequences, armedTrack));
}

TEST_F(Au3RecordTests, RecordingWithoutOverdubPlaysNothing)
{
    //! [GIVEN] Overdub is off, a selected track to record into and another track
    ON_CALL(*m_recordConfiguration, isOverdubOn())
    .WillByDefault(Return(false));
    addSelectedMonoTrack();
    addMonoTrack(false);

    TransportSequences sequences;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<0>(&sequences), Return(1)));

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] Nothing plays while recording
    EXPECT_TRUE(sequences.playbackSequences.empty());
}

TEST_F(Au3RecordTests, LeadInRecordingWithOverdubPlaysAllTracksAndTheTrackRecordedIntoUntilRecordingStarts)
{
    //! [GIVEN] Overdub is on, a selected track to record into, another track
    //! and the playhead at 8s
    Au3WaveTrack* armedTrack = addSelectedMonoTrack();
    Au3WaveTrack* otherTrack = addMonoTrack(false);
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(8.0)));

    TransportSequences sequences;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<0>(&sequences), Return(1)));

    //! [WHEN] Lead-in recording is initiated
    muse::Ret ret = m_record->leadInRecording();
    EXPECT_TRUE(ret);

    //! [THEN] Both tracks play, the one recorded into only during the lead-in time
    EXPECT_TRUE(plays(sequences, otherTrack));
    EXPECT_TRUE(plays(sequences, armedTrack));
    ASSERT_EQ(sequences.leadInTimeSequences.size(), 1u);
    EXPECT_EQ(sequences.leadInTimeSequences.front()->FindChannelGroup(), armedTrack);
}

TEST_F(Au3RecordTests, LeadInRecordingWithoutOverdubPlaysTheTrackRecordedIntoUntilRecordingStarts)
{
    //! [GIVEN] Overdub is off, a selected track to record into, another track
    //! and the playhead at 8s
    ON_CALL(*m_recordConfiguration, isOverdubOn())
    .WillByDefault(Return(false));
    Au3WaveTrack* armedTrack = addSelectedMonoTrack();
    Au3WaveTrack* otherTrack = addMonoTrack(false);
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(8.0)));

    TransportSequences sequences;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<0>(&sequences), Return(1)));

    //! [WHEN] Lead-in recording is initiated
    muse::Ret ret = m_record->leadInRecording();
    EXPECT_TRUE(ret);

    //! [THEN] Only the track recorded into plays, and only during the lead-in time
    EXPECT_TRUE(plays(sequences, armedTrack));
    EXPECT_FALSE(plays(sequences, otherTrack));
    ASSERT_EQ(sequences.playbackSequences.size(), 1u);
    ASSERT_EQ(sequences.leadInTimeSequences.size(), 1u);
    EXPECT_EQ(sequences.leadInTimeSequences.front(), sequences.playbackSequences.front());
}

TEST_F(Au3RecordTests, RecordingWithoutSelectedTracksGoesIntoTheFocusedTrack)
{
    //! [GIVEN] Two tracks, none selected, the second one focused
    addTrack(1, false);
    Au3WaveTrack* focused = addTrack(1, false);
    focusTrack(focused);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] It records into the focused track, without adding a track
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { trackedit::TrackId(focused->GetId()) });
    EXPECT_EQ(Au3TrackList::Get(projectRef()).Any<Au3WaveTrack>().size(), 2u);
}

TEST_F(Au3RecordTests, RecordingGoesIntoTheSelectedTrackRatherThanTheFocusedOne)
{
    //! [GIVEN] A selected track and another, focused track
    Au3WaveTrack* selected = addTrack(1, true);
    Au3WaveTrack* focused = addTrack(1, false);
    focusTrack(focused);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] It records into the selected track
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { trackedit::TrackId(selected->GetId()) });
}

TEST_F(Au3RecordTests, RecordingWithoutSelectedOrFocusedTrackGoesIntoANewTrack)
{
    //! [GIVEN] A track that is neither selected nor focused
    Au3WaveTrack* existing = addTrack(1, false);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] It records into a new track
    const auto recorded = recordedTrackIds();
    ASSERT_EQ(recorded.size(), 1u);
    EXPECT_NE(recorded.front(), trackedit::TrackId(existing->GetId()));
    EXPECT_EQ(Au3TrackList::Get(projectRef()).Any<Au3WaveTrack>().size(), 2u);
}

TEST_F(Au3RecordTests, RecordingWithMoreInputChannelsThanTheFocusedTrackGoesIntoIt)
{
    //! [GIVEN] Four input channels and a focused stereo track, no track selected
    setInputChannels(4);
    Au3WaveTrack* focused = addTrack(2, false);
    focusTrack(focused);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] It records the first input channels into the focused track
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { trackedit::TrackId(focused->GetId()) });
}

TEST_F(Au3RecordTests, StereoInputIntoTheFocusedMonoTrackRecordsIntoIt)
{
    //! [GIVEN] A stereo input and a focused mono track, no track selected
    setInputChannels(2);
    Au3WaveTrack* focused = addTrack(1, false);
    focusTrack(focused);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The focused track records, without adding a track
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { idOf(focused) });
    EXPECT_EQ(Au3TrackList::Get(projectRef()).Any<Au3WaveTrack>().size(), 1u);
}

TEST_F(Au3RecordTests, LeadInRecordingWithoutSelectedTracksGoesIntoTheFocusedTrack)
{
    //! [GIVEN] Two tracks, none selected, the second one focused, and the playhead at 8s
    addTrack(1, false);
    Au3WaveTrack* focused = addTrack(1, false);
    focusTrack(focused);
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(8.0)));

    TransportSequences sequences;
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _))
    .WillOnce(DoAll(SaveArg<0>(&sequences), Return(1)));

    //! [WHEN] Lead-in recording is initiated
    muse::Ret ret = m_record->leadInRecording();
    EXPECT_TRUE(ret);

    //! [THEN] It records into the focused track
    ASSERT_EQ(sequences.captureSequences.size(), 1u);
    EXPECT_EQ(sequences.captureSequences.front()->GetRecordableSequenceId(), idOf(focused));
}

TEST_F(Au3RecordTests, LeadInRecordingReportsTheFocusedTrackAsRecordedInto)
{
    //! [GIVEN] Two tracks, none selected, the second one focused, and the playhead at 8s
    addTrack(1, false);
    Au3WaveTrack* focused = addTrack(1, false);
    focusTrack(focused);
    ON_CALL(*m_playbackState, playbackPosition())
    .WillByDefault(Return(muse::secs_t(8.0)));

    //! [WHEN] Lead-in recording is initiated
    muse::Ret ret = m_record->leadInRecording();
    EXPECT_TRUE(ret);

    //! [THEN] The focused track is reported as recorded into
    EXPECT_EQ(m_record->recordingTrackIds(), std::vector<trackedit::TrackId> { idOf(focused) });
}

TEST_F(Au3RecordTests, RecordingIntoANewTrackReportsItAsRecordedInto)
{
    //! [GIVEN] A track that is neither selected nor focused
    Au3WaveTrack* existing = addTrack(1, false);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The new track is reported as recorded into
    const auto reported = m_record->recordingTrackIds();
    ASSERT_EQ(reported.size(), 1u);
    EXPECT_NE(reported.front(), idOf(existing));
    EXPECT_EQ(reported, recordedTrackIds());
}

TEST_F(Au3RecordTests, RecordingWithMoreInputChannelsThanTheSelectedTracksGoesIntoThem)
{
    //! [GIVEN] Four input channels and three selected mono tracks
    setInputChannels(4);
    const std::vector<trackedit::TrackId> selected {
        trackedit::TrackId(addTrack(1, true)->GetId()),
        trackedit::TrackId(addTrack(1, true)->GetId()),
        trackedit::TrackId(addTrack(1, true)->GetId()),
    };

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] It records into the three selected tracks, without adding a track
    EXPECT_EQ(recordedTrackIds(), selected);
    EXPECT_EQ(Au3TrackList::Get(projectRef()).Any<Au3WaveTrack>().size(), 3u);
}

TEST_F(Au3RecordTests, MonoInputIntoTwoSelectedMonoTracksRecordsOnlyTheFirst)
{
    //! [GIVEN] A mono input and two selected mono tracks
    setInputChannels(1);
    Au3WaveTrack* first = addTrack(1, true);
    addTrack(1, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] Only the first track records
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { idOf(first) });
}

TEST_F(Au3RecordTests, StereoInputIntoTwoSelectedMonoTracksRecordsBoth)
{
    //! [GIVEN] A stereo input and two selected mono tracks
    setInputChannels(2);
    Au3WaveTrack* first = addTrack(1, true);
    Au3WaveTrack* second = addTrack(1, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] Both tracks record, in track order
    EXPECT_EQ(recordedTrackIds(), (std::vector<trackedit::TrackId> { idOf(first), idOf(second) }));
}

TEST_F(Au3RecordTests, StereoInputIntoOneSelectedMonoTrackRecordsIntoIt)
{
    //! [GIVEN] A stereo input and one selected mono track
    setInputChannels(2);
    Au3WaveTrack* track = addTrack(1, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The mono track records, without adding a track
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { idOf(track) });
    EXPECT_EQ(Au3TrackList::Get(projectRef()).Any<Au3WaveTrack>().size(), 1u);
}

TEST_F(Au3RecordTests, MonoInputIntoASelectedStereoTrackRecordsIntoIt)
{
    //! [GIVEN] A mono input and one selected stereo track
    setInputChannels(1);
    Au3WaveTrack* track = addTrack(2, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The stereo track records
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { idOf(track) });
}

TEST_F(Au3RecordTests, StereoInputIntoASelectedStereoTrackRecordsIntoIt)
{
    //! [GIVEN] A stereo input and one selected stereo track
    setInputChannels(2);
    Au3WaveTrack* track = addTrack(2, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The stereo track records
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { idOf(track) });
}

TEST_F(Au3RecordTests, StereoInputIntoThreeSelectedMonoTracksRecordsTheFirstTwo)
{
    //! [GIVEN] A stereo input and three selected mono tracks
    setInputChannels(2);
    Au3WaveTrack* first = addTrack(1, true);
    Au3WaveTrack* second = addTrack(1, true);
    addTrack(1, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The first two tracks record, the third gets nothing
    EXPECT_EQ(recordedTrackIds(), (std::vector<trackedit::TrackId> { idOf(first), idOf(second) }));
}

TEST_F(Au3RecordTests, StereoInputPrefersASelectedStereoTrackOverAPrecedingMonoTrack)
{
    //! [GIVEN] A stereo input, and a selected mono track followed by a selected stereo track
    setInputChannels(2);
    addTrack(1, true);
    Au3WaveTrack* stereo = addTrack(2, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] Only the stereo track records
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId> { idOf(stereo) });
}

TEST_F(Au3RecordTests, MoreSelectedTracksThanInputsRecordsTheFirstTracks)
{
    //! [GIVEN] Four input channels and six selected mono tracks
    setInputChannels(4);
    std::vector<trackedit::TrackId> tracks;
    for (int i = 0; i < 6; ++i) {
        tracks.push_back(idOf(addTrack(1, true)));
    }

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The first four tracks record, the others get nothing
    EXPECT_EQ(recordedTrackIds(), std::vector<trackedit::TrackId>(tracks.begin(), tracks.begin() + 4));
}

TEST_F(Au3RecordTests, MoreInputsThanTrackChannelsRecordsIntoAllSelectedTracks)
{
    //! [GIVEN] Four input channels, and a selected stereo track and a selected mono track
    setInputChannels(4);
    Au3WaveTrack* stereo = addTrack(2, true);
    Au3WaveTrack* mono = addTrack(1, true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] Both tracks record, in track order
    EXPECT_EQ(recordedTrackIds(), (std::vector<trackedit::TrackId> { idOf(stereo), idOf(mono) }));
}

TEST_F(Au3RecordTests, RecordingFollowsTrackOrderRatherThanSelectionOrder)
{
    //! [GIVEN] A stereo input and two mono tracks, the second one selected first
    setInputChannels(2);
    Au3WaveTrack* first = addTrack(1, false);
    Au3WaveTrack* second = addTrack(1, false);
    second->SetSelected(true);
    first->SetSelected(true);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] The tracks record in track order
    EXPECT_EQ(recordedTrackIds(), (std::vector<trackedit::TrackId> { idOf(first), idOf(second) }));
}

TEST_F(Au3RecordTests, StereoInputWithoutSelectedOrFocusedTrackGoesIntoANewStereoTrack)
{
    //! [GIVEN] A stereo input and no tracks
    setInputChannels(2);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] It records into one new stereo track
    EXPECT_EQ(recordedTrackChannels(), std::vector<size_t> { 2 });
}

TEST_F(Au3RecordTests, MultichannelInputWithoutSelectedOrFocusedTrackGoesIntoNewMonoTracks)
{
    //! [GIVEN] Three input channels and no tracks
    setInputChannels(3);

    //! [WHEN] Recording is initiated
    muse::Ret ret = m_record->start();
    EXPECT_TRUE(ret);

    //! [THEN] It records into three new mono tracks
    EXPECT_EQ(recordedTrackChannels(), (std::vector<size_t> { 1, 1, 1 }));
}

TEST_F(Au3RecordTests, SelectedTracksWithDifferentRatesAreNotRecorded)
{
    //! [GIVEN] Two selected tracks with different rates
    addTrack(1, true);
    addTrack(1, true)->SetRate(TEST_SAMPLE_RATE * 2);

    //! [WHEN] Recording is initiated
    //! [THEN] It is refused
    muse::Ret ret = m_record->start();
    EXPECT_FALSE(ret);
    EXPECT_TRUE(recordedTrackIds().empty());
}

TEST_F(Au3RecordTests, RecordingWithinAClipGoesIntoTheRecordedClipOnly)
{
    //! [GIVEN] A selected track with a clip, and the playhead within the clip
    constexpr double clipDuration = 2.0;
    constexpr double recordingStart = 1.0;
    Au3WaveTrack* track = addSelectedMonoTrack();
    const auto clip = track->CreateClip(0.0, "clip");
    const std::vector<float> samples(static_cast<size_t>(clipDuration * TEST_SAMPLE_RATE), 0.0f);
    constSamplePtr buffer = reinterpret_cast<constSamplePtr>(samples.data());
    clip->Append(&buffer, sampleFormat::floatSample, samples.size(), 1, sampleFormat::floatSample);
    clip->Flush();
    track->InsertInterval(clip, true);
    ON_CALL(*m_playbackState, playbackPosition()).WillByDefault(Return(muse::secs_t(recordingStart)));

    //! [WHEN] Recording starts, and the engine appends half a second, then inserts the silence of a dropout
    ASSERT_TRUE(m_record->start());
    const size_t recorded = static_cast<size_t>(TEST_SAMPLE_RATE / 2);
    track->Append(0, buffer, sampleFormat::floatSample, recorded, 1, sampleFormat::floatSample);
    track->Flush();
    track->InsertSilence(recordingStart + 0.25, 0.5);

    //! [THEN] The recorded clip has them, and the clip it overlaps is neither longer nor moved
    const auto keys = m_record->recordingClipKeys();
    ASSERT_EQ(keys.size(), 1u);
    const auto recordedClip = DomAccessor::findWaveClip(track, keys.front().itemId);
    ASSERT_TRUE(recordedClip);
    EXPECT_DOUBLE_EQ(recordedClip->GetPlayStartTime(), recordingStart);
    EXPECT_DOUBLE_EQ(recordedClip->GetPlayEndTime(), recordingStart + 1.0);
    const auto overlapped = DomAccessor::findWaveClip(track, clip->GetId());
    ASSERT_TRUE(overlapped);
    EXPECT_DOUBLE_EQ(overlapped->GetPlayStartTime(), 0.0);
    EXPECT_DOUBLE_EQ(overlapped->GetPlayEndTime(), clipDuration);
}

TEST_F(Au3RecordTests, WhatIsSavedDuringARecordingHasTheClipItOverlapsAsTheRecordingWillLeaveIt)
{
    //! [GIVEN] A selected track with a clip and another clip after it, and the playhead within the first clip
    constexpr double clipDuration = 2.0;
    constexpr double recordingStart = 1.0;
    constexpr double recordingDuration = 0.5;
    Au3WaveTrack* const track = addSelectedMonoTrack();
    const auto clip = track->CreateClip(0.0, "clip");
    const std::vector<float> samples(static_cast<size_t>(clipDuration * TEST_SAMPLE_RATE), 0.0f);
    constSamplePtr buffer = reinterpret_cast<constSamplePtr>(samples.data());
    clip->Append(&buffer, sampleFormat::floatSample, samples.size(), 1, sampleFormat::floatSample);
    clip->Flush();
    track->InsertInterval(clip, true /*newClip=*/);
    constexpr double otherClipStart = clipDuration + 1.0;
    const auto otherClip = track->CreateClip(otherClipStart, "other clip");
    otherClip->Append(&buffer, sampleFormat::floatSample, samples.size(), 1, sampleFormat::floatSample);
    otherClip->Flush();
    track->InsertInterval(otherClip, true /*newClip=*/);
    ON_CALL(*m_playbackState, playbackPosition()).WillByDefault(Return(muse::secs_t(recordingStart)));

    //! [WHEN] Recording starts, the engine appends and flushes half a second, appends a tenth more, and the track is saved
    ASSERT_TRUE(m_record->start());
    track->Append(0 /*channel=*/, buffer, sampleFormat::floatSample, static_cast<size_t>(TEST_SAMPLE_RATE * recordingDuration));
    track->Flush();
    constexpr auto tenthOfSecondOfSamples = static_cast<size_t>(TEST_SAMPLE_RATE / 10);
    track->Append(0 /*channel=*/, buffer, sampleFormat::floatSample, tenthOfSecondOfSamples);
    XMLStringWriter xml;
    track->WriteXML(xml);

    //! [THEN] It has the first clip split around what the recorded clip flushed, as when the recording stops, the other
    //! clip as it is, and the recorded clip
    const auto keys = m_record->recordingClipKeys();
    ASSERT_EQ(keys.size(), 1u);
    const auto recordedClip = DomAccessor::findWaveClip(track, keys.front().itemId);
    ASSERT_TRUE(recordedClip);
    const std::string written = xml.ToStdString();
    const std::regex attributes("<waveclip [^>]*trimLeft=\"([^\"]*)\" trimRight=\"([^\"]*)\"[^>]* name=\"([^\"]*)\"");
    std::map<std::string, std::vector<std::pair<double, double> > > trimsByName;
    for (auto it = std::sregex_iterator(written.begin(), written.end(), attributes); it != std::sregex_iterator(); ++it) {
        trimsByName[(*it)[3]].emplace_back(std::stod((*it)[1]), std::stod((*it)[2]));
    }
    const auto trims = [](double left, double right) {
        return Pair(DoubleNear(left, 1e-6), DoubleNear(right, 1e-6));
    };
    ASSERT_EQ(trimsByName.size(), 3u);
    EXPECT_THAT(trimsByName["clip"], UnorderedElementsAre(trims(0.0, clipDuration - recordingStart),
                                                          trims(recordingStart + recordingDuration, 0.0)));
    EXPECT_THAT(trimsByName["other clip"], ElementsAre(trims(0.0, 0.0)));
    EXPECT_THAT(trimsByName[recordedClip->GetName().ToStdString()], ElementsAre(trims(0.0, 0.0)));

    //! [THEN] The clip itself is as it was
    EXPECT_DOUBLE_EQ(clip->GetPlayStartTime(), 0.0);
    EXPECT_DOUBLE_EQ(clip->GetPlayEndTime(), clipDuration);
}

TEST_F(Au3RecordTests, ATrackRecordedIntoStaysInTheUndoStateTakenDuringTheRecording)
{
    //! [GIVEN] A selected track
    Au3WaveTrack* track = addSelectedMonoTrack();

    //! [WHEN] Recording into it starts and its volume changes
    ASSERT_TRUE(m_record->start());
    track->SetVolume(0.5f);

    //! [THEN] The undo state taken now has the track, with its new volume
    const auto undoState = Au3TrackList::Get(projectRef()).Duplicate();
    const auto tracks = undoState->Any<Au3WaveTrack>();
    ASSERT_EQ(tracks.size(), 1u);
    EXPECT_EQ((*tracks.begin())->GetId(), track->GetId());
    EXPECT_FLOAT_EQ((*tracks.begin())->GetVolume(), 0.5f);
}

TEST_F(Au3RecordTests, ANewTrackRecordedIntoIsNotInTheUndoStateTakenDuringTheRecording)
{
    //! [GIVEN] No selected or focused track

    //! [WHEN] Recording into a new track starts
    ASSERT_TRUE(m_record->start());
    ASSERT_EQ(Au3TrackList::Get(projectRef()).Any<Au3WaveTrack>().size(), 1u);

    //! [THEN] The undo state taken now doesn't have it
    EXPECT_TRUE(Au3TrackList::Get(projectRef()).Duplicate()->empty());
}

TEST_F(Au3RecordTests, TheUndoStateTakenDuringARecordingHasTheTrackRecordedIntoWithoutTheClipRecordedInto)
{
    //! [GIVEN] A selected track with a clip, and the playhead within the clip
    constexpr double clipDuration = 2.0;
    Au3WaveTrack* track = addSelectedMonoTrack();
    const auto clip = track->CreateClip(0.0, "clip");
    const std::vector<float> samples(static_cast<size_t>(clipDuration * TEST_SAMPLE_RATE), 0.0f);
    constSamplePtr buffer = reinterpret_cast<constSamplePtr>(samples.data());
    clip->Append(&buffer, sampleFormat::floatSample, samples.size(), 1, sampleFormat::floatSample);
    clip->Flush();
    track->InsertInterval(clip, true);
    ON_CALL(*m_playbackState, playbackPosition()).WillByDefault(Return(muse::secs_t(1.0)));

    //! [WHEN] Recording starts, and the clip is renamed
    ASSERT_TRUE(m_record->start());
    clip->SetName("renamed");

    //! [THEN] The track has the clip recorded into too, while the undo state taken now has the renamed clip only
    EXPECT_EQ(track->NIntervals(), 2u);
    const auto keys = m_record->recordingClipKeys();
    ASSERT_EQ(keys.size(), 1u);
    EXPECT_TRUE(DomAccessor::findWaveClip(track, keys.front().itemId));
    const auto undoState = Au3TrackList::Get(projectRef()).Duplicate();
    ASSERT_EQ(undoState->Any<Au3WaveTrack>().size(), 1u);
    const auto* stateTrack = *undoState->Any<Au3WaveTrack>().begin();
    ASSERT_EQ(stateTrack->NIntervals(), 1u);
    const auto stateClip = *stateTrack->Intervals().begin();
    EXPECT_EQ(stateClip->GetId(), clip->GetId());
    EXPECT_EQ(stateClip->GetName(), wxString("renamed"));
    EXPECT_DOUBLE_EQ(stateClip->GetPlayEndTime(), clipDuration);
}

TEST_F(Au3RecordTests, FailingToStartRecordingIntoANewTrackRemovesIt)
{
    //! [GIVEN] No selected or focused track

    //! [WHEN] Recording into a new track fails to start
    EXPECT_CALL(*m_audioEngine, startTransport(_, _, _, _, _, _)).WillOnce(Return(0 /* failure */));
    EXPECT_FALSE(m_record->start());

    //! [THEN] There is no track
    EXPECT_TRUE(Au3TrackList::Get(projectRef()).empty());
    EXPECT_FALSE(PendingTracks::Get(projectRef()).HasPendingTracks());
}

TEST_F(Au3RecordTests, ATrackThatNoUndoStateHasIsNotInTheUndoStateTakenDuringTheRecordingIntoIt)
{
    //! [GIVEN] A selected track that no undo state has, as the one added to record on a new track
    ::UndoManager::Get(projectRef()).PushState(TranslatableString {}, TranslatableString {}, UndoPush::NONE);
    Au3WaveTrack* track = addSelectedMonoTrack();

    //! [WHEN] Recording into it starts
    ASSERT_TRUE(m_record->start());

    //! [THEN] It is recorded into as a track that the recording adds, and the undo state taken now doesn't have it
    EXPECT_TRUE(PendingTracks::Get(projectRef()).IsAddedForRecording(*track));
    EXPECT_TRUE(Au3TrackList::Get(projectRef()).Duplicate()->empty());
}
}
