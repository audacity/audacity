/*
* Audacity: A Digital Audio Editor
*/

#include "au3record.h"

#include <algorithm>
#include <cfloat>

#include "au3-strings/TranslatableString.h"

#include "framework/global/translation.h"
#include "framework/global/log.h"
#include "framework/global/containers.h"

#include "au3-audio-io/AudioIO.h"
#include "au3-audio-io/ProjectAudioIO.h"
#include "au3-label-track/LabelTrack.h"
#include "au3-mixer/Envelope.h"
#include "au3-time-frequency-selection/ViewInfo.h"
#include "au3-track/Track.h"
#include "au3-track/PendingTracks.h"
#include "au3-track/UndoTracks.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-wave-track/WaveClip.h"
#include "au3-clip-processing/PlayableSequenceFactory.h"
#include "au3-project-file-io/DBConnection.h"
#include "au3-project-file-io/ProjectFileIO.h"
#include "au3-project-history/UndoManager.h"
#include "au3-project-rate/ProjectRate.h"

#include "au3wrap/internal/domconverter.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/internal/wxtypes_convert.h"
#include "au3wrap/au3types.h"

#include "playback/playbackcommands.h"

#include "au3audioinput.h"
#include "au3recordingtracks.h"
#include "../../recorderrors.h"

using namespace muse;
using namespace muse::async;
using namespace au::record;
using namespace au::au3;

namespace {
bool isInCurrentUndoState(Au3Project& project, const Au3Track& track)
{
    auto& undoManager = ::UndoManager::Get(project);
    const size_t currentState = undoManager.GetCurrentState();
    bool found = true;
    undoManager.VisitStates([&](const UndoStackElem& state) {
        if (const ::TrackList* tracks = UndoTracks::Find(state)) {
            found = tracks->FindById(track.GetId()) != nullptr;
        }
    }, currentState, currentState + 1);
    return found;
}
}

TransportSequences MakeTransportTracks(Au3TrackList& trackList, bool selectedOnly, bool nonWaveToo)
{
    TransportSequences result;
    {
        const auto range = trackList.Any<Au3WaveTrack>()
                           + (selectedOnly ? &Au3Track::IsSelected : &Au3Track::Any);
        for (auto pTrack : range) {
            result.playbackSequences.push_back(
                PlayableSequenceFactory::Create(*pTrack, pTrack->GetClipInterfaces()));
        }
    }
    if (nonWaveToo) {
        const auto range = trackList.Any<const PlayableTrack>()
                           + (selectedOnly ? &Au3Track::IsSelected : &Au3Track::Any);
        for (auto pTrack : range) {
            if (!track_cast<const SampleTrack*>(pTrack)) {
                if (auto pSequence
                        =std::dynamic_pointer_cast<const OtherPlayableSequence>(
                              pTrack->shared_from_this())
                        ) {
                    result.otherPlayableSequences.push_back(pSequence);
                }
            }
        }
    }
    return result;
}

//! Overdub plays every track except the ones being recorded into, so the user
//! never hears the old audio of an armed track; without overdub nothing plays.
//! During a lead-in the armed tracks play too, until recording starts
TransportSequences MakeRecordingTransportTracks(Au3TrackList& trackList, const WritableSampleTrackArray& recordingTracks,
                                                bool overdub, bool leadIn)
{
    TransportSequences result;
    if (overdub) {
        result = MakeTransportTracks(trackList, false, true);
        auto& playback = result.playbackSequences;
        if (!leadIn) {
            playback.erase(std::remove_if(playback.begin(), playback.end(), [&recordingTracks](const auto& playbackSequence) {
                return std::any_of(recordingTracks.begin(), recordingTracks.end(), [&playbackSequence](const auto& recordingTrack) {
                    return playbackSequence->FindChannelGroup() == recordingTrack->FindChannelGroup();
                });
            }), playback.end());
        }
    } else if (leadIn) {
        for (const auto& recordingTrack : recordingTracks) {
            if (const auto* waveTrack = dynamic_cast<const Au3WaveTrack*>(recordingTrack.get())) {
                result.playbackSequences.push_back(PlayableSequenceFactory::Create(*waveTrack, waveTrack->GetClipInterfaces()));
            }
        }
    }

    std::copy(recordingTracks.begin(), recordingTracks.end(), back_inserter(result.captureSequences));
    return result;
}

void Au3Record::init()
{
    m_audioInput = std::make_shared<Au3AudioInput>(iocContext());

    audioEngine()->recordingUpdateRequested().onNotify(this, [this]() {
        if (m_recordingClipKeys.empty()) {
            return;
        }
        if (recordingFailed()) {
            stop();
            return;
        }
        PendingTracks::Get(projectRef()).UpdatePendingTracks();
        updateRecordingClips();
    });

    audioEngine()->recordingNewBlocks().onNotify(this, [this]() {
        if (m_recordingClipKeys.empty()) {
            return;
        }
        // Autosave project during recording to keep the document synchronized with the recorded data
        if (!autoSaveRecording()) {
            stop();
        }
    });

    audioEngine()->recordingFinished().onNotify(this, [this]() {
        if (m_recordingClipKeys.empty()) {
            return;
        }
        m_recordPosition.set(m_recordPosition.val);
        m_recordingFinished.send(!recordingFailed());

        commandDispatcher()->dispatch(playback::PLAYBACK_SEEK_COMMAND, {
            { playback::PLAYBACK_SEEK_TIME_PARAM, muse::Val(m_recordPosition.val) },
            { playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM, muse::Val(false) },
        });

        m_recordingClipKeys.clear();
    });

    audioEngine()->recordingCommitRequested().onNotify(this, [this]() {
        if (m_recordingClipKeys.empty()) {
            return;
        }

        const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        std::vector<trackedit::ClipKey> recordedClipKeys;
        for (const trackedit::ClipKey& clipKey : m_recordingClipKeys) {
            Au3WaveTrack* track = recordedTrack(clipKey);
            if (!track) {
                continue;
            }
            track->SetRecordingClip(nullptr);
            const auto clip = DomAccessor::findWaveClip(track, clipKey.itemId);
            if (!clip) {
                continue;
            }
            // Stopped during the lead-in time
            if (clip->IsEmpty()) {
                const trackedit::Clip removed = DomConverter::clip(track, clip.get());
                track->RemoveInterval(clip);
                prj->notifyAboutClipRemoved(removed);
                continue;
            }
            recordedClipKeys.push_back(clipKey);
        }
        PendingTracks::Get(projectRef()).ApplyPendingTracks();

        for (const trackedit::ClipKey& clipKey : m_recordingClipKeys) {
            if (!muse::contains(recordedClipKeys, clipKey)) {
                continue;
            }
            trackeditInteraction()->makeRoomForClip(clipKey);

            Au3WaveTrack* track = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
            IF_ASSERT_FAILED(track) {
                continue;
            }
            prj->notifyAboutTrackClipListChanged(DomConverter::track(track));
            if (const auto clip = DomAccessor::findWaveClip(track, clipKey.itemId)) {
                m_recordPosition.set(clip->GetPlayEndTime());
            }
        }

        m_recordingWriteFailed = m_recordingWriteFailed || AudioIO::Get()->HasRecordingException();
        const bool hasDropouts = labelDropouts();

        commitRecording();

        if (hasDropouts) {
            showDropoutsWarning();
        }
    });
}

Au3WaveTrack* Au3Record::recordedTrack(const trackedit::ClipKey& clipKey) const
{
    return DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
}

void Au3Record::updateRecordingClips()
{
    // Still in lead-in time: the record position tells it's over
    if (!audioEngine()->isCapturing()) {
        return;
    }
    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    for (const trackedit::ClipKey& clipKey : m_recordingClipKeys) {
        Au3WaveTrack* track = recordedTrack(clipKey);
        if (!track) {
            continue;
        }
        const std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(track, clipKey.itemId);
        IF_ASSERT_FAILED(clip) {
            continue;
        }

        prj->notifyAboutClipChanged(DomConverter::clip(track, clip.get()));
        m_recordPosition.set(clip->GetPlayEndTime());
    }
}

muse::Ret Au3Record::start()
{
    //! NOTE: copied from ProjectAudioManager::OnRecord

    if (!audioDriverController() || audioDriverController()->inputDevices().empty()
        || audioDriverController()->inputChannelsAvailable() <= 0) {
        return make_ret(Err::NoRecordingDevice);
    }

    Au3Project& project = projectRef();

    double t0 = playbackState()->playbackPosition();
    double t1 = DBL_MAX;
    selectionController()->resetSelectedClips();

    double projectRate = ProjectRate::Get(project).GetRate();

    const RetVal<WritableSampleTrackArray> chosenTracks = chooseRecordingTracks(project);
    if (!chosenTracks.ret) {
        return chosenTracks.ret;
    }
    const WritableSampleTrackArray& existingTracks = chosenTracks.val;
    if (!existingTracks.empty()) {
        projectRate = existingTracks.front()->GetRate();
    }

    const TransportSequences transportTracks
        = MakeRecordingTransportTracks(Au3TrackList::Get(project), existingTracks, recordConfiguration()->isOverdubOn(), false);

    if (const Ret ret = stopTransportAndMonitoring(); !ret) {
        return ret;
    }

    return doRecord(project, transportTracks, t0, t1, false, projectRate);
}

RetVal<WritableSampleTrackArray> Au3Record::chooseRecordingTracks(Au3Project& project) const
{
    const auto selectedTracks{ GetPropertiesOfSelected(project) };
    if (!selectedTracks.allSameRate) {
        return make_ret(Err::MismatchedSamplingRatesError);
    }

    const int recordingChannels = std::max(0, audioDriverController()->configuration().inputChannels);
    return RetVal<WritableSampleTrackArray>::make_ok(
        ChooseRecordingTracks(project, selectedTracks, trackNavigationController()->focusedTrack(), recordingChannels));
}

Ret Au3Record::stopTransportAndMonitoring()
{
    if (audioEngine()->isBusy()) {
        if (audioEngine()->isCapturing()) {
            return make_ret(Ret::Code::InternalError, std::string("Another project is recording"));
        }
        audioEngine()->stopTransport();
    }

    audioEngine()->stopMonitoring();
    return make_ok();
}

muse::Ret Au3Record::pause()
{
    if (!canStopTransport()) {
        return make_ret(Err::RecordingStopError);
    }

    audioEngine()->pauseTransport(true);

    return make_ok();
}

muse::Ret Au3Record::resume()
{
    if (!canStopTransport()) {
        return make_ret(Err::RecordingResumeError);
    }

    audioEngine()->pauseTransport(false);

    return make_ok();
}

muse::Ret Au3Record::stop()
{
    //! NOTE: copied from ProjectAudioManager::Stop
    if (!canStopTransport()) {
        return make_ret(Err::RecordingStopError);
    }

    audioEngine()->stopTransport();
    //Make sure to unpause
    audioEngine()->pauseTransport(false);

    // So that we continue monitoring after playing or recording.
    // also clean the MeterQueues
    Au3Project& project = projectRef();
    auto& projectAudioIO = ProjectAudioIO::Get(project);
    auto playbackMeter = projectAudioIO.GetPlaybackMeter();
    if (playbackMeter) {
        playbackMeter->stop();
    }

    auto captureMeter = projectAudioIO.GetCaptureMeter();
    if (captureMeter) {
        captureMeter->stop();
    }

    return make_ok();
}

muse::Ret Au3Record::leadInRecording()
{
    Au3Project& project = projectRef();

    // Recording always starts from the current playhead position, regardless
    // of the playback state or where the last selection was made
    double t1 = std::max(0.0, playbackState()->playbackPosition().to_double());

    // Lead-in recording at t=0 makes no sense — there's no audio to play as lead-in
    if (t1 == 0.0) {
        return make_ret(Err::LeadInRecordingNoValidClipAtCursor);
    }

    // Find tracks to record into: the selected tracks, or the focused one
    const RetVal<WritableSampleTrackArray> chosenTracks = chooseRecordingTracks(project);
    if (!chosenTracks.ret) {
        return chosenTracks.ret;
    }
    const WritableSampleTrackArray& tracks = chosenTracks.val;
    if (tracks.empty()) {
        return make_ret(Err::LeadInRecordingNoTracksSelected);
    }
    const double recordingRate = tracks.front()->GetRate();

    // Try to extract crossfade data from existing audio at the lead-in point.
    // If the cursor is not inside a clip, skip crossfade — just record from that position.
    std::vector<std::vector<float> > crossfadeData;
    const double crossFadeDuration = std::max(0.0,
                                              recordConfiguration()->crossfadeDuration() / 1000.0
                                              );

    bool cursorInClip = true;
    double newt1 = t1;
    for (const auto& wt : tracks) {
        Au3WaveTrack* waveTrack = dynamic_cast<Au3WaveTrack*>(wt.get());
        if (!waveTrack) {
            continue;
        }
        auto rate = waveTrack->GetRate();
        sampleCount testSample(floor(t1 * rate));
        const auto& intervals = static_cast<const Au3WaveTrack*>(waveTrack)->Intervals();
        auto pred = [rate](sampleCount testSample) {
            return [rate, testSample](const auto& pInterval) {
                auto start = floor(pInterval->Start() * rate + 0.5);
                auto end = floor(pInterval->End() * rate + 0.5);
                auto ts = testSample.as_double();
                return ts >= start && ts < end;
            };
        };
        auto begin = intervals.begin(), end = intervals.end(),
             iter = std::find_if(begin, end, pred(testSample));
        if (iter == end) {
            iter = std::find_if(begin, end, pred(testSample - 10));
        }
        if (iter == end) {
            cursorInClip = false;
        } else {
            newt1 = std::min(newt1, (*iter).get()->End() - crossFadeDuration);
        }
    }

    // Only extract crossfade samples if the cursor is inside a clip
    if (cursorInClip) {
        t1 = newt1;
        for (const auto& wt : tracks) {
            Au3WaveTrack* waveTrack = dynamic_cast<Au3WaveTrack*>(wt.get());
            if (!waveTrack) {
                continue;
            }
            const auto endTime = waveTrack->GetEndTime();
            const auto duration
                =std::max(0.0, std::min(crossFadeDuration, endTime - t1));
            const size_t getLen = floor(duration * waveTrack->GetRate());
            if (getLen > 0) {
                const auto nChannels = std::min<size_t>(2, waveTrack->NChannels());
                crossfadeData.resize(nChannels);
                float* buffers[2]{};
                for (size_t ii = 0; ii < nChannels; ++ii) {
                    auto& data = crossfadeData[ii];
                    data.resize(getLen);
                    buffers[ii] = data.data();
                }
                const sampleCount pos = waveTrack->TimeToLongSamples(t1);
                if (!waveTrack->GetFloats(0, nChannels, buffers, pos, getLen)) {
                    LOGW() << "Lead-in recording: GetFloats failed at position " << t1
                           << ", proceeding without crossfade";
                    crossfadeData.clear();
                    break;
                }
                break; // Use crossfade data from first track only
            }
        }
    }

    // Unlike AU3, we do NOT clear tracks — AU4 uses non-destructive recording
    const TransportSequences transportTracks
        = MakeRecordingTransportTracks(Au3TrackList::Get(project), tracks, recordConfiguration()->isOverdubOn(), true);

    selectionController()->resetSelectedClips();

    if (const Ret ret = stopTransportAndMonitoring(); !ret) {
        return ret;
    }

    double leadInTime = std::max(0.0, std::min(t1, recordConfiguration()->leadInTimeDuration()));

    auto* pCrossfadeData = crossfadeData.empty() ? nullptr : &crossfadeData;
    Ret ret = doRecord(project, transportTracks, t1, DBL_MAX, false, recordingRate, leadInTime, pCrossfadeData);

    if (ret) {
        // Initialize recording position to punch point so that cancelling
        // during lead-in returns to the correct position
        m_recordPosition.set(t1);

        // Set playhead to lead-in time start and trigger position tracking.
        // With isDefaultPlayTrackPolicy=false, the stream time starts from
        // t1-leadInTime so this will align with the actual audio position.
        commandDispatcher()->dispatch(playback::PLAYBACK_SEEK_COMMAND, {
            { playback::PLAYBACK_SEEK_TIME_PARAM, muse::Val(t1 - leadInTime) },
            { playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM, muse::Val(false) },
        });
    }

    return ret;
}

IAudioInputPtr Au3Record::audioInput() const
{
    return m_audioInput;
}

muse::async::Channel<muse::secs_t> Au3Record::recordPositionChanged() const
{
    return m_recordPosition.ch;
}

const std::vector<au::trackedit::ClipKey>& Au3Record::recordingClipKeys() const
{
    return m_recordingClipKeys;
}

std::vector<au::trackedit::TrackId> Au3Record::recordingTrackIds() const
{
    return m_recordingTrackIds;
}

muse::async::Channel<bool> Au3Record::recordingFinished() const
{
    return m_recordingFinished;
}

Au3Project& Au3Record::projectRef() const
{
    const auto project = reinterpret_cast<Au3Project*>(globalContext()->currentProject()->au3ProjectPtr());
    return *project;
}

Ret Au3Record::doRecord(Au3Project& project,
                        const TransportSequences& sequences,
                        double t0, double t1,
                        bool altAppearance,
                        const double audioStreamSampleRate,
                        double leadInTime,
                        std::vector<std::vector<float> >* crossfadeData)
{
    //! NOTE: copied fromProjectAudioManager::DoRecord

    m_recordPosition.set(t0);
    m_recordingTrackIds.clear();

    if (audioEngine()->isBusy()) {
        LOGE() << "Audio IO is busy";
        return make_ret(Ret::Code::InternalError);
    }

    if (!ProjectFileIO::Get(project).GetConnection().RetryFailedCheckpoint()) {
        return make_ret(Ret::Code::InternalError, trc("record", "Cannot write to the project file. Check the available disk space."));
    }
    m_recordingWriteFailed = false;

    // The engine's pause flag survives stream restarts; clear it so that a
    // recording initiated from a paused playback state starts immediately
    audioEngine()->pauseTransport(false);

    // TODO: what is the meaning of the next line, do we need it?
    // projectAudioManager.SetAppending(!altAppearance);
    UNUSED(altAppearance);

    bool success = false;

    auto transportSequences = sequences;

    // Will replace any given capture tracks with temporaries
    transportSequences.captureSequences.clear();

    const auto p = &project;
    auto& trackList = Au3TrackList::Get(project);

    bool appendRecord = !sequences.captureSequences.empty();

    auto insertEmptyInterval
        =[&](Au3WaveTrack& track, double t0) {
        wxString name;
        for (auto i = 1;; ++i) {
            //: a numerical suffix added to distinguish otherwise like-named clips when new record started
            //: %1 is the track name, %2 is the numerical suffix distinguishing like-named clips
            name = ::au3::qtToWx(::TranslatableString("audacity", "%1 #%2", "clip name template")
                                 .arg(track.GetName()).arg(i).translated());
            if (!track.HasClipNamed(name)) {
                break;
            }
        }

        auto clip = track.CreateClip(t0, name);
        // So that the empty clip is not skipped for insertion:
        clip->SetIsPlaceholder(true);
        track.InsertInterval(clip, true);
        clip->SetIsPlaceholder(false);
        return clip;
    };

    auto& pendingTracks = PendingTracks::Get(project);
    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();

    if (appendRecord) {
        for (const auto& sequence : sequences.captureSequences) {
            Au3WaveTrack* wt{};
            if (!(wt = dynamic_cast<Au3WaveTrack*>(sequence.get()))) {
                assert(false);
                continue;
            }
            m_recordingTrackIds.push_back(wt->GetId());

            // If the track was chosen for recording and playback both,
            // its playback stops when recording starts.
            // leadInTimeSequences should be a subset of playbackSequences.
            const auto& range = transportSequences.playbackSequences;
            const auto leadInTimeSequence = std::find_if(range.begin(), range.end(),
                                                         [wt](const auto& pSequence) {
                return pSequence->FindChannelGroup() == wt;
            });
            if (leadInTimeSequence != range.end()) {
                transportSequences.leadInTimeSequences.push_back(*leadInTimeSequence);
            }

            if (isInCurrentUndoState(project, *wt)) {
                // The undo history keeps the track without the clip recorded into until the recording stops
                pendingTracks.RegisterRecordedInto(*wt);
            } else {
                // As the track added to record on a new track: it comes to be with the recording
                pendingTracks.RegisterAddedForRecording(*wt);
            }

            const auto newClip = insertEmptyInterval(*wt, t0);
            wt->SetRecordingClip(newClip);
            transportSequences.captureSequences.push_back(wt->SharedPointer<Au3WaveTrack>());

            m_recordingClipKeys.emplace_back(wt->GetId(), newClip->GetId());
            prj->notifyAboutClipAdded(DomConverter::clip(wt, newClip.get()));
        }
        pendingTracks.UpdatePendingTracks();
    }

    if (transportSequences.captureSequences.empty()) {
        // recording to NEW track(s).
        // Count the tracks.
        auto numTracks = trackList.Any<const Au3WaveTrack>().size();

        const auto recordingChannels = std::max(1, audioDriverController()->configuration().inputChannels);

        const RecordingTrackNameOptions nameOptions = recordConfiguration()->recordingTrackNameOptions();
        const wxString defaultTrackName = trackList.MakeUniqueTrackName(Au3WaveTrack::GetDefaultAudioTrackNamePreference());
        const wxString baseTrackName = nameOptions.useCustomName && !nameOptions.customName.empty()
                                       ? wxFromStdString(nameOptions.customName)
                                       : defaultTrackName;

        std::vector<WaveTrack::Holder> newTracks;
        if (recordingChannels == 2) {
            newTracks.push_back(WaveTrackFactory::Get(*p).Create(2));
        } else {
            for (int i = 0; i < recordingChannels; ++i) {
                newTracks.push_back(WaveTrackFactory::Get(*p).Create(1));
            }
        }

        std::vector<std::pair<WaveTrack::Holder, Au3WaveTrack::IntervalHolder> > newTrackHolders;

        int trackCounter = 0;
        for (auto& newTrack : newTracks) {
            // Quantize bounds to the rate of the new track.
            if (t0 < DBL_MAX) {
                t0 = newTrack->SnapToSample(t0);
            }
            if (t1 < DBL_MAX) {
                t1 = newTrack->SnapToSample(t1);
            }

            newTrack->MoveTo(t0);
            wxString nameSuffix = wxString(wxT(""));

            if (nameOptions.addTrackNumber) {
                nameSuffix += wxString::Format(wxT("%d"), 1 + (int)numTracks + trackCounter++);
            }

            if (nameOptions.addDateStamp) {
                if (!nameSuffix.empty()) {
                    nameSuffix += wxT("_");
                }
                nameSuffix += wxDateTime::Now().FormatISODate();
            }

            if (nameOptions.addTimeStamp) {
                if (!nameSuffix.empty()) {
                    nameSuffix += wxT("_");
                }
                nameSuffix += wxDateTime::Now().FormatISOTime();
            }

            // ISO standard would be nice, but ":" is unsafe for file name.
            nameSuffix.Replace(wxT(":"), wxT("-"));

            if (baseTrackName.empty()) {
                newTrack->SetName(nameSuffix);
            } else if (nameSuffix.empty()) {
                newTrack->SetName(baseTrackName);
            } else {
                newTrack->SetName(baseTrackName + wxT("_") + nameSuffix);
            }

            //create a new clip with a proper name before recording is started
            auto newClip = insertEmptyInterval(*newTrack, t0);

            newTrackHolders.push_back({ newTrack, newClip });
        }

        auto list = TrackList::Create(p);
        for (auto& w : newTracks) {
            list->Add(std::static_pointer_cast<Track>(std::move(w)));
        }
        pendingTracks.RegisterPendingNewTracks(*list);

        for (auto& [newTrack, newClip] : newTrackHolders) {
            newTrack->SetRecordingClip(newClip);
            transportSequences.captureSequences.push_back(newTrack);
            m_recordingTrackIds.push_back(newTrack->GetId());

            m_recordingClipKeys.emplace_back(newTrack->GetId(), newClip->GetId());

            prj->notifyAboutTrackAdded(DomConverter::track(newTrack.get()));
            prj->notifyAboutClipAdded(DomConverter::clip(newTrack.get(), newClip.get()));
        }
    }

    au::audio::IAudioEngine::StartTransportOptions options;
    options.isDefaultPolicy = false;
    options.sampleRate = audioStreamSampleRate;
    options.leadInTime = leadInTime;
    options.crossfadeData = crossfadeData;
    options.soundActivatedRecording = recordConfiguration()->isSoundActivatedRecordingOn();
    options.soundActivationLevelDb = std::max(recordConfiguration()->soundActivationLevel(),
                                              playback::meterLowerBoundDb(playbackConfiguration()->playbackMeterType(),
                                                                          playbackConfiguration()->playbackMeterDbRange()));

    int token = audioEngine()->startTransport(transportSequences, t0, t1, t1, project, options);

    success = (token > 0);

    if (!success) {
        cancelRecording();

        Ret ret = make_ret(Err::RecordingError);
        ret.setText(String::fromStdString(ret.text()).arg(audioEngine()->lastErrorString()).toStdString());

        return ret;
    }

    return make_ok();
}

void Au3Record::cancelRecording()
{
    Au3Project& project = projectRef();
    auto& pendingTracks = PendingTracks::Get(project);
    // Not by `m_recordingClipKeys`: a failed start notifies the end of the recording, which clears them
    for (const trackedit::TrackId& trackId : m_recordingTrackIds) {
        Au3WaveTrack* track = DomAccessor::findWaveTrack(project, ::TrackId(trackId));
        if (!track) {
            continue;
        }
        if (const auto clip = track->GetRecordingClip(); clip && pendingTracks.IsRecordedInto(*track)) {
            track->RemoveInterval(clip);
        }
        track->SetRecordingClip(nullptr);
    }
    std::vector<trackedit::Track> added;
    std::vector<trackedit::Track> changed;
    for (const trackedit::TrackId& trackId : m_recordingTrackIds) {
        if (const Au3WaveTrack* track = DomAccessor::findWaveTrack(project, ::TrackId(trackId))) {
            (pendingTracks.IsAddedForRecording(*track) ? added : changed).push_back(DomConverter::track(track));
        }
    }

    pendingTracks.ClearPendingTracks();

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    for (const trackedit::Track& track : added) {
        prj->notifyAboutTrackRemoved(track);
    }
    for (const trackedit::Track& track : changed) {
        prj->notifyAboutTrackClipListChanged(track);
    }
    m_recordingClipKeys.clear();
    m_recordingTrackIds.clear();
}

bool Au3Record::labelDropouts()
{
    const auto& intervals = AudioIO::Get()->LostCaptureIntervals();
    if (intervals.empty()) {
        return false;
    }

    auto& tracks = Au3TrackList::Get(projectRef());
    //: Name of the label track marking where recorded audio was lost. Keep it short, about 11 Latin characters at most.
    //: A dropout is a loss of a short sequence of audio sample data from the recording
    const wxString name = tracks.MakeUniqueTrackName(wxFromString(muse::mtrc("record", "Dropouts")));
    Au3LabelTrack* labelTrack = ::LabelTrack::Create(tracks, name);

    int number = 1;
    for (const auto& [start, duration] : intervals) {
        labelTrack->AddLabel(SelectedRegion { start, start + duration }, wxString::Format(wxT("%d"), number++));
    }

    globalContext()->currentTrackeditProject()->notifyAboutTrackAdded(DomConverter::labelTrack(labelTrack));
    return true;
}

void Au3Record::showDropoutsWarning()
{
    constexpr int turnOffButton = int(IInteractive::Button::CustomButton) + 1;
    const IInteractive::ButtonDatas buttons {
        IInteractive::ButtonData(turnOffButton, trc("record", "Turn off dropout detection")),
        interactive()->buttonData(IInteractive::Button::Ok)
    };

    const std::string text = trc("record", "Recorded audio was lost at the labeled locations. Possible causes:\n\n"
                                           "• Other applications are competing with Audacity for processor time\n"
                                           "• You are saving directly to a slow external storage device");

    interactive()->warning(trc("record", "Recorded audio was lost"), text, buttons, int(IInteractive::Button::Ok))
    .onResolve(this, [this, turnOffButton](const IInteractive::Result& result) {
        if (result.isButton(turnOffButton)) {
            recordConfiguration()->setDetectDropouts(false);
        }
    });
}

bool Au3Record::recordingFailed() const
{
    return m_recordingWriteFailed || ProjectFileIO::Get(projectRef()).GetConnection().CheckpointFailed();
}

bool Au3Record::autoSaveRecording()
{
    // Write had already failed, do not attempt writing again
    if (m_recordingWriteFailed) {
        return false;
    }

    const auto prj = globalContext()->currentProject();
    if (prj && !prj->autoSave()) {
        m_recordingWriteFailed = true;
        interactive()->error(trc("record", "Recording error"),
                             trc("record", "Audacity could not save the recording. Check the available disk space and use Save As."));
    }
    return !m_recordingWriteFailed;
}

void Au3Record::commitRecording()
{
    // The autosave in undo history may fail and leave the project without an undo entry
    // so autosave "manually" and skip autosave in pushHistoryState
    autoSaveRecording();
    projectHistory()->pushHistoryState(trc("record", "Recorded audio"),
                                       /*: Undo history entry name; shown after Undo and Redo in the Edit menu */
                                       trc("record", "Record"), trackedit::UndoPushType::NOAUTOSAVE);
}

bool Au3Record::canStopTransport() const
{
    return audioEngine()->canStopTransport(projectRef());
}

au::context::IPlaybackStatePtr Au3Record::playbackState() const
{
    return globalContext()->playbackState();
}
