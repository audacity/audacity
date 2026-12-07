/*
* Audacity: A Digital Audio Editor
*/

#include "au3record.h"

#include <algorithm>
#include <cfloat>
#include <mutex>

#include "au3-strings/TranslatableString.h"

#include "framework/global/translation.h"
#include "framework/global/log.h"

#include "au3-audio-io/AudioIO.h"
#include "au3-audio-io/ProjectAudioIO.h"
#include "au3-label-track/LabelTrack.h"
#include "au3-mixer/Envelope.h"
#include "au3-time-frequency-selection/ViewInfo.h"
#include "au3-track/Track.h"
#include "au3-track/PendingTracks.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-wave-track/WaveClip.h"
#include "au3-wave-track/Sequence.h"
#include "au3-clip-processing/ClipFades.h"
#include "au3-clip-processing/PlayableSequenceFactory.h"
#include "au3-project-file-io/ProjectFileIO.h"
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
std::shared_ptr<Au3WaveClip> linkedPendingClip(Au3WaveTrack& pendingTrack, Au3WaveClip& origClip)
{
    for (const auto& clip : pendingTrack.Intervals()) {
        if (clip->GetSequences() == origClip.GetSequences()) {
            return clip;
        }
    }
    return nullptr;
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
        if (m_recordData.empty()) {
            return;
        }
        auto& pendingTracks = PendingTracks::Get(projectRef());
        pendingTracks.UpdatePendingTracks();
    });

    audioEngine()->recordingNewBlocks().onNotify(this, [this]() {
        if (m_recordData.empty()) {
            return;
        }
        // Autosave project during recording to keep the document synchronized with the recorded data
        ProjectFileIO::Get(projectRef()).AutoSave();
    });

    audioEngine()->recordingClipChanged().onReceive(this, [this](const au3::Au3TrackId& trackId, const au3::Au3ClipId& clipId) {
        if (m_recordData.empty()) {
            return;
        }

        // Look up by pendingClipId (stable across deferred creation)
        auto recordedClip = std::find_if(m_recordData.begin(), m_recordData.end(),
                                         [&](const RecordData& r){ return r.pendingClipId == clipId; });
        if (recordedClip == m_recordData.end()) {
            return;
        }

        Au3WaveTrack* origWaveTrack = DomAccessor::findWaveTrack(projectRef(), trackId);
        Au3Track* pendingTrack = PendingTracks::Get(projectRef()).FindPendingTrack(*origWaveTrack);
        if (!pendingTrack) {
            return;
        }

        Au3WaveTrack* pendingWaveTrack = dynamic_cast<Au3WaveTrack*>(pendingTrack);
        IF_ASSERT_FAILED(pendingWaveTrack) {
            return;
        }

        // For lead-in-recording with lead-in time: the clip only exists on the pending track.
        // Only create it on the original when the engine is actually capturing (after lead-in time).
        if (recordedClip->deferredClipCreation) {
            if (!audioEngine()->isCapturing()) {
                return; // Still in lead-in time — don't create the clip yet
            }

            std::shared_ptr<Au3WaveClip> pendingClip = DomAccessor::findWaveClip(pendingWaveTrack, clipId);
            IF_ASSERT_FAILED(pendingClip) {
                return;
            }

            if (auto split = splitClipAtRecordingStart(*origWaveTrack, pendingClip->GetPlayStartTime())) {
                m_recordingStartSplits.push_back(std::move(*split));
            }

            // Create a matching clip on the original track at the recording start position
            auto origClip = origWaveTrack->CreateClip(pendingClip->GetPlayStartTime(), pendingClip->GetName());
            origClip->SetIsPlaceholder(true);
            origWaveTrack->InsertInterval(origClip, true);
            origClip->SetIsPlaceholder(false);

            // Store the original clip key for commit
            recordedClip->clipKey = trackedit::ClipKey(origWaveTrack->GetId(), origClip->GetId());

            // Link original clip to pending clip's data
            origClip->LinkToOtherSource(*pendingClip.get());
            recordedClip->linkedToPendingClip = true;
            recordedClip->deferredClipCreation = false;
            rebuildRecordingClipKeys();

            trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
            prj->notifyAboutClipAdded(DomConverter::clip(origWaveTrack, origClip.get()));

            m_recordPosition.set(origClip->GetPlayEndTime());
            return;
        }

        // Normal path: clip already exists on original track
        std::shared_ptr<Au3WaveClip> origClip = DomAccessor::findWaveClip(origWaveTrack, recordedClip->clipKey.itemId);
        IF_ASSERT_FAILED(origClip) {
            return;
        }

        if (!recordedClip->linkedToPendingClip) {
            std::shared_ptr<Au3WaveClip> pendingClip = DomAccessor::findWaveClip(pendingWaveTrack, size_t(0));
            IF_ASSERT_FAILED(pendingClip) {
                return;
            }

            origClip->LinkToOtherSource(*pendingClip.get());
            recordedClip->linkedToPendingClip = true;
        }

        // Invalidate waveform cache on the original clip so new audio data gets painted.
        // MarkChanged() is only called on the pendingClip by the audio engine; the origClip
        // shares data via LinkToOtherSource but its WaveformPainter cache is never notified.
        origClip->MarkChanged();

        trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        prj->notifyAboutClipChanged(DomConverter::clip(origWaveTrack, origClip.get()));

        m_recordPosition.set(origClip->GetPlayEndTime());
    });

    audioEngine()->recordingFinished().onNotify(this, [this]() {
        if (m_recordData.empty()) {
            return;
        }
        m_recordPosition.set(m_recordPosition.val);
        m_recordingFinished.notify();

        commandDispatcher()->dispatch(playback::PLAYBACK_SEEK_COMMAND, {
            { playback::PLAYBACK_SEEK_TIME_PARAM, muse::Val(m_recordPosition.val) },
            { playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM, muse::Val(false) },
        });

        m_recordData.clear();
        m_recordingStartSplits.clear();
        rebuildRecordingClipKeys();
    });

    audioEngine()->recordingCommitRequested().onNotify(this, [this]() {
        if (m_recordData.empty()) {
            return;
        }
        for (const RecordData& recordEntry : m_recordData) {
            // Skip deferred clips that were never created (cancelled during lead-in time)
            if (recordEntry.deferredClipCreation) {
                continue;
            }
            trackedit::ClipKey clipKey = recordEntry.clipKey;
            Au3WaveTrack* origWaveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));

            std::shared_ptr<Au3WaveClip> origClip = DomAccessor::findWaveClip(origWaveTrack, clipKey.itemId);
            IF_ASSERT_FAILED(origClip) {
                return;
            }

            auto* pendingWaveTrack = dynamic_cast<Au3WaveTrack*>(PendingTracks::Get(projectRef()).FindPendingTrack(*origWaveTrack));
            if (pendingWaveTrack) {
                if (const auto pendingClip = linkedPendingClip(*pendingWaveTrack, *origClip)) {
                    origClip->SetEnvelope(std::make_unique<Envelope>(pendingClip->GetEnvelope()));
                }
            }
            origClip->MarkChanged();

            trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();

            prj->notifyAboutClipChanged(DomConverter::clip(origWaveTrack, origClip.get()));
            m_recordPosition.set(origClip->GetPlayEndTime());
        }

        for (const RecordData& recordEntry : m_recordData) {
            // Skip deferred clips that were never created (cancelled during lead-in time)
            if (recordEntry.deferredClipCreation) {
                continue;
            }
            trackedit::ClipKey clipKey = recordEntry.clipKey;
            trackeditInteraction()->makeRoomForClip(clipKey);
        }

        auto& pendingTracks = PendingTracks::Get(projectRef());
        pendingTracks.ClearPendingTracks();

        const bool hasDropouts = labelDropouts();

        commitRecording();

        if (hasDropouts) {
            showDropoutsWarning();
        }
    });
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

void Au3Record::rebuildRecordingClipKeys()
{
    m_recordingClipKeys.clear();
    m_recordingClipKeys.reserve(m_recordData.size());
    for (const auto& rd : m_recordData) {
        if (!rd.deferredClipCreation) {
            m_recordingClipKeys.push_back(rd.clipKey);
        }
    }
}

Notification Au3Record::recordingFinished() const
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
        =[&](Au3WaveTrack& track, double t0, bool placeholder, const Au3WaveTrack* nameSource = nullptr) {
        //! NOTE The pending track is an empty copy of the original, so the take
        //! number must be resolved against the original track's clips
        const Au3WaveTrack& source = nameSource ? *nameSource : track;
        wxString name;
        for (auto i = 1;; ++i) {
            //: a numerical suffix added to distinguish otherwise like-named clips when new record started
            //: %1 is the track name, %2 is the numerical suffix distinguishing like-named clips
            name = ::au3::qtToWx(::TranslatableString("audacity", "%1 #%2", "clip name template")
                                 .arg(source.GetName()).arg(i).translated());
            if (!source.HasClipNamed(name)) {
                break;
            }
        }

        auto clip = track.CreateClip(t0, name);
        // So that the empty clip is not skipped for insertion:
        clip->SetIsPlaceholder(true);
        track.InsertInterval(clip, true);
        if (!placeholder) {
            clip->SetIsPlaceholder(false);
        }
        return clip;
    };

    auto& pendingTracks = PendingTracks::Get(project);
    m_recordingStartSplits.clear();
    const bool deferClipCreation = (leadInTime > 0.0);
    const PendingTracks::Snapshotter withoutRecording = [this](const Au3Track& track) { return trackWithoutRecording(track); };
    const auto snapshotterOf = [this, &withoutRecording](const Au3WaveTrack& track) {
        return projectHistory()->tracksAreOutsideHistory({ track.GetId() }) ? PendingTracks::Snapshotter {} : withoutRecording;
    };

    if (appendRecord) {
        // Append recording:
        // Pad selected/all wave tracks to make them all the same length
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

            if (deferClipCreation) {
                // Lead-in-recording with lead-in time: don't modify the original track yet.
                // Register pending track first (copy of unmodified original), then
                // create the clip only on the pending track. The original track stays
                // clean — the clip will be created on it when recording data arrives.
                auto clipIdHolder = std::make_shared<au3::Au3ClipId>();

                auto updater = [this, trackId = wt->GetId(), clipIdHolder](Au3Track& d, const Au3Track& s){
                    assert(d.NChannels() == s.NChannels());
                    auto& dst = static_cast<Au3WaveTrack&>(d);
                    auto& src = static_cast<const Au3WaveTrack&>(s);
                    dst.Init(src);

                    audioEngine()->recordingClipChanged().send(trackId, *clipIdHolder);
                };

                const auto pending = static_cast<Au3WaveTrack*>(
                    pendingTracks.RegisterPendingChangedTrack(updater, wt, snapshotterOf(*wt))
                    );

                // Insert clip on pending track only
                auto pendingClip = insertEmptyInterval(*pending, t0, false, wt);
                *clipIdHolder = pendingClip->GetId();

                transportSequences.captureSequences.push_back(pending->SharedPointer<Au3WaveTrack>());

                m_recordData.push_back(RecordData { trackedit::ClipKey(), pendingClip->GetId(), false, true });
                rebuildRecordingClipKeys();
                // Don't notify UI — clip will be created on original when recording starts
            } else {
                // Normal recording: create clip on original track immediately
                if (auto split = splitClipAtRecordingStart(*wt, t0)) {
                    m_recordingStartSplits.push_back(std::move(*split));
                }
                Au3WaveTrack::IntervalHolder newClip{};
                newClip = insertEmptyInterval(*wt, t0, true);

                auto updater = [this, trackId = wt->GetId(), clipId = newClip->GetId()](Au3Track& d, const Au3Track& s){
                    assert(d.NChannels() == s.NChannels());
                    auto& dst = static_cast<Au3WaveTrack&>(d);
                    auto& src = static_cast<const Au3WaveTrack&>(s);
                    dst.Init(src);

                    audioEngine()->recordingClipChanged().send(trackId, clipId);
                };

                const auto pending = static_cast<Au3WaveTrack*>(
                    pendingTracks.RegisterPendingChangedTrack(updater, wt, snapshotterOf(*wt))
                    );

                if (newClip) {
                    newClip->SetIsPlaceholder(false);
                }
                insertEmptyInterval(*pending, t0, false, wt);
                transportSequences.captureSequences.push_back(pending->SharedPointer<Au3WaveTrack>());

                m_recordData.push_back(RecordData { trackedit::ClipKey(wt->GetId(), newClip->GetId()), newClip->GetId(), false, false });
                rebuildRecordingClipKeys();

                trackedit::Clip _newClip = DomConverter::clip(pending, newClip.get());
                trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
                prj->notifyAboutClipAdded(_newClip);
            }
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
            auto newClip = insertEmptyInterval(*newTrack, t0, false);

            newTrackHolders.push_back({ newTrack, newClip });
        }

        auto list = TrackList::Create(p);
        for (auto& w : newTracks) {
            list->Add(std::static_pointer_cast<Track>(std::move(w)));
        }
        pendingTracks.RegisterPendingNewTracks(*list);

        for (auto& [newTrack, newClip] : newTrackHolders) {
            auto updater = [this, trackId = newTrack->GetId(), clipId = newClip->GetId()](Au3Track& d, const Au3Track& s){
                assert(d.NChannels() == s.NChannels());
                auto& dst = static_cast<Au3WaveTrack&>(d);
                auto& src = static_cast<const Au3WaveTrack&>(s);
                dst.Init(src);

                audioEngine()->recordingClipChanged().send(trackId, clipId);
            };

            const auto pending = static_cast<Au3WaveTrack*>(
                pendingTracks.RegisterPendingChangedTrack(updater, newTrack.get())
                );
            // Source clip was marked as placeholder so that it would not be
            // skipped in clip copying.  Un-mark it now
            if (newClip) {
                newClip->SetIsPlaceholder(false);
            }
            insertEmptyInterval(*pending, t0, false, newTrack.get());
            transportSequences.captureSequences.push_back(pending->SharedPointer<Au3WaveTrack>());
            m_recordingTrackIds.push_back(newTrack->GetId());

            m_recordData.push_back(RecordData { trackedit::ClipKey(newTrack->GetId(), newClip->GetId()), newClip->GetId(), false, false });
            rebuildRecordingClipKeys();

            trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
            prj->notifyAboutTrackAdded(DomConverter::track(newTrack.get()));
            prj->notifyAboutClipAdded(DomConverter::clip(newTrack.get(), newClip.get()));
        }
        pendingTracks.UpdatePendingTracks();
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
        for (const RecordingStartSplit& split : m_recordingStartSplits) {
            undoSplitAtRecordingStart(split);
        }
        cancelRecording();

        Ret ret = make_ret(Err::RecordingError);
        ret.setText(String::fromStdString(ret.text()).arg(audioEngine()->lastErrorString()).toStdString());

        return ret;
    }

    return make_ok();
}

std::optional<Au3Record::RecordingStartSplit> Au3Record::splitClipAtRecordingStart(Au3WaveTrack& track, double recordingStart)
{
    recordingStart = track.SnapToSample(recordingStart);
    std::shared_ptr<Au3WaveClip> clip;
    for (const auto& interval : track.Intervals()) {
        if (interval->SplitsPlayRegion(recordingStart)) {
            clip = interval;
            break;
        }
    }
    if (!clip) {
        return std::nullopt;
    }

    RecordingStartSplit split { &track };

    // properties that must be stored before the split
    split.left = clip;
    split.leftTrimRight = clip->GetTrimRight();
    split.leftFadeOut = ClipFades::Get(*clip).fadeOut();

    // Not only when the recording stops and makes room for itself: the fades of the split clip are updated right away,
    // e.g. the part that the recording overwrites loses the fade-in it would otherwise show until then
    const auto [left, right] = track.SplitAt(recordingStart);
    if (!left || !right) {
        assert(!left && !right);
        return std::nullopt;
    }

    split.right = right;

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(&track, left.get()));
    prj->notifyAboutClipAdded(DomConverter::clip(&track, right.get()));
    prj->notifyAboutTrackChanged(DomConverter::track(&track));

    return split;
}

void Au3Record::undoSplitAtRecordingStart(const RecordingStartSplit& split)
{
    const trackedit::Clip removed = DomConverter::clip(split.track, split.right.get());
    split.track->RemoveInterval(split.right);
    split.left->SetTrimRight(split.leftTrimRight);
    ClipFades::Get(*split.left).setFadeOut(split.leftFadeOut);

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipRemoved(removed);
    prj->notifyAboutClipChanged(DomConverter::clip(split.track, split.left.get()));
    prj->notifyAboutTrackChanged(DomConverter::track(split.track));
}

void Au3Record::cancelRecording()
{
    Au3Project& project = projectRef();
    PendingTracks::Get(project).ClearPendingTracks();
    m_recordingStartSplits.clear();
}

std::shared_ptr<Au3Track> Au3Record::trackWithoutRecording(const Au3Track& track) const
{
    const std::lock_guard recordingLock(Sequence::RecordingMutex());

    const std::shared_ptr<Au3Track> copy = track.Duplicate(Au3Track::DuplicateOptions {}.Backup());
    auto* const waveTrack = dynamic_cast<Au3WaveTrack*>(copy.get());
    IF_ASSERT_FAILED(waveTrack) {
        return copy;
    }

    for (const RecordData& recorded : m_recordData) {
        if (recorded.deferredClipCreation || !(Au3TrackId(recorded.clipKey.trackId) == track.GetId())) {
            continue;
        }
        if (const auto clip = DomAccessor::findWaveClip(waveTrack, recorded.clipKey.itemId)) {
            waveTrack->RemoveInterval(clip);
        }
    }

    for (const RecordingStartSplit& split : m_recordingStartSplits) {
        if (!(split.track->GetId() == track.GetId())) {
            continue;
        }
        const auto left = DomAccessor::findWaveClip(waveTrack, split.left->GetId());
        const auto right = DomAccessor::findWaveClip(waveTrack, split.right->GetId());
        if (left && right) {
            waveTrack->RemoveInterval(right);
            left->SetTrimRight(split.leftTrimRight);
            ClipFades::Get(*left).setFadeOut(split.leftFadeOut);
        }
    }

    return copy;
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

void Au3Record::commitRecording()
{
    projectHistory()->pushHistoryState(trc("record", "Recorded audio"),
                                       /*: Undo history entry name; shown after Undo and Redo in the Edit menu */
                                       trc("record", "Record"));
}

bool Au3Record::canStopTransport() const
{
    return audioEngine()->canStopTransport(projectRef());
}

au::context::IPlaybackStatePtr Au3Record::playbackState() const
{
    return globalContext()->playbackState();
}
