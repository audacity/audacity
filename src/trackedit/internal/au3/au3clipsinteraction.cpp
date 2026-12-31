#include "au3-midi-track/MidiTrack.h"
/*
* Audacity: A Digital Audio Editor
*/

#include "au3clipsinteraction.h"

#include <algorithm>
#include <cmath>
#include <limits>
#include <set>

#include <QCoreApplication>

#include "au3-clip-processing/ClipFades.h"
#include "au3-clip-processing/TempoChange.h"
#include "au3-track/Track.h"
#include "au3-wave-track/TimeStretching.h"
#include "au3-wave-track/WaveClip.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-wave-track/WaveTrackUtilities.h"

#include "global/types/ret.h"
#include "global/types/number.h"

#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/internal/domconverter.h"
#include "au3wrap/internal/wxtypes_convert.h"
#include "au3wrap/au3types.h"

#include "dom/track.h"
#include "trackeditutils.h"

#include "au3interactionutils.h"
#include "au3trackdata.h"

#include "defer.h"
#include "log.h"
#include "trackediterrors.h"
#include "translation.h"

using namespace au::trackedit;
using namespace au::au3;

namespace {
static const std::string mixingDownToMonoLabel = muse::trc("trackedit", "Mixing down to mono…");

::FadeType au3FadeType(au::trackedit::FadeType type)
{
    switch (type) {
    case au::trackedit::FadeType::Exponential:
        return ::FadeType::Exponential;
    case au::trackedit::FadeType::Logarithmic:
        return ::FadeType::Logarithmic;
    case au::trackedit::FadeType::SquareRoot:
        return ::FadeType::SquareRoot;
    case au::trackedit::FadeType::EqualPower:
        return ::FadeType::EqualPower;
    case au::trackedit::FadeType::SCurve:
        return ::FadeType::SCurve;
    case au::trackedit::FadeType::Linear:
    default:
        return ::FadeType::Linear;
    }
}

//! NOTE The clip edge and the audio it shows round a fractional trim to different samples
double wholeSamples(const Au3WaveClip& clip, double duration)
{
    const double sampleDuration = clip.GetStretchRatio() / clip.GetRate();
    return std::round(duration / sampleDuration) * sampleDuration;
}

double unroundedDuration(const Au3WaveClip& clip)
{
    return (clip.GetSequenceEndTime() - clip.GetTrimRight()) - (clip.GetSequenceStartTime() + clip.GetTrimLeft());
}

//! NOTE The edge is then rounded to the track's samples, which the clip's own samples need not line up with
//! (a stretched clip, or one between samples), so of the trims around nearestTo the one landing nearest is kept
template<typename TrimTo, typename Edge>
void trimToNearestEdge(const Au3WaveClip& clip, double target, double nearestTo, double minDuration, TrimTo trimTo, Edge edge)
{
    if (edge() == target) {
        return;
    }

    const double minSpan = minDuration - 0.5 / clip.GetRate();
    const double sampleDuration = clip.GetStretchRatio() / clip.GetRate();
    double bestTo = nearestTo;
    double bestError = std::numeric_limits<double>::infinity();
    double longestTo = nearestTo;
    double longestSpan = -std::numeric_limits<double>::infinity();
    for (const double to : { nearestTo - sampleDuration, nearestTo, nearestTo + sampleDuration }) {
        trimTo(to);
        const double span = clip.GetPlayEndTime() - clip.GetPlayStartTime();
        if (span > longestSpan) {
            longestSpan = span;
            longestTo = to;
        }
        if (span < minSpan) {
            continue;
        }
        const double error = std::abs(edge() - target);
        if (error < bestError) {
            bestError = error;
            bestTo = to;
        }
    }
    trimTo(std::isinf(bestError) ? longestTo : bestTo);
}
}

Au3ClipsInteraction::Au3ClipsInteraction(const muse::modularity::ContextPtr& ctx)
    : muse::Contextable(ctx)
{
    m_progress.setMaxNumIncrements(200);
}

au::au3::Au3Project& Au3ClipsInteraction::projectRef() const
{
    Au3Project* project = reinterpret_cast<Au3Project*>(globalContext()->currentProject()->au3ProjectPtr());
    return *project;
}

au::context::IPlaybackStatePtr Au3ClipsInteraction::playbackState() const
{
    return globalContext()->playbackState();
}

muse::async::Channel<au::trackedit::ClipKey, secs_t, bool> Au3ClipsInteraction::clipStartTimeChanged() const
{
    return m_clipStartTimeChanged;
}

muse::secs_t Au3ClipsInteraction::clipStartTime(const trackedit::ClipKey& clipKey) const
{
    if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
        return span ? span->startTime : -1.0;
    }

    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    if (!waveTrack) {
        return -1.0;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    if (!clip) {
        return -1.0;
    }

    return clip->GetPlayStartTime();
}

muse::secs_t Au3ClipsInteraction::clipEndTime(const trackedit::ClipKey& clipKey) const
{
    if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
        return span ? span->endTime() : -1.0;
    }

    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    if (!waveTrack) {
        return -1.0;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    if (!clip) {
        return -1.0;
    }

    return clip->GetPlayEndTime();
}

muse::secs_t Au3ClipsInteraction::clipDuration(const trackedit::ClipKey& clipKey) const
{
    if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
        return span ? span->duration : -1.0;
    }

    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    if (!waveTrack) {
        return -1.0;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    if (!clip) {
        return -1.0;
    }

    return clip->End() - clip->Start();
}

bool Au3ClipsInteraction::changeClipStartTime(const trackedit::ClipKey& clipKey, secs_t newStartTime, bool completed)
{
    if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
        if (!span) {
            return false;
        }
        const double dt = std::max(0.0, static_cast<double>(newStartTime)) - span->startTime;
        return moveClips({ clipKey }, trackedit::secs_t(dt), 0).ret.success();
    }
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    if (!muse::RealIsEqualOrMore(newStartTime, 0.0)) {
        newStartTime = 0.0;
    }

    //! TODO Not sure what this method needs to be called to change the position, will need to clarify
    clip->SetPlayStartTime(newStartTime);
    // LOGD() << "changed PlayStartTime of track: " << clipKey.trackId
    //        << " clip: " << clipKey.index
    //        << " new PlayStartTime: " << newStartTime;

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    if (completed) {
        makeRoomForClip(clipKey);
    }

    m_clipStartTimeChanged.send(clipKey, newStartTime, completed);

    return true;
}

bool Au3ClipsInteraction::changeClipsStartTime(const ClipKeyList& clipKeys, secs_t timePositionOffset, bool completed)
{
    for (const ClipKey& clipKey : clipKeys) {
        changeClipStartTime(clipKey, clipStartTime(clipKey) + timePositionOffset, false);
    }

    if (completed) {
        const muse::Ret ret = makeRoomForClips(clipKeys);
        if (!ret) {
            return false;
        }
    }

    return true;
}

bool Au3ClipsInteraction::changeClipTitle(const trackedit::ClipKey& clipKey, const muse::String& newTitle)
{
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    clip->SetName(wxFromString(newTitle));
    LOGD() << "changed name of clip: " << clipKey.itemId << ", track: " << clipKey.trackId;

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

bool Au3ClipsInteraction::changeClipPitch(const ClipKey& clipKey, int pitch)
{
    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    clip->SetCentShift(pitch);
    LOGD() << "changed pitch of clip: " << clipKey.itemId << ", track: " << clipKey.trackId << ", pitch: " << pitch;

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

bool Au3ClipsInteraction::resetClipPitch(const ClipKey& clipKey)
{
    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    clip->SetCentShift(0);
    LOGD() << "reseted pitch of clip: " << clipKey.itemId << ", track: " << clipKey.trackId;

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

bool Au3ClipsInteraction::changeClipSpeed(const ClipKey& clipKey, double speed)
{
    return doChangeClipSpeed(clipKey, speed);
}

bool Au3ClipsInteraction::resetClipSpeed(const ClipKey& clipKey)
{
    return doChangeClipSpeed(clipKey, 1);
}

bool Au3ClipsInteraction::changeClipColor(const ClipKey& clipKey, ClipColorIndex colorIndex)
{
    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    clip->SetColorIndex(colorIndex);

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

bool Au3ClipsInteraction::changeClipFades(const ClipKey& clipKey, const std::function<void(ClipFades&)>& change)
{
    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    change(ClipFades::Get(*clip));

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

// a fade pushes the other one back when it runs into it
bool Au3ClipsInteraction::changeClipFadeIn(const ClipKey& clipKey, secs_t duration)
{
    return changeClipFades(clipKey, [duration](ClipFades& fades) {
        fades.setFadeIn(duration.to_double());
    });
}

bool Au3ClipsInteraction::changeClipFadeOut(const ClipKey& clipKey, secs_t duration)
{
    return changeClipFades(clipKey, [duration](ClipFades& fades) {
        fades.setFadeOut(duration.to_double());
    });
}

bool Au3ClipsInteraction::changeClipFadeInType(const ClipKey& clipKey, FadeType type)
{
    return changeClipFades(clipKey, [type](ClipFades& fades) {
        fades.setFadeInType(au3FadeType(type));
    });
}

bool Au3ClipsInteraction::changeClipFadeOutType(const ClipKey& clipKey, FadeType type)
{
    return changeClipFades(clipKey, [type](ClipFades& fades) {
        fades.setFadeOutType(au3FadeType(type));
    });
}

bool Au3ClipsInteraction::changeClipOptimizeForVoice(const ClipKey& clipKey, bool optimize)
{
    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    clip->SetPitchAndSpeedPreset(optimize ? PitchAndSpeedPreset::OptimizeForVoice : PitchAndSpeedPreset::Default);
    LOGD() << "changed optimize for voice of clip: " << clipKey.itemId << ", track: " << clipKey.trackId << ", optimize: " << optimize;

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

bool Au3ClipsInteraction::renderClipPitchAndSpeed(const ClipKey& clipKey)
{
    interactive()->showProgress(muse::trc("trackedit", "Rendering pitch and speed…"), m_progress);
    m_progress.start();

    muse::ProgressResult result;

    DEFER {
        m_progress.finish(result);
    };

    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    auto progressCallBack = [this](double progressFraction) {
        if (m_progress.isCanceled()) {
            throw std::runtime_error("");
        }
        if (m_progress.progress(progressFraction * 1000, 1000, "")) {
            QCoreApplication::processEvents();
        }
    };

    try {
        waveTrack->ApplyPitchAndSpeed({ { clip->GetPlayStartTime(), clip->GetPlayEndTime() } }, progressCallBack);
    } catch (const std::runtime_error&) {
        result = muse::ProgressResult::make_ret(muse::Ret::Code::Cancel);
        return false;
    }

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));         //! todo: replace with onClipChanged

    return true;
}

ITrackDataPtr Au3ClipsInteraction::cutClip(const ClipKey& clipKey)
{
    if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
        if (!span) {
            return nullptr;
        }
        const trackedit::Clip domClip = DomConverter::clip(midiTrack, span);
        const double s = span->startTime, e = span->endTime();
        auto cutTrack = midiTrack->Cut(s, e, false);
        midiTrack->RemoveClipSpanById(clipKey.itemId);
        midiTrack->EnsureClipSpans();

        trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        if (prj) {
            prj->notifyAboutClipRemoved(domClip);
            prj->notifyAboutTrackChanged(DomConverter::track(midiTrack));
        }
        return std::make_shared<Au3TrackData>(std::move(cutTrack));
    }

    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return nullptr;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return nullptr;
    }

    constexpr bool moveClips = true;
    auto track = waveTrack->Cut(clip->Start(), clip->End(), moveClips);
    const auto data = std::make_shared<Au3TrackData>(std::move(track));

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipRemoved(DomConverter::clip(waveTrack, clip.get()));
    prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));

    return data;
}

ITrackDataPtr Au3ClipsInteraction::copyClip(const ClipKey& clipKey)
{
    if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
        if (!span) {
            return nullptr;
        }
        auto trackCopy = midiTrack->Copy(span->startTime, span->endTime());
        return std::make_shared<Au3TrackData>(std::move(trackCopy));
    }

    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return nullptr;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return nullptr;
    }

    auto track = waveTrack->Copy(clip->Start(), clip->End());
    return std::make_shared<Au3TrackData>(std::move(track));
}

std::optional<TimeSpan> Au3ClipsInteraction::removeClip(const trackedit::ClipKey& clipKey)
{
    if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
        if (!span) {
            return std::nullopt;
        }
        const trackedit::Clip domClip = DomConverter::clip(midiTrack, span);
        const double s = span->startTime, e = span->endTime();
        trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        std::vector<au::trackedit::Note> removedNotes;
        for (const auto& n : midiTrack->GetNotes()) {
            if (n.clipId == clipKey.itemId || (n.clipId == 0 && n.startTime >= s - 1e-6 && n.startTime < e - 1e-6)) {
                removedNotes.push_back(DomConverter::note(midiTrack, &n));
            }
        }
        midiTrack->RemoveRegionAndNotes(clipKey.itemId);

        if (prj) {
            for (const auto& rn : removedNotes) {
                prj->notifyAboutNoteRemoved(rn);
            }
            prj->notifyAboutClipRemoved(domClip);
            prj->notifyAboutTrackChanged(DomConverter::track(midiTrack));
        }
        return TimeSpan{ s, e };
    }

    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return std::nullopt;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return std::nullopt;
    }

    const double start = clip->Start();
    const double end = clip->End();
    waveTrack->Clear(start, end, false);

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipRemoved(DomConverter::clip(waveTrack, clip.get()));
    prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));

    return TimeSpan{ start, end };
}

bool Au3ClipsInteraction::removeClips(const ClipKeyList& clipKeyList, bool moveClips)
{
    if (clipKeyList.empty()) {
        return false;
    }

    for (const auto& clipKey : clipKeyList) {
        if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(clipKey.trackId))) {
            const MidiClipSpan* span = midiTrack->FindClipSpan(clipKey.itemId);
            if (!span) {
                return false;
            }
            const trackedit::Clip domClip = DomConverter::clip(midiTrack, span);
            const double s = span->startTime, e = span->endTime();
            trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
            std::vector<au::trackedit::Note> removedNotes;
            for (const auto& n : midiTrack->GetNotes()) {
                if (n.clipId == clipKey.itemId || (n.clipId == 0 && n.startTime >= s - 1e-6 && n.startTime < e - 1e-6)) {
                    removedNotes.push_back(DomConverter::note(midiTrack, &n));
                }
            }
            midiTrack->RemoveRegionAndNotes(clipKey.itemId);
            if (prj) {
                for (const auto& rn : removedNotes) {
                    prj->notifyAboutNoteRemoved(rn);
                }
                prj->notifyAboutClipRemoved(domClip);
                prj->notifyAboutTrackChanged(DomConverter::track(midiTrack));
            }
            continue;
        }
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
        IF_ASSERT_FAILED(waveTrack) {
            return false;
        }

        std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
        IF_ASSERT_FAILED(clip) {
            return false;
        }

        waveTrack->Clear(clip->Start(), clip->End(), moveClips);

        trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        prj->notifyAboutClipRemoved(DomConverter::clip(waveTrack, clip.get()));
        prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));
    }

    return true;
}

muse::RetVal<ClipKeyList> Au3ClipsInteraction::moveClips(const ClipKeyList& clipKeyList, secs_t timePositionOffset,
                                                         int trackPositionOffset)
{
    if (!clipKeyList.empty()) {
        bool allMidi = true;
        for (const auto& key : clipKeyList) {
            if (!DomAccessor::findMidiTrack(projectRef(), Au3TrackId(key.trackId))) {
                allMidi = false;
                break;
            }
        }
        if (allMidi) {
            ClipKeyList resultKeys = clipKeyList;
            if (m_busy) {
                return muse::RetVal<ClipKeyList>::make_ok(resultKeys);
            }
            m_busy = true;
            const muse::Defer defer([&] { m_busy = false; });

            double minStart = 1e18;
            for (const auto& key : clipKeyList) {
                if (Au3MidiTrack* mt = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(key.trackId))) {
                    if (const MidiClipSpan* span = mt->FindClipSpan(key.itemId)) {
                        minStart = std::min(minStart, span->startTime);
                    }
                }
            }
            const double dt = std::max(static_cast<double>(timePositionOffset), -minStart);

            if (trackPositionOffset == 0) {
                const auto prj = globalContext()->currentTrackeditProject();
                for (const auto& key : clipKeyList) {
                    if (Au3MidiTrack* mt = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(key.trackId))) {
                        const MidiClipSpan* beforeSpan = mt->FindClipSpan(key.itemId);
                        const double oldStart = beforeSpan ? beforeSpan->startTime : 0.0;
                        const double oldEnd = beforeSpan ? beforeSpan->endTime() : 0.0;
                        mt->ShiftNotesInSpan(key.itemId, dt);
                        if (prj) {
                            if (const MidiClipSpan* sp = mt->FindClipSpan(key.itemId)) {
                                prj->notifyAboutClipChanged(DomConverter::clip(mt, sp));
                            }
                            for (const auto& after : mt->GetNotes()) {
                                if (after.startTime >= oldStart + dt - 1e-6 && after.startTime < oldEnd + dt + 1e-6) {
                                    prj->notifyAboutNoteChanged(DomConverter::note(mt, &after));
                                }
                            }
                            prj->notifyAboutTrackChanged(DomConverter::track(mt));
                        }
                    }
                }
                return muse::RetVal<ClipKeyList>::make_ok(clipKeyList);
            }

            // Cross-track move between MIDI tracks
            std::vector<TrackId> midiTrackIds;
            for (auto* t : Au3TrackList::Get(projectRef()).Any<Au3MidiTrack>()) {
                midiTrackIds.push_back(t->GetId());
            }
            if (midiTrackIds.empty()) {
                return muse::RetVal<ClipKeyList>::make_ok(clipKeyList);
            }

            resultKeys.clear();
            for (const auto& key : clipKeyList) {
                auto it = std::find(midiTrackIds.begin(), midiTrackIds.end(), key.trackId);
                if (it == midiTrackIds.end()) {
                    resultKeys.push_back(key);
                    continue;
                }
                const int srcIdx = static_cast<int>(std::distance(midiTrackIds.begin(), it));
                const int dstIdx = std::clamp(srcIdx + trackPositionOffset, 0, static_cast<int>(midiTrackIds.size()) - 1);
                Au3MidiTrack* srcTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(key.trackId));
                Au3MidiTrack* dstTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(midiTrackIds[dstIdx]));
                const MidiClipSpan* span = srcTrack ? srcTrack->FindClipSpan(key.itemId) : nullptr;
                if (!srcTrack || !dstTrack || !span) {
                    continue;
                }
                const double s = span->startTime, e = span->endTime();
                auto cutHolder = srcTrack->Copy(s, e, true);
                srcTrack->RemoveRegionAndNotes(key.itemId);

                const double newStart = std::max(0.0, s + dt);
                dstTrack->Paste(newStart, *cutHolder, false);
                dstTrack->EnsureClipSpans();

                int64_t bestId = key.itemId;
                double bestDist = 1e18;
                for (const auto& sp : dstTrack->GetClipSpans()) {
                    const double d = std::abs(sp.startTime - newStart);
                    if (d < bestDist) {
                        bestDist = d;
                        bestId = sp.id;
                    }
                }
                resultKeys.push_back(ClipKey { dstTrack->GetId(), bestId });
            }
            {
                const auto prj = globalContext()->currentTrackeditProject();
                if (prj) {
                    for (const auto& tId : midiTrackIds) {
                        if (Au3MidiTrack* mt = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(tId))) {
                            prj->notifyAboutTrackChanged(DomConverter::track(mt));
                        }
                    }
                    for (const auto& k : resultKeys) {
                        if (Au3MidiTrack* mt = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(k.trackId))) {
                            if (const MidiClipSpan* sp = mt->FindClipSpan(k.itemId)) {
                                prj->notifyAboutClipAdded(DomConverter::clip(mt, sp));
                            }
                        }
                    }
                }
            }
            return muse::RetVal<ClipKeyList>::make_ok(resultKeys);
        }
    }

    ClipKeyList newClipKeyList = clipKeyList;

    //! NOTE: cannot start moving until previous move is handled
    if (m_busy) {
        return muse::RetVal<ClipKeyList>::make_ok(newClipKeyList);
    }
    m_busy = true;
    const muse::Defer defer([&] { m_busy = false; });

    const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();

    //! NOTE: check if offset is applicable to every clip and recalculate if needed
    std::optional<secs_t> leftmostStartTime = leftmostClipStartTime(clipKeyList);

    if (leftmostStartTime.has_value()) {
        if (muse::RealIsEqualOrLess(leftmostStartTime.value() + timePositionOffset, 0.0)) {
            timePositionOffset = -leftmostStartTime.value();
        }
    }

    changeClipsStartTime(clipKeyList, timePositionOffset, false);

    muse::Ret moveRet = muse::make_ok();
    const bool needsDownmixing = trackPositionOffset != 0
                                 && moveSelectedClipsUpOrDown(newClipKeyList, trackPositionOffset, moveRet) == NeedsDownmixing::Yes;
    if (!moveRet) {
        return muse::RetVal<ClipKeyList>::make_ret(moveRet);
    }

    const muse::Ret makeRoomRet = makeRoomForClips(newClipKeyList);
    if (!makeRoomRet) {
        return muse::RetVal<ClipKeyList>::make_ret(makeRoomRet);
    }

    if (needsDownmixing && !userIsOkWithDownmixing()) {
        return muse::RetVal<ClipKeyList>::make_ret(make_ret(Err::DownmixingIsNotAllowed));
    }

    // Selection can still refer to the source tracks when a preview is committed in one call.
    std::set<TrackId> destinationTracks;
    for (const ClipKey& key : newClipKeyList) {
        destinationTracks.insert(key.trackId);
    }
    std::vector<Au3WaveTrack*> tracksToConvert;
    for (const TrackId trackId : destinationTracks) {
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(trackId));
        IF_ASSERT_FAILED(waveTrack) {
            return muse::RetVal<ClipKeyList>::make_ret(make_ret(Err::TrackNotFound));
        }
        const auto& clips = waveTrack->Intervals();
        if (std::any_of(clips.begin(), clips.end(), [waveTrack](const auto& clip) {
            return clip->NChannels() != waveTrack->NChannels();
        })) {
            tracksToConvert.push_back(waveTrack);
        }
    }
    if (tracksToConvert.empty()) {
        return muse::RetVal<ClipKeyList>::make_ok(newClipKeyList);
    }

    muse::RetVal<ClipKeyList> result;
    result.ret = utils::withProgress(*interactive(), mixingDownToMonoLabel, [&](utils::ProgressCb progressCb, utils::CancelCb cancelCb)
    {
        std::vector<std::pair<WaveTrack*, std::shared_ptr<WaveTrack> > > toReplace;
        for (Au3WaveTrack* waveTrack : tracksToConvert) {
            const auto copy = std::static_pointer_cast<WaveTrack>(waveTrack->Duplicate(::Track::DuplicateOptions {}.Backup()));
            if (copy->FixClipChannels(progressCb, cancelCb)) {
                toReplace.emplace_back(waveTrack, copy);
            } else {
                return false;
            }
        }
        for (const auto& [oldOne, newOne] : toReplace) {
            utils::exchangeTrack(Au3TrackList::Get(projectRef()), *oldOne, *newOne);
            prj->notifyAboutTrackChanged(DomConverter::track(newOne.get()));
        }
        return true;
    });

    if (result.ret) {
        result.val = newClipKeyList;
    }

    return result;
}

bool Au3ClipsInteraction::splitClipsAtSilences(const ClipKeyList& clipKeyList)
{
    for (const auto& clipKey : clipKeyList) {
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
        IF_ASSERT_FAILED(waveTrack) {
            continue;
        }

        std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
        IF_ASSERT_FAILED(clip) {
            continue;
        }

        trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        utils::executeAndNotifyAboutChangedClips(prj, clipKey.trackId, [&] {
            waveTrack->Disjoin(clip->Start(), clip->End());
        });
        prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));
    }

    return true;
}

bool Au3ClipsInteraction::splitClipsIntoNewTracks(const ClipKeyList& clipKeyList)
{
    std::map<TrackId, std::vector<ClipKey> > clipsPerTrack;
    for (const auto& clipKey : clipKeyList) {
        clipsPerTrack[clipKey.trackId].push_back(clipKey);
    }

    for (const auto& [trackId, clips] : clipsPerTrack) {
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(trackId));
        IF_ASSERT_FAILED(waveTrack) {
            continue;
        }

        auto& trackFactory = WaveTrackFactory::Get(projectRef());
        auto& pSampleBlockFactory = trackFactory.GetSampleBlockFactory();
        auto newTrack = WaveTrackUtilities::EmptyCopy(*waveTrack, WaveTrackUtilities::RealtimeEffectsCopy::Deep, pSampleBlockFactory);
        auto& projectTracks = Au3TrackList::Get(projectRef());

        trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        utils::executeAndNotifyAboutChangedClips(prj, trackId, [&] {
            for (const auto& clipKey : clips) {
                std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
                IF_ASSERT_FAILED(clip) {
                    continue;
                }

                newTrack->InsertInterval(waveTrack->CopyClip(*clip, true), false);
                waveTrack->SplitDelete(clip->Start(), clip->End());
            }
        });
        prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));

        projectTracks.Add(newTrack);
        prj->notifyAboutTrackAdded(DomConverter::track(newTrack.get()));
        for (const auto& clip : prj->clipList(newTrack->GetId())) {
            prj->notifyAboutClipAdded(clip);
        }
    }

    return true;
}

bool Au3ClipsInteraction::duplicateClip(const ClipKey& clipKey)
{
    return duplicateClips({ clipKey });
}

bool Au3ClipsInteraction::duplicateClips(const ClipKeyList& clipKeyList)
{
    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return false;
    }

    //Get list of tracks in order by the UI position
    trackedit::TrackIdList tracks = prj->trackIdList();

    //Get a set of the tracks we want copy content from
    std::set<TrackId> selectedTracks;
    std::transform(clipKeyList.begin(), clipKeyList.end(), std::inserter(selectedTracks,
                                                                         selectedTracks.begin()), [](const ClipKey& clipKey) {
        return clipKey.trackId;
    });
    if (selectedTracks.empty()) {
        return false;
    }

    //Get only the selected tracks but keeping the UI order
    std::vector<Au3WaveTrack*> waveTracks;
    for (auto trackId : tracks) {
        if (selectedTracks.find(trackId) != selectedTracks.end()) {
            auto waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(trackId));
            if (waveTrack) {
                waveTracks.push_back(waveTrack);
            }
        }
    }

    auto& projectTracks = Au3TrackList::Get(projectRef());
    auto& trackFactory = WaveTrackFactory::Get(projectRef());
    auto& pSampleBlockFactory = trackFactory.GetSampleBlockFactory();

    std::vector<std::shared_ptr<Au3WaveTrack> > newTracks;
    newTracks.reserve(waveTracks.size());

    for (const auto& track : waveTracks) {
        auto newTrack = WaveTrackUtilities::EmptyCopy(*track, WaveTrackUtilities::RealtimeEffectsCopy::Deep, pSampleBlockFactory);

        std::vector<ClipKey> clipsToDuplicate;
        std::copy_if(clipKeyList.begin(), clipKeyList.end(), std::back_inserter(clipsToDuplicate), [track](const ClipKey& clipKey) {
            return clipKey.trackId == track->GetId();
        });

        for (const auto& clipKey : clipsToDuplicate) {
            std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(track, clipKey.itemId);

            IF_ASSERT_FAILED(clip) {
                continue;
            }

            newTrack->InsertInterval(track->CopyClip(*clip, true), false);
        }
        newTracks.push_back(newTrack);
    }

    std::vector<Au3Track*> copies;
    copies.reserve(newTracks.size());
    for (const auto& newTrack : newTracks) {
        copies.push_back(newTrack.get());
    }
    utils::remapCopiedItemGroups(*prj, projectTracks, copies);

    for (const auto& newTrack : newTracks) {
        projectTracks.Add(newTrack);
        prj->notifyAboutTrackAdded(DomConverter::track(newTrack.get()));
        for (const auto& clip : prj->clipList(newTrack->GetId())) {
            prj->notifyAboutClipAdded(clip);
        }
    }

    return true;
}

ITrackDataPtr Au3ClipsInteraction::clipSplitCut(const ClipKey& clipKey)
{
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return nullptr;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return nullptr;
    }

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();

    std::shared_ptr<Au3TrackData> data;
    utils::executeAndNotifyAboutChangedClips(prj, clipKey.trackId, [&] {
        auto track = waveTrack->SplitCut(clip->Start(), clip->End());
        data = std::make_shared<Au3TrackData>(std::move(track));
    });
    prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));

    return data;
}

bool Au3ClipsInteraction::clipSplitDelete(const ClipKey& clipKey)
{
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    utils::executeAndNotifyAboutChangedClips(prj, clipKey.trackId, [&] {
        waveTrack->SplitDelete(clip->Start(), clip->End());
    });
    prj->notifyAboutTrackChanged(DomConverter::track(waveTrack));

    return true;
}

std::optional<secs_t> Au3ClipsInteraction::trimClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration,
                                                         bool completed)
{
    secs_t adjustedDelta = clampLeftTrimDelta(clipKeyList, deltaSec, minClipDuration);

    //! NOTE: don't be tempted to early return if delta is 0.0 or by any other reason:
    //! we still need to trigger cannibalistic clip behaviour and save project state
    //! to the history so this function has to execute till the end
    return applyClipEdit(clipKeyList, completed, [adjustedDelta, minClipDuration](Au3WaveClip& clip) -> std::optional<secs_t> {
        ClipFades::Get(clip).setDraggingSide(::ClipSide::Left);
        const double trimBefore = clip.GetTrimLeft();
        const double startBefore = clip.GetPlayStartTime();
        const double sequenceStart = clip.GetSequenceStartTime();
        const double target = startBefore + adjustedDelta;
        trimToNearestEdge(clip, target, sequenceStart + wholeSamples(clip, target - sequenceStart), minClipDuration.to_double(),
                          [&clip, sequenceStart](double to) { clip.TrimLeftTo(std::max(to, sequenceStart)); },
                          [&clip]() { return clip.GetPlayStartTime(); });
        if (clip.GetTrimLeft() == trimBefore) {
            return std::nullopt;
        }
        return clip.GetPlayStartTime() - startBefore;
    });
}

std::optional<secs_t> Au3ClipsInteraction::trimClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration,
                                                          bool completed)
{
    secs_t adjustedDelta = clampRightTrimDelta(clipKeyList, deltaSec, minClipDuration);

    //! NOTE: don't be tempted to early return if delta is 0.0 or by any other reason:
    //! we still need to trigger cannibalistic clip behaviour and save project state
    //! to the history so this function has to execute till the end
    return applyClipEdit(clipKeyList, completed, [adjustedDelta, minClipDuration](Au3WaveClip& clip) -> std::optional<secs_t> {
        ClipFades::Get(clip).setDraggingSide(::ClipSide::Right);
        const double trimBefore = clip.GetTrimRight();
        const double endBefore = clip.GetPlayEndTime();
        const double sequenceEnd = clip.SnapToTrackSample(clip.GetSequenceEndTime());
        const double target = endBefore - adjustedDelta;
        trimToNearestEdge(clip, target, sequenceEnd - wholeSamples(clip, sequenceEnd - target), minClipDuration.to_double(),
                          [&clip](double to) { clip.TrimRightTo(to); }, [&clip]() { return clip.GetPlayEndTime(); });
        if (clip.GetTrimRight() == trimBefore) {
            return std::nullopt;
        }
        return clip.GetPlayEndTime() - endBefore;
    });
}

std::optional<secs_t> Au3ClipsInteraction::leftmostClipStartTime(const ClipKeyList& clipKeys) const
{
    std::optional<secs_t> leftmostStartTime;
    for (const auto& selectedClip : clipKeys) {
        double t = 0.0;
        if (Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(projectRef(), Au3TrackId(selectedClip.trackId))) {
            const MidiClipSpan* span = midiTrack->FindClipSpan(selectedClip.itemId);
            if (!span) {
                continue;
            }
            t = span->startTime;
        } else if (Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(selectedClip.trackId))) {
            std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, selectedClip.itemId);
            if (!clip) {
                continue;
            }
            t = clip->GetPlayStartTime();
        } else {
            continue;
        }

        if (!leftmostStartTime.has_value() || !muse::RealIsEqualOrMore(t, leftmostStartTime.value())) {
            leftmostStartTime = t;
        }
    }

    return leftmostStartTime;
}

muse::Ret Au3ClipsInteraction::makeRoomForClip(const ClipKey& clipKey)
{
    const muse::Ret ret = doMakeRoomForClip(clipKey);
    if (!ret) {
        return ret;
    }

    IF_ASSERT_FAILED(noPlayRegionsOverlap(clipKey.trackId)) {
        return make_ret(trackedit::Err::UnknownError);
    }

    return muse::make_ret(muse::Ret::Code::Ok);
}

muse::Ret Au3ClipsInteraction::makeRoomForClips(const ClipKeyList& clipKeys)
{
    TrackIdList affectedTrackIds;
    for (const ClipKey& clipKey : clipKeys) {
        const muse::Ret ret = doMakeRoomForClip(clipKey);
        if (!ret) {
            return ret;
        }
        if (!muse::contains(affectedTrackIds, clipKey.trackId)) {
            affectedTrackIds.push_back(clipKey.trackId);
        }
    }

    for (const TrackId& trackId : affectedTrackIds) {
        IF_ASSERT_FAILED(noPlayRegionsOverlap(trackId)) {
            return make_ret(trackedit::Err::UnknownError);
        }
    }

    return muse::make_ret(muse::Ret::Code::Ok);
}

muse::Ret Au3ClipsInteraction::doMakeRoomForClip(const ClipKey& clipKey)
{
    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();

    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return make_ret(trackedit::Err::TrackNotFound);
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return make_ret(trackedit::Err::ClipNotFound);
    }

    std::list<std::shared_ptr<WaveClip> > clips = DomAccessor::waveClipsAsList(waveTrack);

    clips.sort([](const std::shared_ptr<WaveClip>& c1, const std::shared_ptr<WaveClip>& c2) {
        return c1->GetPlayStartTime() < c2->GetPlayStartTime();
    });

    for (const auto& otherClip : clips) {
        if (clip == otherClip) {
            //! NOTE do not modify the clip the action was taken on
            continue;
        }

        utils::trimOrDeleteOverlapping(prj, waveTrack, clip->GetPlayStartTime(), clip->GetPlayEndTime(), otherClip);
    }

    return muse::make_ret(muse::Ret::Code::Ok);
}

bool Au3ClipsInteraction::noPlayRegionsOverlap(const trackedit::TrackId& trackId) const
{
    const Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(trackId));
    return !waveTrack || waveTrack->NoPlayRegionsOverlap();
}

ClipKeyList Au3ClipsInteraction::clipsOnTrack(const TrackId trackId)
{
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(trackId));

    IF_ASSERT_FAILED(waveTrack) {
        return {};
    }

    std::list<std::shared_ptr<WaveClip> > clips = DomAccessor::waveClipsAsList(waveTrack);

    ClipKeyList result;
    for (const auto& clip : clips) {
        result.push_back(ClipKey(trackId, clip->GetId()));
    }

    return result;
}

bool Au3ClipsInteraction::toggleStretchToMatchProjectTempo(const ClipKey& clipKey)
{
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    clip->SetStretchToMatchProjectTempo(!clip->GetStretchToMatchProjectTempo());
    globalContext()->currentTrackeditProject()->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

int64_t Au3ClipsInteraction::clipGroupId(const ClipKey& clipKey) const
{
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    if (!waveTrack) {
        return -1;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    if (!clip) {
        return -1;
    }

    return clip->GetGroupId();
}

void Au3ClipsInteraction::setClipGroupId(const ClipKey& clipKey, int64_t id)
{
    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return;
    }

    std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return;
    }

    clip->SetGroupId(id);

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));
}

ClipKeyList Au3ClipsInteraction::clipsInGroup(int64_t id) const
{
    ClipKeyList clips;
    if (id == -1) {
        return clips;
    }

    for (const Au3Track* track : Au3TrackList::Get(projectRef())) {
        const auto waveTrack = dynamic_cast<const Au3WaveTrack*>(track);
        if (!waveTrack) {
            continue;
        }

        for (const auto& clip : waveTrack->Intervals()) {
            if (clip->GetGroupId() == id) {
                clips.push_back(ClipKey { waveTrack->GetId(), clip->GetId() });
            }
        }
    }

    return clips;
}

NeedsDownmixing Au3ClipsInteraction::moveSelectedClipsUpOrDown(ClipKeyList& clipKeyList, int offset, muse::Ret& ret)
{
    // We create a temporary copy, from which we remove the moving clips.
    // This will help us decide whether the track can be toggled stereo or if it's the clips that should be converted.
    // Also, it feels better to do all the magic on some floating track list and, if all goes well, replace the original
    // with the modified copy, then sending the appropriate signals.

    IF_ASSERT_FAILED(offset != 0) {
        return NeedsDownmixing::No;
    }

    const auto& orig = ::TrackList::Get(projectRef());
    // Shallow-copies wave data, no worries.
    const auto copy = orig.Duplicate();
    const auto prj = globalContext()->currentTrackeditProject();

    // Make sure clips aren't dragged past the topmost track:
    if (offset < 0 && std::any_of(clipKeyList.begin(), clipKeyList.end(), [&](const ClipKey& clip) {
        return utils::getTrackIndex(orig, clip.trackId) == 0;
    })) {
        return NeedsDownmixing::No;
    }

    const NeedsDownmixing needsDownmixing = utils::moveClipsVertically(offset, orig,
                                                                       *copy, clipKeyList);

    // A moved clip keeps the rate of its source track: convert it before the original is changed
    std::vector<std::pair<std::shared_ptr<Au3WaveClip>, int> > clipsToResample;
    for (Au3Track* track : *copy) {
        Au3WaveTrack* waveTrack = dynamic_cast<Au3WaveTrack*>(track);
        if (!waveTrack) {
            continue;
        }
        for (const ClipKey& clipKey : clipKeyList) {
            const std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
            if (clip && clip->GetRate() != waveTrack->GetRate()) {
                clipsToResample.emplace_back(clip, static_cast<int>(waveTrack->GetRate()));
            }
        }
    }
    ret = utils::resampleClips(*interactive(), clipsToResample);
    if (!ret) {
        return NeedsDownmixing::No;
    }

    // Now we can update the original with the modified copy.
    auto& mutOrig = const_cast<au3::Au3TrackList&>(orig);

    // Consume the tracks one by one.
    while (!copy->empty()) {
        Au3Track* const newTrack = *copy->begin();
        const Au3WaveTrack* const newWaveTrack = dynamic_cast<Au3WaveTrack*>(newTrack);

        if (!newWaveTrack) {
            // Not a wave track - not interested.
            copy->Remove(*newTrack);
            continue;
        }

        Au3WaveTrack* origWaveTrack = utils::getWaveTrack(mutOrig, newTrack->GetId());

        if (!origWaveTrack) {
            // This must be a new track created 'cos the user dragged clips down.
            assert(offset > 0);
            origWaveTrack = utils::appendWaveTrack(mutOrig, newWaveTrack->NChannels());
            prj->notifyAboutTrackAdded(DomConverter::track(origWaveTrack));
        }

        if (utils::clipIdSetsAreEqual(*origWaveTrack, *newWaveTrack)) {
            // No difference here, the tracks were untouched. Do not do anything to avoid unnecessary UI refresh.
            copy->Remove(*newTrack);
            continue;
        }

        // Default case: a clip from this track was either added or removed.

        const auto wasToggled = origWaveTrack->NChannels() != newWaveTrack->NChannels();
        const auto rateChanged = origWaveTrack->GetRate() != newWaveTrack->GetRate();
        const auto trackId = origWaveTrack->GetId();
        const auto clipsBefore = prj->clipList(trackId);
        // Careful, this decreases the `origWaveTrack` ref count.
        mutOrig.ReplaceOne(*origWaveTrack, std::move(*copy));
        if (wasToggled || rateChanged) {
            prj->trackChanged().send(DomConverter::track(newWaveTrack));
        } else {
            // Minimize the amount of UI refresh needed.
            const auto clipsAfter = prj->clipList(trackId);
            const auto removedClips = utils::clipSetDifference(clipsBefore, clipsAfter);
            for (const Clip* clip : removedClips) {
                prj->notifyAboutClipRemoved(*clip);
            }
            const auto addedClips = utils::clipSetDifference(clipsAfter, clipsBefore);
            for (const Clip* clip : addedClips) {
                prj->notifyAboutClipAdded(*clip);
            }
        }
    }

    // The selected clips were moved up or down, so we need to update their track IDs.
    // Search in the updated mutOrig (original track list that now has the moved clips)
    for (auto& clipKey : clipKeyList) {
        // Find which WaveTrack in mutOrig contains this clip
        Au3WaveTrack* newTrack = nullptr;
        for (auto track : mutOrig) {
            Au3WaveTrack* waveTrack = dynamic_cast<Au3WaveTrack*>(track);
            if (waveTrack) {
                // Check if this track contains the clip
                if (au3::DomAccessor::findWaveClip(waveTrack, clipKey.itemId)) {
                    newTrack = waveTrack;
                    break;
                }
            }
        }

        if (newTrack) {
            clipKey.trackId = newTrack->GetId();
        }
    }

    return needsDownmixing;
}

std::optional<secs_t> Au3ClipsInteraction::shortestClipDuration(const ClipKeyList& clipKeys) const
{
    std::optional<secs_t> shortestClipDuration;
    for (const auto& selectedClip : clipKeys) {
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(selectedClip.trackId));
        IF_ASSERT_FAILED(waveTrack) {
            continue;
        }

        std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, selectedClip.itemId);
        IF_ASSERT_FAILED(clip) {
            continue;
        }
        if (!shortestClipDuration.has_value() || !muse::RealIsEqualOrMore(clip->GetPlayDuration(), shortestClipDuration.value())) {
            shortestClipDuration = clip->GetPlayDuration();
        }
    }

    return shortestClipDuration;
}

double Au3ClipsInteraction::smallestTrim(const ClipKeyList& clipKeys, bool left) const
{
    double smallest = std::numeric_limits<double>::max();
    for (const auto& selectedClip : clipKeys) {
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(selectedClip.trackId));
        IF_ASSERT_FAILED(waveTrack) {
            continue;
        }

        std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, selectedClip.itemId);
        IF_ASSERT_FAILED(clip) {
            continue;
        }
        smallest = std::min(smallest, left ? clip->GetTrimLeft() : clip->GetTrimRight());
    }

    return smallest;
}

ClipKeyList Au3ClipsInteraction::determineClipsForInteraction(const ClipKey& clipKey) const
{
    if (!muse::contains(selectionController()->selectedClips(), clipKey)) {
        //! NOTE: hover handle single clip trim
        return ClipKeyList{ clipKey };
    } else {
        return selectionController()->selectedClips();
    }
}

secs_t Au3ClipsInteraction::clampLeftTrimDelta(const ClipKeyList& clipKeys,
                                               secs_t deltaSec,
                                               secs_t minClipDuration) const
{
    if (clipKeys.size() == 1) {
        //! NOTE hover handle single clip trim
        ClipKey selectedClip = clipKeys.front();
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(selectedClip.trackId));
        IF_ASSERT_FAILED(waveTrack) {
            return 0.0;
        }

        std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, selectedClip.itemId);
        IF_ASSERT_FAILED(clip) {
            return 0.0;
        }

        if (muse::RealIsEqualOrLess(deltaSec, 0.0) && muse::is_equal(clip->GetTrimLeft(), 0.0)) {
            //! NOTE: clip is fully untrimmed
            return 0.0;
        }
    } else {
        //! NOTE: handle multi-clip trim
        //! NOTE: check if trim delta is applicable to every clip
        std::optional<secs_t> duration = shortestClipDuration(clipKeys);

        if (!duration.has_value()) {
            return 0.0;
        }

        if (!muse::RealIsEqualOrMore(duration.value() - deltaSec, minClipDuration)) {
            return duration.value() - minClipDuration;
        }

        if (!muse::RealIsEqualOrLess(deltaSec, duration.value())) {
            return 0.0;
        }

        // un-trim all clips only as far as the clip with the least hidden audio allows
        if (deltaSec < 0.0) {
            deltaSec = std::max(deltaSec.to_double(), -smallestTrim(clipKeys, true));
        }

        //! NOTE: check that no clip in selection extends beyond its track start
        std::optional<secs_t> leftmostStartTime = selectionController()->leftMostSelectedItemStartTime();

        if (leftmostStartTime.has_value()) {
            if (muse::RealIsEqualOrLess(leftmostStartTime.value() + deltaSec, 0.0)) {
                return 0.0;
            }
        }
    }

    return deltaSec;
}

secs_t Au3ClipsInteraction::clampRightTrimDelta(const ClipKeyList& clipKeys,
                                                secs_t deltaSec,
                                                secs_t minClipDuration) const
{
    if (clipKeys.size() == 1) {
        //! NOTE hover handle single clip trim
        ClipKey selectedClip = clipKeys.front();
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(selectedClip.trackId));
        IF_ASSERT_FAILED(waveTrack) {
            return 0.0;
        }

        std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, selectedClip.itemId);
        IF_ASSERT_FAILED(clip) {
            return 0.0;
        }

        if (muse::RealIsEqualOrLess(deltaSec, 0.0) && muse::is_equal(clip->GetTrimRight(), 0.0)) {
            //! NOTE: clip is fully untrimmed
            return 0.0;
        }
    } else {
        //! NOTE: handle multi-clip trim
        //! NOTE: check if trim delta is applicable to every clip
        std::optional<secs_t> duration = shortestClipDuration(clipKeys);

        if (!duration.has_value()) {
            return 0.0;
        }

        if (!muse::RealIsEqualOrMore(duration.value() - deltaSec, minClipDuration)) {
            return duration.value() - minClipDuration;
        }

        if (!muse::RealIsEqualOrLess(deltaSec, duration.value())) {
            return 0.0;
        }

        // un-trim all clips only as far as the clip with the least hidden audio allows
        if (deltaSec < 0.0) {
            deltaSec = std::max(deltaSec.to_double(), -smallestTrim(clipKeys, false));
        }
    }

    return deltaSec;
}

secs_t Au3ClipsInteraction::clampLeftStretchDelta(const ClipKeyList& clipKeys,
                                                  secs_t deltaSec,
                                                  secs_t minClipDuration) const
{
    //! NOTE: check if stretch delta is applicable to every clip
    std::optional<secs_t> duration = shortestClipDuration(clipKeys);

    if (!duration.has_value()) {
        return 0.0;
    }

    if (!muse::RealIsEqualOrMore(duration.value() - deltaSec, minClipDuration)) {
        return duration.value() - minClipDuration;
    }

    return deltaSec;
}

secs_t Au3ClipsInteraction::clampRightStretchDelta(const ClipKeyList& clipKeys,
                                                   secs_t deltaSec,
                                                   secs_t minClipDuration) const
{
    //! NOTE: check if stretch delta is applicable to every clip
    std::optional<secs_t> duration = shortestClipDuration(clipKeys);

    if (!duration.has_value()) {
        return 0.0;
    }

    if (!muse::RealIsEqualOrMore(duration.value() - deltaSec, minClipDuration)) {
        return duration.value() - minClipDuration;
    }

    return deltaSec;
}

std::optional<secs_t> Au3ClipsInteraction::applyClipEdit(const ClipKeyList& clipKeys, bool completed,
                                                         const std::function<std::optional<secs_t>(Au3WaveClip&)>& edit)
{
    std::optional<secs_t> edgeMovementDelta;
    const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    for (const auto& selectedClip : clipKeys) {
        Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(selectedClip.trackId));
        IF_ASSERT_FAILED(waveTrack) {
            return std::nullopt;
        }

        std::shared_ptr<Au3WaveClip> clip = DomAccessor::findWaveClip(waveTrack, selectedClip.itemId);
        if (!clip) {
            //! NOTE: a sibling clip in this batch may have been removed by makeRoomForClip
            //! (case: one stretched clip grows to fully contain another). Skip gracefully.
            continue;
        }

        const std::optional<secs_t> clipEdgeMovementDelta = edit(*clip);
        if (!edgeMovementDelta) {
            edgeMovementDelta = clipEdgeMovementDelta;
        }

        prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

        //! NOTE: make room AFTER the edit: overlapping clips are admitted as a transient
        //! state, but must be "de-overlapped" once the edit is complete.
        if (completed) {
            makeRoomForClip(selectedClip);
        }

        clipGainInteraction()->clipGainChanged().send(selectedClip, completed);
    }

    return edgeMovementDelta;
}

std::optional<secs_t> Au3ClipsInteraction::stretchClipsLeft(const ClipKeyList& clipKeys, secs_t deltaSec, secs_t minClipDuration,
                                                            bool completed)
{
    const secs_t adjustedDelta = clampLeftStretchDelta(clipKeys, deltaSec, minClipDuration);
    return applyClipEdit(clipKeys, completed, [adjustedDelta](Au3WaveClip& clip) -> std::optional<secs_t> {
        ClipFades::Get(clip).setDraggingSide(::ClipSide::Left);
        const double end = clip.GetPlayEndTime();
        const double startBefore = clip.GetPlayStartTime();
        const double target = clip.SnapToTrackSample(startBefore + adjustedDelta.to_double());
        const double duration = unroundedDuration(clip);
        if (target >= end || duration <= 0.0 || target == startBefore) {
            return std::nullopt;
        }

        // Stretched from the start and shifted back, so that both edges land exactly on samples
        clip.StretchBy((end - target) / duration);
        clip.ShiftBy(target - clip.GetPlayStartTime());
        return clip.GetPlayStartTime() - startBefore;
    });
}

std::optional<secs_t> Au3ClipsInteraction::stretchClipsRight(const ClipKeyList& clipKeys, secs_t deltaSec, secs_t minClipDuration,
                                                             bool completed)
{
    const secs_t adjustedDelta = clampRightStretchDelta(clipKeys, deltaSec, minClipDuration);
    return applyClipEdit(clipKeys, completed, [adjustedDelta](Au3WaveClip& clip) -> std::optional<secs_t> {
        ClipFades::Get(clip).setDraggingSide(::ClipSide::Right);
        const double start = clip.GetPlayStartTime();
        const double endBefore = clip.GetPlayEndTime();
        const double target = clip.SnapToTrackSample(endBefore - adjustedDelta.to_double());
        const double duration = unroundedDuration(clip);
        if (target <= start || duration <= 0.0 || target == endBefore) {
            return std::nullopt;
        }

        clip.StretchBy((target - start) / duration);
        return clip.GetPlayEndTime() - endBefore;
    });
}

bool Au3ClipsInteraction::doChangeClipSpeed(const ClipKey& clipKey, double speed)
{
    WaveTrack* waveTrack = DomAccessor::findWaveTrack(projectRef(), ::TrackId(clipKey.trackId));
    IF_ASSERT_FAILED(waveTrack) {
        return false;
    }

    std::shared_ptr<WaveClip> clip = DomAccessor::findWaveClip(waveTrack, clipKey.itemId);
    IF_ASSERT_FAILED(clip) {
        return false;
    }

    TimeStretching::SetClipStretchRatio(*clip, speed);
    makeRoomForClip(clipKey);

    LOGD() << "changed speed of clip: " << clipKey.itemId << ", track: " << clipKey.trackId;

    trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    prj->notifyAboutClipChanged(DomConverter::clip(waveTrack, clip.get()));

    return true;
}

muse::Progress Au3ClipsInteraction::progress() const
{
    return m_progress;
}

// ========== Helper methods (TODO: consider refactoring) ==========

bool Au3ClipsInteraction::clipTransferNeedsDownmixing(const std::vector<ITrackDataPtr>& srcTracks,
                                                      const TrackIdList& dstTracks) const
{
    IF_ASSERT_FAILED(srcTracks.size() >= dstTracks.size()) {
        return false;
    }

    for (size_t i = 0; i < dstTracks.size(); ++i) {
        auto au3TrackData = std::dynamic_pointer_cast<Au3TrackData>(srcTracks.at(i));
        if (!au3TrackData) {
            continue;
        }

        const auto srcTrack = std::static_pointer_cast<Au3WaveTrack>(au3TrackData->track());
        const auto dstTrack = DomAccessor::findWaveTrack(projectRef(), Au3TrackId(dstTracks[i]));
        if (!dstTrack || dstTrack->IsEmpty()) {
            continue;
        }

        if (srcTrack->NChannels() == 2 && dstTrack->NChannels() == 1) {
            return true;
        }
    }
    return false;
}

bool Au3ClipsInteraction::userIsOkWithDownmixing() const
{
    if (!configuration()->askBeforeConvertingToMonoOrStereo()) {
        return true;
    }

    const std::string title = muse::trc("trackedit", "Mix down to mono");
    const std::string body = muse::trc("trackedit",
                                       "This action requires one or more clips to be converted to mono. Would you like to proceed?");

    const muse::IInteractive::Result result = interactive()->warningSync(title, body, interactive()->buttonDataList({
        muse::IInteractive::Button::Cancel,
        muse::IInteractive::Button::Yes
    }), int(muse::IInteractive::Button::Cancel),
                                                                         muse::IInteractive::Option::WithIcon | muse::IInteractive::Option::WithDontShowAgainCheckBox,
                                                                         title);

    if (!result.showAgain()) {
        configuration()->setAskBeforeConvertingToMonoOrStereo(false);
    }

    if (result.standardButton() == muse::IInteractive::Button::Cancel) {
        configuration()->setAskBeforeConvertingToMonoOrStereo(true);
        return false;
    }

    return result.standardButton() == muse::IInteractive::Button::Yes;
}
