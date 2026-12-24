#include "domconverter.h"

#include <algorithm>

#include "au3-label-track/LabelTrack.h"
#include "au3-midi-track/MidiTrack.h"
#include "au3-clip-processing/ClipFades.h"
#include "au3-time-track/TimeTrack.h"
#include "au3-track/Track.h"
#include "au3-wave-track/WaveClip.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3types.h"
#include "trackcolor.h"

#include "wxtypes_convert.h"

#include "../au3types.h"

using namespace au::au3;

namespace {
au::trackedit::TrackType trackType(const Au3Track* track)
{
    if (dynamic_cast<const LabelTrack*>(track)) {
        return au::trackedit::TrackType::Label;
    }

    if (dynamic_cast<const MidiTrack*>(track)) {
        return au::trackedit::TrackType::Midi;
    }

    if (dynamic_cast<const TimeTrack*>(track)) {
        return au::trackedit::TrackType::Undefined;
    }

    switch (track->NChannels()) {
    case 1:
        return au::trackedit::TrackType::Mono;
    case 2:
        return au::trackedit::TrackType::Stereo;
    default:
        break;
    }

    return au::trackedit::TrackType::Undefined;
}

au::trackedit::TrackFormat trackFormat(const Au3Track* track)
{
    const WaveTrack* waveTrack = dynamic_cast<const WaveTrack*>(track);
    if (!waveTrack) {
        return au::trackedit::TrackFormat::Undefined;
    }

    switch (waveTrack->GetSampleFormat()) {
    case sampleFormat::int16Sample:
        return au::trackedit::TrackFormat::Int16;
    case sampleFormat::int24Sample:
        return au::trackedit::TrackFormat::Int24;
    case sampleFormat::floatSample:
        return au::trackedit::TrackFormat::Float32;
    default:
        return au::trackedit::TrackFormat::Undefined;
    }
}

int trackRate(const Au3Track* track)
{
    const WaveTrack* waveTrack = dynamic_cast<const WaveTrack*>(track);
    if (!waveTrack) {
        return -1;
    }
    return waveTrack->GetRate();
}

bool trackSolo(const Au3Track* track)
{
    const auto* playableTrack = dynamic_cast<const PlayableTrack*>(track);
    if (playableTrack == nullptr) {
        return false;
    }

    return playableTrack->GetSolo();
}

bool trackMute(const Au3Track* track)
{
    const auto* playableTrack = dynamic_cast<const PlayableTrack*>(track);
    if (playableTrack == nullptr) {
        return false;
    }

    return playableTrack->GetMute();
}

float trackPan(const Au3Track* track)
{
    if (const auto* waveTrack = dynamic_cast<const WaveTrack*>(track)) {
        return waveTrack->GetPan();
    }
    if (const auto* midiTrack = dynamic_cast<const MidiTrack*>(track)) {
        return midiTrack->GetPan();
    }

    return 0.0f;
}
}

namespace {
constexpr au::trackedit::FadeType fadeType(::FadeType type)
{
    switch (type) {
    case ::FadeType::Exponential:
        return au::trackedit::FadeType::Exponential;
    case ::FadeType::Logarithmic:
        return au::trackedit::FadeType::Logarithmic;
    case ::FadeType::SquareRoot:
        return au::trackedit::FadeType::SquareRoot;
    case ::FadeType::EqualPower:
        return au::trackedit::FadeType::EqualPower;
    case ::FadeType::SCurve:
        return au::trackedit::FadeType::SCurve;
    case ::FadeType::Linear:
    default:
        return au::trackedit::FadeType::Linear;
    }
}

static_assert(fadeType(ClipFades::defaultFadeType) == au::trackedit::defaultFadeType,
              "The trackedit default fade type must mirror the au3 one");
}

au::trackedit::Clip DomConverter::clip(const Au3WaveTrack* waveTrack, const Au3WaveClip* au3clip)
{
    au::trackedit::Clip clip;
    clip.key.trackId = waveTrack->GetId();
    clip.key.itemId = au3clip->GetId();
    clip.clipVersion = au3clip->GetVersion();

    clip.title = wxToString(au3clip->GetName());
    clip.startTime = au3clip->GetPlayStartTime();
    clip.endTime = au3clip->GetPlayEndTime();
    int clipColorIdx = au3clip->GetColorIndex();
    clip.isAutoColor = (clipColorIdx == trackedit::CLIP_COLOR_INDEX_NONE);
    clip.colorIndex = clip.isAutoColor ? TrackColor::Get(waveTrack).GetColorIndex() : clipColorIdx;
    clip.groupId = au3clip->GetGroupId();
    clip.stereo = au3clip->NChannels() > 1;

    clip.pitch = au3clip->GetCentShift();
    clip.speed = au3clip->GetStretchRatio();
    clip.optimizeForVoice = au3clip->GetPitchAndSpeedPreset() == PitchAndSpeedPreset::OptimizeForVoice;

    clip.stretchToMatchTempo = au3clip->GetStretchToMatchProjectTempo();

    const ClipFades& fades = ClipFades::Get(*au3clip);
    clip.fadeInDuration = fades.fadeIn();
    clip.fadeOutDuration = fades.fadeOut();
    clip.fadeInType = fadeType(fades.fadeInType());
    clip.fadeOutType = fadeType(fades.fadeOutType());

    return clip;
}

au::trackedit::Track DomConverter::track(const Au3Track* track)
{
    trackedit::Track au4t;
    au4t.id = track->GetId();
    au4t.title = wxToString(track->GetName());
    au4t.type = trackType(track);

    au4t.colorIndex = TrackColor::Get(track).GetColorIndex();
    if (au4t.colorIndex == 0) {
        TrackColor::Get(track).assignColor();
        au4t.colorIndex = TrackColor::Get(track).GetColorIndex();
    }

    au4t.format = trackFormat(track);
    au4t.rate = trackRate(track);
    au4t.solo = trackSolo(track);
    au4t.mute = trackMute(track);
    au4t.pan = trackPan(track);
    if (const auto* midiTrack = dynamic_cast<const MidiTrack*>(track)) {
        au4t.instrument = muse::String::fromStdString(midiTrack->GetInstrumentRef());
    }
    return au4t;
}

au::trackedit::Clip DomConverter::clip(const Au3MidiTrack* midiTrack, const MidiClipSpan* span)
{
    trackedit::Clip clip;
    if (!midiTrack || !span) {
        return clip;
    }
    clip.key = trackedit::ClipKey { midiTrack->GetId(), span->id };
    uint64_t contentHash = 1469598103934665603ULL;
    for (const auto& n : midiTrack->GetNotes()) {
        if (n.startTime >= span->startTime - 1e-6 && n.startTime < span->endTime() + 1e-6) {
            const uint64_t vals[4] = {
                static_cast<uint64_t>(n.pitch),
                static_cast<uint64_t>(static_cast<long long>(n.startTime * 1e6)),
                static_cast<uint64_t>(static_cast<long long>(n.duration * 1e6)),
                static_cast<uint64_t>(n.velocity)
            };
            for (uint64_t v : vals) {
                contentHash = (contentHash ^ v) * 1099511628211ULL;
            }
        }
    }
    clip.clipVersion = static_cast<int>(contentHash & 0x7fffffffULL);
    clip.title = wxToString(midiTrack->GetName());
    clip.colorIndex = TrackColor::Get(midiTrack).GetColorIndex();
    clip.isAutoColor = true;
    clip.startTime = span->startTime;
    clip.endTime = span->endTime();
    clip.stereo = false;
    return clip;
}

au::trackedit::Track DomConverter::labelTrack(const Au3LabelTrack* labelTrack)
{
    return track(labelTrack);
}

au::trackedit::Label DomConverter::label(const Au3LabelTrack* labelTrack, const Au3Label* au3label)
{
    au::trackedit::Label label;
    label.key.trackId = labelTrack->GetId();
    label.key.itemId = au3label->GetId();

    label.title = wxToString(au3label->title);
    label.startTime = au3label->getT0();
    label.endTime = au3label->getT1();
    label.lowFrequency = au3label->getLowFrequency();
    label.highFrequency = au3label->getHighFrequency();
    label.groupId = au3label->GetGroupId();

    label.colorIndex = TrackColor::Get(labelTrack).GetColorIndex();

    return label;
}

au::trackedit::Note DomConverter::note(const Au3MidiTrack* midiTrack, const Au3MidiNote* midiNote)
{
    au::trackedit::Note note;
    note.key.trackId = midiTrack->GetId();
    note.key.itemId = midiNote->id;
    note.pitch = midiNote->pitch;
    note.velocity = midiNote->velocity;
    note.startTime = midiNote->startTime;
    note.duration = midiNote->duration;
    note.channel = midiNote->channel;

    return note;
}
