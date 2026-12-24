/*
 * MIDI track implementation.
 */
#include "MidiTrack.h"
#include "InstrumentCatalog.h"
#include "fluidsynth.h"

#include <map>
#include <algorithm>
#include <cmath>
#include <cstring>
#include <fstream>
#include <set>
#include <vector>

#ifdef _MSC_VER
#pragma warning(push)
#pragma warning(disable : 4100)
#include "allegro.h"
#pragma warning(pop)
#else
#include "allegro.h"
#endif

#include "au3-project/Project.h"
#include "au3-strings/TranslatableString.h"
#include "au3-xml/XMLWriter.h"

namespace
{
constexpr int NUM_MIDI_CHANNELS = 16;
constexpr double TWO_PI = 6.283185307179586476925286766559;
constexpr float MASTER_NOTE_GAIN = 0.22f;

//! Timbre and envelope parameters for one built-in software instrument preset.
//! Harmonic weights are normalized per note at render time.


static ProjectFileIORegistry::ObjectReaderEntry readerEntry {
    "miditrack",
    MidiTrack::New
};

//! Scan an SMF file for a tempo meta event (0xFF 0x51), skipping SysEx and channel
//! messages (including running status) so data bytes cannot produce false positives.
bool smfHasTempoEvent(const wxString& fileName)
{
    std::ifstream in(fileName.mb_str(), std::ios::binary | std::ios::in);
    if (!in) {
        return false;
    }
    std::vector<uint8_t> data((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
    if (data.size() < 14 || std::memcmp(data.data(), "MThd", 4) != 0) {
        return false;
    }

    const auto readBE32 = [&data](size_t pos) -> uint32_t {
        return (static_cast<uint32_t>(data[pos]) << 24)
               | (static_cast<uint32_t>(data[pos + 1]) << 16)
               | (static_cast<uint32_t>(data[pos + 2]) << 8)
               | static_cast<uint32_t>(data[pos + 3]);
    };
    const size_t headerLen = static_cast<size_t>(readBE32(4));
    size_t chunkPos = 8 + headerLen;
    if (headerLen < 6 || chunkPos > data.size()) {
        return false;
    }

    const auto readVarLen = [&data](size_t& pos, size_t end, uint32_t& value) -> bool {
        value = 0;
        for (int i = 0; i < 4; ++i) {
            if (pos >= end) {
                return false;
            }
            const uint8_t byte = data[pos++];
            value = (value << 7) | (byte & 0x7F);
            if ((byte & 0x80) == 0) {
                return true;
            }
        }
        return false;
    };

    while (chunkPos + 8 <= data.size()) {
        if (std::memcmp(data.data() + chunkPos, "MTrk", 4) != 0) {
            break;
        }
        const size_t chunkLen = static_cast<size_t>(readBE32(chunkPos + 4));
        size_t pos = chunkPos + 8;
        const size_t end = std::min(data.size(), pos + chunkLen);

        uint8_t runningStatus = 0;
        while (pos < end) {
            uint32_t delta = 0;
            if (!readVarLen(pos, end, delta) || pos >= end) {
                break;
            }

            uint8_t status = data[pos];
            if (status == 0xFF) {
                pos++; // 0xFF
                if (pos >= end) {
                    break;
                }
                const uint8_t metaType = data[pos++];
                uint32_t len = 0;
                if (!readVarLen(pos, end, len)) {
                    break;
                }
                if (metaType == 0x51) {
                    return true;
                }
                pos += static_cast<size_t>(len);
                if (metaType == 0x2F) {
                    break; // End of track
                }
                runningStatus = 0;
            } else if (status == 0xF0 || status == 0xF7) {
                pos++;
                uint32_t len = 0;
                if (!readVarLen(pos, end, len)) {
                    break;
                }
                pos += static_cast<size_t>(len);
                runningStatus = 0;
            } else if ((status & 0x80) != 0) {
                if (status >= 0xF0) {
                    break;
                }
                runningStatus = status;
                pos++; // consume status byte; data bytes follow below
                const int dataBytes = (status >= 0xC0 && status <= 0xDF) ? 1 : 2;
                pos += static_cast<size_t>(dataBytes);
            } else {
                // Running status: byte is the first data byte of the previous message
                if (runningStatus == 0) {
                    pos = end;
                    break;
                }
                const int dataBytes = (runningStatus >= 0xC0 && runningStatus <= 0xDF) ? 1 : 2;
                pos += static_cast<size_t>(dataBytes);
            }

            if (pos > end) {
                break;
            }
        }

        chunkPos += 8 + chunkLen;
    }
    return false;
}
}

struct MidiTrack::Interval final : WideChannelGroupInterval
{
    Interval(const MidiTrack& track, size_t index)
        : mpTrack{track.SharedPointer<const MidiTrack>()}
        , index{index}
    {
    }

    double Start() const override
    {
        return index < mpTrack->m_notes.size() ? mpTrack->m_notes[index].startTime : 0.0;
    }

    double End() const override
    {
        if (index >= mpTrack->m_notes.size()) {
            return 0.0;
        }
        const auto& note = mpTrack->m_notes[index];
        return note.startTime + note.duration;
    }

    size_t NChannels() const override { return 1; }

    std::shared_ptr<ChannelInterval> DoGetChannel(size_t iChannel) override
    {
        if (iChannel == 0) {
            return std::make_shared<ChannelInterval>();
        }
        return {};
    }

private:
    const std::shared_ptr<const MidiTrack> mpTrack;
    size_t index;
};

wxString MidiTrack::GetDefaultName()
{
    return wxString::FromUTF8(au3::trc("midi-track", "MIDI Track").c_str());
}

MidiTrack* MidiTrack::New(AudacityProject& project)
{
    auto& tracks = TrackList::Get(project);
    auto result = tracks.Add(std::make_shared<MidiTrack>());
    result->BuildAttachments();
    return result;
}

MidiTrack* MidiTrack::Create(TrackList& trackList, const wxString& name)
{
    auto track = std::make_shared<MidiTrack>();
    track->SetName(name.empty() ? trackList.MakeUniqueTrackName(GetDefaultName()) : name);
    trackList.Add(track);
    track->BuildAttachments();
    return track.get();
}

MidiTrack* MidiTrack::Create(TrackList& trackList)
{
    return Create(trackList, trackList.MakeUniqueTrackName(GetDefaultName()));
}

MidiTrack::MidiTrack()
{
    SetName(GetDefaultName());
    m_synthSnapshot = std::make_shared<const std::vector<MidiNote>>();
    m_instrumentRef.store(std::make_shared<const std::string>(InstrumentCatalog::instance().defaultInstrumentRef()),
                          std::memory_order_relaxed);
}

MidiTrack::~MidiTrack()
{
    std::lock_guard<std::mutex> lock(m_sfMutex);
    if (m_fluidSynth) {
        delete_fluid_synth(reinterpret_cast<fluid_synth_t*>(m_fluidSynth));
        m_fluidSynth = nullptr;
    }
    if (m_fluidSettings) {
        delete_fluid_settings(reinterpret_cast<fluid_settings_t*>(m_fluidSettings));
        m_fluidSettings = nullptr;
    }
}

static const Track::TypeInfo& typeInfo()
{
    static const Track::TypeInfo info {
        { "miditrack", "midi", TranslatableString("track", "MIDI Track") },
        true,
        &PlayableTrack::ClassTypeInfo()
    };
    return info;
}

const Track::TypeInfo& MidiTrack::GetTypeInfo() const
{
    return typeInfo();
}

const Track::TypeInfo& MidiTrack::ClassTypeInfo()
{
    return typeInfo();
}

int MidiTrack::ClampPitch(int pitch)
{
    return std::clamp(pitch, 0, 127);
}

int MidiTrack::ClampVelocity(int velocity)
{
    return std::clamp(velocity, 1, 127);
}

int MidiTrack::GmProgramForInstrument(int instrument)
{
    static const int GM_PROGRAMS[NUM_INSTRUMENTS] = {
        0, 4, 12, 16, 48, 89, 81, 62, 33, 24, 73, 80
    };
    return GM_PROGRAMS[std::clamp(instrument, 0, NUM_INSTRUMENTS - 1)];
}

int MidiTrack::InstrumentForGmProgram(int gmProgram)
{
    const int p = std::clamp(gmProgram, 0, 127);
    // Exact matches for our exported programs first
    for (int i = 0; i < NUM_INSTRUMENTS; ++i) {
        if (GmProgramForInstrument(i) == p) {
            return i;
        }
    }
    // General MIDI family buckets (8 programs per family) for imported files
    const int family = p / 8; // 0..15
    switch (family) {
    case 0: return 0;   // Piano -> Grand Piano
    case 1: return 2;   // Chromatic Percussion -> Marimba
    case 2: return 3;   // Organ -> Organ
    case 3: return 9;   // Guitar -> Acoustic Guitar
    case 4: return 8;   // Bass -> Bass
    case 5: return 4;   // Strings -> Strings
    case 6: return 4;   // Ensemble -> Strings
    case 7: return 7;   // Brass -> Synth Brass
    case 8: return 10;  // Reed -> Flute (closest soft wind)
    case 9: return 10;  // Pipe -> Flute
    case 10: return 11; // Synth Lead -> Chiptune / lead (81 handled above for saw lead)
    case 11: return 5;  // Synth Pad -> Warm Pad
    default: return 0;
    }
}

std::string MidiTrack::GetInstrumentRef() const
{
    auto p = m_instrumentRef.load(std::memory_order_relaxed);
    return p ? *p : std::string("proc:0");
}

void MidiTrack::SetInstrumentRef(const std::string& ref)
{
    const std::string norm = InstrumentCatalog::instance().normalizeInstrumentRef(ref);
    if (GetInstrumentRef() != norm) {
        m_instrumentRef.store(std::make_shared<const std::string>(norm), std::memory_order_relaxed);
        Notify(true);
        PrepareInstrument();
    }
}

bool MidiTrack::ensureSoundFontReady(const std::string& sfPath, int bank, int prog) const
{
    auto* s = reinterpret_cast<fluid_synth_t*>(m_fluidSynth);
    if (!m_fluidSettings) {
        m_fluidSettings = new_fluid_settings();
        fluid_settings_setnum(reinterpret_cast<fluid_settings_t*>(m_fluidSettings), "synth.sample-rate", GetRate());
        fluid_settings_setint(reinterpret_cast<fluid_settings_t*>(m_fluidSettings), "synth.polyphony", 64);
    }
    if (!s) {
        m_fluidSynth = new_fluid_synth(reinterpret_cast<fluid_settings_t*>(m_fluidSettings));
        if (!m_fluidSynth) {
            return false;
        }
        s = reinterpret_cast<fluid_synth_t*>(m_fluidSynth);
        fluid_synth_set_gain(s, 0.45f);
    }

    if (m_sfLoadedId < 0 || m_sfLoadedPath != sfPath) {
        if (m_sfLoadedId >= 0) {
            fluid_synth_all_notes_off(s, 0);
            fluid_synth_sfunload(s, m_sfLoadedId, 1);
            m_sfLoadedId = -1;
        }
        m_sfProgramAppliedRef.clear();
        const int sfid = fluid_synth_sfload(s, sfPath.c_str(), 1);
        if (sfid < 0) {
            return false;
        }
        m_sfLoadedId = sfid;
        m_sfLoadedPath = sfPath;
    }

    const std::string progKey = std::to_string(m_sfLoadedId) + ":" + std::to_string(bank) + ":" + std::to_string(prog);
    if (m_sfProgramAppliedRef != progKey) {
        fluid_synth_all_notes_off(s, 0);
        if (fluid_synth_program_select(s, 0, m_sfLoadedId, bank, prog) != 0) {
            return false;
        }
        m_sfProgramAppliedRef = progKey;
        m_sfCursorSample = -1;
    }
    return true;
}

void MidiTrack::PrepareInstrument() const
{
    const std::string ref = GetInstrumentRef();
    std::string sfPath;
    int bank = 0, prog = 0;
    if (InstrumentCatalog::instance().resolveSoundFontRef(ref, sfPath, bank, prog)) {
        std::lock_guard<std::mutex> lock(m_sfMutex);
        ensureSoundFontReady(sfPath, bank, prog);
    }
}

const MidiNote* MidiTrack::FindNote(int64_t noteId) const
{
    for (const auto& note : m_notes) {
        if (note.id == noteId) {
            return &note;
        }
    }
    return nullptr;
}

void MidiTrack::AddNoteInternal(const MidiNote& note)
{
    if (note.id >= m_nextNoteId) {
        m_nextNoteId = note.id + 1;
    }
    m_notes.push_back(note);
}

int64_t MidiTrack::AddNote(const MidiNote& note)
{
    const auto ids = AddNotes({ note });
    return ids.empty() ? 0 : ids.front();
}


std::vector<int64_t> MidiTrack::AddNotes(const std::vector<MidiNote>& notes)
{
    std::vector<int64_t> ids;
    ids.reserve(notes.size());

    for (const auto& note : notes) {
        MidiNote n = note;
        n.id = m_nextNoteId++;
        n.pitch = ClampPitch(n.pitch);
        n.velocity = ClampVelocity(n.velocity);
        n.startTime = std::max(0.0, n.startTime);
        n.duration = std::max(MIN_NOTE_DURATION, n.duration);
        n.channel = ((n.channel % NUM_MIDI_CHANNELS) + NUM_MIDI_CHANNELS) % NUM_MIDI_CHANNELS;

        // Place the note into the region containing it, or extend the active/original region
        // rather than starting a new region just because there is a time gap.
        int64_t targetSpanId = 0;
        if (n.clipId > 0 && FindClipSpan(n.clipId) != nullptr) {
            targetSpanId = n.clipId;
        } else {
            targetSpanId = findContainingSpanId(n.startTime);
            if (targetSpanId == 0) {
                targetSpanId = findFallbackSpanIdForNewNote();
            }
        }
        if (targetSpanId == 0) {
            targetSpanId = m_nextClipId++;
            m_clips.push_back({ targetSpanId, n.startTime, std::max(0.1, n.duration) });
        }

        n.clipId = targetSpanId;
        m_activeClipId = targetSpanId;
        AddNoteInternal(n);
        ids.push_back(n.id);
    }

    if (!ids.empty()) {
        ensureClipSpans();
        NotifyNotesChanged();
    }
    return ids;
}

bool MidiTrack::UpdateNote(const MidiNote& note)
{
    return !UpdateNotes({ note }).empty();
}


std::vector<int64_t> MidiTrack::UpdateNotes(const std::vector<MidiNote>& notes)
{
    std::vector<int64_t> changedIds;

    for (const auto& note : notes) {
        for (auto& n : m_notes) {
            if (n.id == note.id) {
                n.pitch = ClampPitch(note.pitch);
                n.velocity = ClampVelocity(note.velocity);
                n.startTime = std::max(0.0, note.startTime);
                n.duration = std::max(MIN_NOTE_DURATION, note.duration);
                n.channel = ((n.channel % NUM_MIDI_CHANNELS) + NUM_MIDI_CHANNELS) % NUM_MIDI_CHANNELS;
                if (note.clipId > 0 && FindClipSpan(note.clipId) != nullptr) {
                    n.clipId = note.clipId;
                } else if (FindClipSpan(n.clipId) == nullptr) {
                    n.clipId = 0;
                }
                m_activeClipId = n.clipId;
                changedIds.push_back(n.id);
                break;
            }
        }
    }

    if (!changedIds.empty()) {
        ensureClipSpans();
        NotifyNotesChanged();
    }
    return changedIds;
}

bool MidiTrack::RemoveNoteById(int64_t noteId)
{
    return !RemoveNotes({ noteId }).empty();
}

std::vector<int64_t> MidiTrack::RemoveNotes(const std::vector<int64_t>& noteIds)
{
    std::vector<int64_t> removedIds;
    for (const int64_t id : noteIds) {
        auto it = std::find_if(m_notes.begin(), m_notes.end(), [id](const MidiNote& n) { return n.id == id; });
        if (it != m_notes.end()) {
            m_notes.erase(it);
            removedIds.push_back(id);
        }
    }

    if (!removedIds.empty()) {
        NotifyNotesChanged();
    }
    return removedIds;
}


void MidiTrack::ClearNotes()
{
    if (m_notes.empty() && m_clips.empty()) {
        return;
    }
    m_notes.clear();
    m_clips.clear();
    m_activeClipId = 0;
    NotifyNotesChanged();
}

void MidiTrack::NotifyNotesChanged()
{
    syncSnapshot();
    Notify(true);
}


const MidiClipSpan* MidiTrack::FindClipSpan(int64_t clipId) const
{
    for (const auto& span : m_clips) {
        if (span.id == clipId) {
            return &span;
        }
    }
    return nullptr;
}


void MidiTrack::RemoveClipSpanById(int64_t clipId)
{
    const size_t before = m_clips.size();
    m_clips.erase(std::remove_if(m_clips.begin(), m_clips.end(), [clipId](const MidiClipSpan& s) { return s.id == clipId; }), m_clips.end());
    if (m_clips.size() != before) {
        if (m_activeClipId == clipId) {
            m_activeClipId = m_clips.empty() ? 0 : m_clips.back().id;
        }
        Notify(true);
    }
}

int64_t MidiTrack::CreateRegion(double startTime, double duration)
{
    MidiClipSpan span;
    span.id = m_nextClipId++;
    span.startTime = std::max(0.0, startTime);
    span.duration = std::max(0.1, duration);
    m_clips.push_back(span);
    m_activeClipId = span.id;
    Notify(true);
    return span.id;
}

bool MidiTrack::RemoveRegionAndNotes(int64_t clipId)
{
    const MidiClipSpan* found = FindClipSpan(clipId);
    if (!found) {
        return false;
    }
    const double s = found->startTime;
    const double e = found->endTime();

    m_notes.erase(std::remove_if(m_notes.begin(), m_notes.end(), [clipId, s, e](const MidiNote& n) {
        if (n.clipId == clipId) {
            return true;
        }
        if (n.clipId == 0 && n.startTime >= s - 1e-6 && n.startTime < e - 1e-6) {
            return true;
        }
        return false;
    }), m_notes.end());

    m_clips.erase(std::remove_if(m_clips.begin(), m_clips.end(), [clipId](const MidiClipSpan& sp) {
        return sp.id == clipId;
    }), m_clips.end());

    if (m_activeClipId == clipId) {
        m_activeClipId = m_clips.empty() ? 0 : m_clips.back().id;
    }
    NotifyNotesChanged();
    return true;
}

int64_t MidiTrack::findContainingSpanId(double timeSec) const
{
    int64_t bestId = 0;
    double bestDur = 1e18;
    for (const auto& sp : m_clips) {
        if (timeSec >= sp.startTime - 1e-6 && timeSec < sp.endTime() - 1e-6) {
            if (sp.duration < bestDur) {
                bestDur = sp.duration;
                bestId = sp.id;
            }
        }
    }
    return bestId;
}

int64_t MidiTrack::findFallbackSpanIdForNewNote() const
{
    if (m_activeClipId != 0 && FindClipSpan(m_activeClipId) != nullptr) {
        return m_activeClipId;
    }
    if (!m_clips.empty()) {
        return m_clips.back().id;
    }
    return 0;
}


bool MidiTrack::ShiftNotesInSpan(int64_t clipId, double delta)
{
    for (auto& span : m_clips) {
        if (span.id != clipId) {
            continue;
        }
        const double dt = std::max(delta, -span.startTime);
        const double s = span.startTime;
        const double e = span.endTime();
        for (auto& note : m_notes) {
            const bool belongs = (note.clipId == clipId)
                || (note.clipId == 0 && note.startTime >= s - 1e-6 && note.startTime < e - 1e-6);
            if (belongs) {
                note.clipId = clipId;
                note.startTime = std::max(0.0, note.startTime + dt);
            }
        }
        span.startTime = std::max(0.0, span.startTime + dt);
        ensureClipSpans();
        syncSnapshot();
        Notify(true);
        return true;
    }
    return false;
}

void MidiTrack::EnsureClipSpans()
{
    ensureClipSpans();
    syncSnapshot();
    Notify(true);
}

void MidiTrack::ensureClipSpans()
{
    m_nextClipId = std::max<int64_t>(m_nextClipId, 1);
    m_nextNoteId = std::max<int64_t>(m_nextNoteId, 1);

    // Drop only invalid/zero-length spans; keep explicit empty regions (e.g. from Create MIDI Region).
    m_clips.erase(std::remove_if(m_clips.begin(), m_clips.end(), [](const MidiClipSpan& sp) {
        return sp.id <= 0 || sp.duration <= 0.0;
    }), m_clips.end());

    for (const auto& sp : m_clips) {
        m_nextClipId = std::max(m_nextClipId, sp.id + 1);
    }

    // Assign notes without a valid region to an existing region (never split purely by time gaps).
    for (auto& note : m_notes) {
        if (note.clipId > 0 && FindClipSpan(note.clipId) != nullptr) {
            continue;
        }
        // Legacy/imported notes without region reference: prefer containing span, then active span,
        // or create a fresh span when track has no regions yet.
        int64_t targetId = findContainingSpanId(note.startTime);
        if (targetId == 0) {
            if (m_clips.empty()) {
                targetId = m_nextClipId++;
                m_clips.push_back({ targetId, std::max(0.0, note.startTime), std::max(0.1, note.duration) });
            } else {
                targetId = m_activeClipId != 0 && FindClipSpan(m_activeClipId) ? m_activeClipId : m_clips.front().id;
            }
        }
        note.clipId = targetId;
    }

    // Expand each region to include its member notes (gaps extend the clip's bounds, never spawn extra clips).
    for (auto& sp : m_clips) {
        double startT = sp.startTime;
        double endT = sp.endTime();
        for (const auto& n : m_notes) {
            if (n.clipId == sp.id) {
                startT = std::min(startT, n.startTime);
                endT = std::max(endT, n.startTime + std::max(MIN_NOTE_DURATION, n.duration));
            }
        }
        sp.startTime = std::max(0.0, startT);
        sp.duration = std::max(0.1, endT - sp.startTime);
    }

    if (m_activeClipId == 0 || FindClipSpan(m_activeClipId) == nullptr) {
        m_activeClipId = m_clips.empty() ? 0 : m_clips.front().id;
    }
}

void MidiTrack::BuildAttachments()
{
    AttachedTrackObjects::BuildAll();
}

void MidiTrack::MoveTo(double o)
{
    const double delta = o - GetStartTime();
    for (auto& note : m_notes) {
        note.startTime = std::max(0.0, note.startTime + delta);
    }
    for (auto& span : m_clips) {
        span.startTime = std::max(0.0, span.startTime + delta);
    }
    NotifyNotesChanged();
}

void MidiTrack::ShiftBy(double t0, double delta)
{
    for (auto& note : m_notes) {
        if (note.startTime >= t0 - 1e-9) {
            note.startTime = std::max(0.0, note.startTime + delta);
        }
    }
    for (auto& span : m_clips) {
        if (span.startTime >= t0 - 1e-9) {
            span.startTime = std::max(0.0, span.startTime + delta);
        }
    }
    ensureClipSpans();
    NotifyNotesChanged();
}

Track::Holder MidiTrack::Cut(double t0, double t1, bool moveClips)
{
    auto tmp = Copy(t0, t1);
    Clear(t0, t1, moveClips);
    return tmp;
}

Track::Holder MidiTrack::Copy(double t0, double t1, bool) const
{
    auto tmp = std::make_shared<MidiTrack>();
    tmp->Init(*this);
    tmp->m_notes.clear();
    tmp->m_clips.clear();
    tmp->m_nextNoteId = 1;
    tmp->m_nextClipId = 1;
    tmp->m_activeClipId = 0;
    tmp->m_instrumentRef.store(std::make_shared<const std::string>(GetInstrumentRef()), std::memory_order_relaxed);

    std::map<int64_t, int64_t> idMap;

    if (t1 > t0) {
        for (const auto& span : m_clips) {
            if (span.endTime() <= t0 || span.startTime >= t1) {
                continue;
            }
            const double relStart = std::max(0.0, std::max(span.startTime, t0) - t0);
            const double relEnd = std::min(span.endTime(), t1) - t0;
            if (relEnd > relStart) {
                const int64_t newId = tmp->m_nextClipId++;
                tmp->m_clips.push_back({ newId, relStart, std::max(MIN_NOTE_DURATION, relEnd - relStart) });
                idMap[span.id] = newId;
                if (tmp->m_activeClipId == 0) {
                    tmp->m_activeClipId = newId;
                }
            }
        }

        for (const auto& note : m_notes) {
            if (note.startTime < t0 || note.startTime >= t1) {
                continue;
            }
            MidiNote copy = note;
            copy.id = tmp->m_nextNoteId++;
            copy.startTime = std::max(0.0, note.startTime - t0);
            copy.duration = std::max(MIN_NOTE_DURATION, std::min(note.duration, t1 - note.startTime));
            int64_t mapped = idMap.count(note.clipId) ? idMap[note.clipId] : 0;
            if (mapped == 0) {
                // Note outside its region bounds; assign to an existing copied region or make one
                mapped = tmp->findContainingSpanId(copy.startTime);
                if (mapped == 0) {
                    mapped = tmp->m_nextClipId++;
                    tmp->m_clips.push_back({ mapped, copy.startTime, std::max(0.1, copy.duration) });
                    idMap[note.clipId] = mapped;
                }
            }
            copy.clipId = mapped;
            tmp->m_notes.push_back(copy);
        }
        tmp->m_clipLen = t1 - t0;
    }

    tmp->ensureClipSpans();
    tmp->syncSnapshot();
    return tmp;
}

void MidiTrack::Clear(double t0, double t1, bool moveClips)
{
    if (t1 < t0) {
        return;
    }

    for (size_t i = 0; i < m_notes.size();) {
        auto& note = m_notes[i];
        if (note.startTime >= t0 - 1e-9 && note.startTime < t1) {
            m_notes.erase(m_notes.begin() + i);
            continue;
        }
        if (note.startTime < t0 && note.startTime + note.duration > t0) {
            note.duration = t0 - note.startTime;
        }
        ++i;
    }

    if (moveClips) {
        const double delta = -(t1 - t0);
        for (auto& note : m_notes) {
            if (note.startTime >= t1 - 1e-9) {
                note.startTime = std::max(0.0, note.startTime + delta);
            }
        }
    }

    std::vector<MidiClipSpan> newSpans;
    for (const auto& span : m_clips) {
        if (span.endTime() <= t0 + 1e-9) {
            newSpans.push_back(span);
            continue;
        }
        if (span.startTime >= t1 - 1e-9) {
            MidiClipSpan sp = span;
            if (moveClips) {
                sp.startTime = std::max(0.0, sp.startTime - (t1 - t0));
            }
            newSpans.push_back(sp);
            continue;
        }
        if (span.startTime < t0 - 1e-9) {
            MidiClipSpan left = span;
            left.duration = t0 - left.startTime;
            newSpans.push_back(left);
        }
        if (!moveClips && span.endTime() > t1 + 1e-9) {
            MidiClipSpan right { m_nextClipId++, t1, span.endTime() - t1 };
            newSpans.push_back(right);
        }
    }
    m_clips = std::move(newSpans);
    for (auto& n : m_notes) {
        if (FindClipSpan(n.clipId) == nullptr) {
            n.clipId = findContainingSpanId(n.startTime);
        }
    }
    ensureClipSpans();
    NotifyNotesChanged();
}


void MidiTrack::Paste(double t, const Track& src, bool moveClips)
{
    const auto* other = dynamic_cast<const MidiTrack*>(&src);
    if (!other) {
        return;
    }

    const std::vector<MidiNote> sourceNotes = other->m_notes;
    const std::vector<MidiClipSpan> sourceSpans = other->m_clips;
    const double clipLen = clipLengthOf(*other);

    if (moveClips && clipLen > 0.0) {
        InsertSilence(t, clipLen);
    }

    std::map<int64_t, int64_t> idMap;
    int64_t firstPastedSpanId = 0;
    for (const auto& span : sourceSpans) {
        const int64_t newId = m_nextClipId++;
        m_clips.push_back({ newId, std::max(0.0, span.startTime + t), std::max(0.1, span.duration) });
        idMap[span.id] = newId;
        if (firstPastedSpanId == 0) {
            firstPastedSpanId = newId;
        }
    }

    for (const auto& srcNote : sourceNotes) {
        MidiNote note = srcNote;
        note.id = m_nextNoteId++;
        note.startTime = std::max(0.0, note.startTime + t);
        auto it = idMap.find(srcNote.clipId);
        if (it == idMap.end()) {
            const int64_t newId = m_nextClipId++;
            m_clips.push_back({ newId, note.startTime, std::max(0.1, note.duration) });
            idMap[srcNote.clipId] = newId;
            if (firstPastedSpanId == 0) {
                firstPastedSpanId = newId;
            }
            note.clipId = newId;
        } else {
            note.clipId = it->second;
        }
        AddNoteInternal(note);
    }

    if (firstPastedSpanId != 0) {
        m_activeClipId = firstPastedSpanId;
    }
    ensureClipSpans();
    NotifyNotesChanged();
}

double MidiTrack::clipLengthOf(const MidiTrack& other) const
{
    if (other.m_clipLen > 0.0) {
        return other.m_clipLen;
    }
    return std::max(0.0, other.GetEndTime() - other.GetStartTime());
}

void MidiTrack::Silence(double t0, double t1, ProgressReporter)
{
    Clear(t0, t1, false);
}

void MidiTrack::InsertSilence(double t, double len)
{
    if (len <= 0.0) {
        return;
    }
    for (auto& note : m_notes) {
        if (note.startTime >= t - 1e-9) {
            note.startTime += len;
        }
    }
    for (auto& span : m_clips) {
        if (span.startTime >= t - 1e-9) {
            span.startTime += len;
        } else if (span.endTime() > t) {
            span.duration += len;
        }
    }
    NotifyNotesChanged();
}

Track::Holder MidiTrack::PasteInto(AudacityProject&, TrackList& list) const
{
    auto pNewTrack = std::make_shared<MidiTrack>();
    pNewTrack->Init(*this);
    pNewTrack->m_notes = m_notes;
    pNewTrack->m_clips = m_clips;
    pNewTrack->m_nextNoteId = m_nextNoteId;
    pNewTrack->m_nextClipId = m_nextClipId;
    pNewTrack->m_clipLen = m_clipLen;
    pNewTrack->m_instrumentRef.store(std::make_shared<const std::string>(GetInstrumentRef()), std::memory_order_relaxed);
    pNewTrack->syncSnapshot();
    list.Add(pNewTrack);
    return pNewTrack;
}

bool MidiTrack::ImportMIDI(const wxString& fileName)
{
    double offset = 0.0;
    auto newSeq = std::make_unique<Alg_seq>(fileName.mb_str(), true, &offset);
    if (!newSeq || newSeq->get_read_error() != alg_no_error) {
        return false;
    }

    // Standard MIDI Files default to 120 BPM when no tempo meta event is present,
    // whereas PortSMF defaults to ALG_DEFAULT_BPM (100 BPM). Note that insert_tempo
    // leaves the sequence in beats; convert_to_seconds() below handles conversion.
    if (!smfHasTempoEvent(fileName)) {
        newSeq->insert_tempo(120.0, 0.0);
    }

    newSeq->convert_to_seconds();

    // Pick up the first GM program change event to select the closest built-in instrument.
    int firstGmProgram = 0;
    bool programFound = false;
    for (int t = 0; t < newSeq->tracks() && !programFound; ++t) {
        Alg_track_ptr tr = newSeq->track(t);
        for (long j = 0; j < tr->length() && !programFound; ++j) {
            Alg_event_ptr e = (*tr)[j];
            if (e->is_update()) {
                const Alg_update_ptr upd = reinterpret_cast<Alg_update_ptr>(e);
                const char* attrName = upd->parameter.attr_name();
                if (attrName && std::strcmp(attrName, "programi") == 0) {
                    firstGmProgram = static_cast<int>(upd->parameter.i);
                    programFound = true;
                }
            }
        }
    }

    std::vector<MidiNote> imported;
    Alg_iterator iter(newSeq.get(), false);
    iter.begin();
    Alg_event_ptr evt = nullptr;
    int64_t nextId = 1;
    while ((evt = iter.next()) != nullptr) {
        if (!evt->is_note()) {
            continue;
        }
        const Alg_note_ptr note = reinterpret_cast<Alg_note_ptr>(evt);
        MidiNote n;
        n.id = nextId++;
        n.pitch = ClampPitch(static_cast<int>(std::lround(note->pitch)));
        n.velocity = ClampVelocity(static_cast<int>(std::lround(note->loud)));
        n.startTime = std::max(0.0, note->time);
        n.duration = std::max(MIN_NOTE_DURATION, note->dur);
        n.channel = ((note->chan % NUM_MIDI_CHANNELS) + NUM_MIDI_CHANNELS) % NUM_MIDI_CHANNELS;
        imported.push_back(n);
    }
    iter.end();

    m_notes = std::move(imported);
    m_clips.clear();
    m_nextClipId = 1;
    // Select matching GM SoundFont preset when available, else built-in synth preset.
    std::string newRef;
    const int gmProgForTrack = firstGmProgram;
    newRef = "sf:gm:0:" + std::to_string(gmProgForTrack);
    if (!InstrumentCatalog::instance().findEntry(newRef)) {
        newRef = "proc:" + std::to_string(InstrumentForGmProgram(gmProgForTrack));
    }
    m_instrumentRef.store(std::make_shared<const std::string>(newRef), std::memory_order_relaxed);
    m_nextNoteId = 1;
    for (const auto& n : m_notes) {
        m_nextNoteId = std::max(m_nextNoteId, n.id + 1);
    }
    ensureClipSpans();
    NotifyNotesChanged();
    return true;
}

bool MidiTrack::ExportMIDI(const wxString& fileName, double tempoBpm) const
{
    const double bpm = std::clamp(tempoBpm, 10.0, 1000.0);
    const double bps = bpm / 60.0;
    Alg_seq seq;

    // insert_tempo keeps a single time-map entry at beat 0 with last_tempo set to
    // bpm/60 and converts the (empty) sequence to beats. Avoid set_tempo(bpm, 0, 1e7):
    // its trailing beat-map entry overflows PortSMF's 32-bit tick rounding and leaves
    // last_tempo at the 100 BPM default. Adding notes directly in beats makes
    // smf_write's tick conversion a simple beat * division scaling.
    if (!seq.insert_tempo(bpm, 0.0)) {
        return false;
    }

    // Emit a General MIDI program change at beat 0 so other DAWs know the selected instrument.
    Alg_update_ptr programEvt = new Alg_update;
    programEvt->time = 0.0;
    programEvt->chan = 0;
    programEvt->parameter.set_attr(symbol_table.insert_string("programi"));
    programEvt->parameter.i = InstrumentCatalog::instance().gmProgramForRef(GetInstrumentRef());
    seq.add_event(programEvt, 0);

    std::vector<const MidiNote*> sorted;
    sorted.reserve(m_notes.size());
    for (const auto& n : m_notes) {
        sorted.push_back(&n);
    }
    std::sort(sorted.begin(), sorted.end(), [](const MidiNote* a, const MidiNote* b) { return a->startTime < b->startTime; });

    for (const auto* n : sorted) {
        const int pitch = ClampPitch(n->pitch);
        const int channel = ((n->channel % NUM_MIDI_CHANNELS) + NUM_MIDI_CHANNELS) % NUM_MIDI_CHANNELS;
        const float loud = static_cast<float>(ClampVelocity(n->velocity));
        const double startBeat = std::max(0.0, n->startTime) * bps;
        const double durBeat = std::max(MIN_NOTE_DURATION, n->duration) * bps;
        Alg_note_ptr note = seq.create_note(startBeat, channel, pitch,
                                            static_cast<float>(pitch), loud, durBeat);
        seq.add_event(note, 0);
    }

    return seq.smf_write(fileName.mb_str());
}

float MidiTrack::GetChannelVolume(int channel) const
{
    float left = 1.0f;
    float right = 1.0f;
    if (m_pan < 0.0f) {
        right = m_pan + 1.0f;
    } else if (m_pan > 0.0f) {
        left = 1.0f - m_pan;
    }
    return ((channel % 2) == 0 ? left : right) * m_volume;
}

void MidiTrack::SetVolume(float volume)
{
    m_volume = std::clamp(volume, 0.0f, 4.0f);
    Notify(true);
}

void MidiTrack::SetPan(float pan)
{
    m_pan = std::clamp(pan, -1.0f, 1.0f);
    Notify(true);
}

double MidiTrack::GetStartTime() const
{
    return ChannelGroup::GetStartTime();
}

double MidiTrack::GetEndTime() const
{
    return ChannelGroup::GetEndTime();
}

void MidiTrack::GetEnvelopeValues(double* buffer, size_t bufferLen, double, bool) const
{
    if (buffer) {
        std::fill_n(buffer, bufferLen, 1.0);
    }
}

void MidiTrack::syncSnapshot() const
{
    auto sorted = std::make_shared<std::vector<MidiNote>>(m_notes);
    std::sort(sorted->begin(), sorted->end(), [](const MidiNote& a, const MidiNote& b) { return a.startTime < b.startTime; });
    m_synthSnapshot.store(std::shared_ptr<const std::vector<MidiNote>>(std::move(sorted)), std::memory_order_release);
}

bool MidiTrack::DoGet(size_t iChannel, size_t nBuffers, const samplePtr buffers[], sampleFormat format,
                      sampleCount start, size_t len, bool backwards, fillFormat, bool, sampleCount* pNumWithinClips) const
{
    if (iChannel != 0 || nBuffers == 0 || !buffers || !buffers[0]) {
        return false;
    }

    std::vector<float> tempBuffer;
    float* out = nullptr;
    if (format == floatSample) {
        out = reinterpret_cast<float*>(buffers[0]);
    } else {
        tempBuffer.assign(len, 0.0f);
        out = tempBuffer.data();
    }
    std::fill_n(out, len, 0.0f);

    if (backwards || len == 0) {
        if (pNumWithinClips) {
            *pNumWithinClips = sampleCount(len);
        }
        return true;
    }

    const auto notes = m_synthSnapshot.load(std::memory_order_acquire);
    if (notes && !notes->empty()) {
        const std::string ref = GetInstrumentRef();
        auto& cat = InstrumentCatalog::instance();
        const long long startSample = start.as_long_long();

        std::string sfPath;
        int bank = 0, prog = 0;
        if (cat.isSoundFontRef(ref) && cat.resolveSoundFontRef(ref, sfPath, bank, prog)) {
            renderSoundFontInto(sfPath, bank, prog, out, startSample, len);
        } else {
            MidiInstrumentSpec spec;
            cat.getProceduralSpec(ref, spec);
            renderProceduralInto(spec, out, startSample, len);
        }

        for (size_t i = 0; i < len; ++i) {
            out[i] = (std::abs(out[i]) < 1e-6f) ? 0.0f : std::clamp(out[i], -0.95f, 0.95f);
        }

        if (format != floatSample) {
            CopySamples(reinterpret_cast<constSamplePtr>(out), floatSample, buffers[0], format, len);
        }
    }

    if (pNumWithinClips) {
        *pNumWithinClips = sampleCount(len);
    }
    return true;
}

void MidiTrack::renderProceduralInto(const MidiInstrumentSpec& spec, float* out, long long startSample, size_t len) const
{
    auto notes = m_synthSnapshot.load(std::memory_order_acquire);
    if (!notes || notes->empty()) {
        return;
    }
    const double rate = GetRate();
    const double windowStart = startSample / rate;
    const double windowEnd = (startSample + static_cast<long long>(len)) / rate;

    double normH[6];
    double hSum = 0.0;
    for (double w : spec.harmonics) {
        hSum += w;
    }
    hSum = std::max(1e-6, hSum);
    for (int k = 0; k < 6; ++k) {
        normH[k] = spec.harmonics[k] / hSum;
    }

    for (const auto& note : *notes) {
        if (note.duration <= 0.0) {
            continue;
        }
        if (note.startTime + note.duration <= windowStart || note.startTime >= windowEnd) {
            continue;
        }

        const long long noteFirstSample = static_cast<long long>(std::floor(note.startTime * rate + 0.5));
        const long long noteLastSample = static_cast<long long>(std::floor((note.startTime + note.duration) * rate + 0.5));
        const long long iBegin = std::max(0LL, noteFirstSample - startSample);
        const long long iEnd = std::min(static_cast<long long>(len), noteLastSample - startSample);
        if (iBegin >= iEnd) {
            continue;
        }

        const double freq = 440.0 * std::pow(2.0, (note.pitch - 69) / 12.0);
        const double omega = TWO_PI * freq / rate;
        const double omega2 = omega * spec.detuneRatio;
        const double attack = std::max(0.001, std::min(spec.attackSec, note.duration * 0.45));
        const double release = std::max(0.001, std::min(spec.releaseSec, note.duration * 0.45));
        const double amp = (static_cast<double>(note.velocity) / 127.0) * MASTER_NOTE_GAIN;

        double phase = TWO_PI * freq * (((startSample + iBegin) / rate) - note.startTime);
        double phase2 = phase * spec.detuneRatio;
        double decayEnv = 1.0 - spec.sustain;
        const double decayMul = spec.decayRate > 0.0 ? std::exp(-spec.decayRate / rate) : 1.0;
        const bool hasVibrato = spec.vibratoDepth > 0.0 && spec.vibratoRate > 0.0;
        const bool hasUnison = spec.unisonMix > 0.0f;

        for (long long i = iBegin; i < iEnd; ++i) {
            const double tau = ((startSample + i) / rate) - note.startTime;
            const double remaining = note.duration - tau;
            double env = spec.sustain + decayEnv;
            decayEnv *= decayMul;
            if (tau < attack) {
                env *= tau / attack;
            }
            if (remaining < release) {
                env *= std::max(0.0, remaining / release);
            }

            const double ph = phase;
            double sample = normH[0] * std::sin(ph)
                            + normH[1] * std::sin(2.0 * ph)
                            + normH[2] * std::sin(3.0 * ph)
                            + normH[3] * std::sin(4.0 * ph)
                            + normH[4] * std::sin(5.0 * ph)
                            + normH[5] * std::sin(6.0 * ph);
            if (hasUnison) {
                const double u = std::sin(phase2) + 0.5 * std::sin(2.0 * phase2) + 0.25 * std::sin(3.0 * phase2);
                sample = (sample + spec.unisonMix * (u * 0.35)) / (1.0 + spec.unisonMix * 0.35);
            }

            out[i] += static_cast<float>(amp * env * sample);

            double inc = omega;
            if (hasVibrato) {
                inc *= 1.0 + spec.vibratoDepth * std::sin(TWO_PI * spec.vibratoRate * tau);
            }
            phase += inc;
            phase2 += hasVibrato ? (inc * spec.detuneRatio) : omega2;
        }
    }
}

void MidiTrack::renderSoundFontInto(const std::string& sfPath, int bank, int prog, float* out, long long startSample, size_t len) const
{
    std::lock_guard<std::mutex> lock(m_sfMutex);
    if (!ensureSoundFontReady(sfPath, bank, prog)) {
        return;
    }

    auto* s = reinterpret_cast<fluid_synth_t*>(m_fluidSynth);
    const double rate = GetRate();
    const long long endSample = startSample + static_cast<long long>(len);

    long long cur = m_sfCursorSample;
    if (cur < 0 || startSample < cur || startSample - cur > static_cast<long long>(rate * 3.0)) {
        fluid_synth_all_notes_off(s, 0);
        cur = startSample;
        // Trigger notes that are already sustaining at window start (e.g. seek into a note).
        const auto notes = m_synthSnapshot.load(std::memory_order_acquire);
        if (notes) {
            for (const auto& n : *notes) {
                const double noteEnd = n.startTime + n.duration;
                if (n.startTime <= (startSample / rate) && noteEnd > (startSample / rate)) {
                    fluid_synth_noteon(s, 0, n.pitch, n.velocity);
                }
            }
        }
    }

    std::vector<float> tmpL(len, 0.0f), tmpR(len, 0.0f);
    const auto notes = m_synthSnapshot.load(std::memory_order_acquire);
    while (cur < endSample) {
        long long nextT = endSample;
        if (notes) {
            for (const auto& n : *notes) {
                const long long ns = static_cast<long long>(std::llround(n.startTime * rate));
                const long long ne = static_cast<long long>(std::llround((n.startTime + n.duration) * rate));
                if (ns > cur && ns < nextT) {
                    nextT = ns;
                }
                if (ne > cur && ne < nextT) {
                    nextT = ne;
                }
            }
        }

        const int frames = static_cast<int>(nextT - cur);
        if (frames > 0) {
            const size_t offset = static_cast<size_t>(cur - startSample);
            fluid_synth_write_float(s, frames, tmpL.data() + offset, 0, 1, tmpR.data() + offset, 0, 1);
        }

        if (nextT < endSample && notes) {
            for (const auto& n : *notes) {
                const long long ne = static_cast<long long>(std::llround((n.startTime + n.duration) * rate));
                if (ne == nextT) {
                    fluid_synth_noteoff(s, 0, n.pitch);
                }
            }
            for (const auto& n : *notes) {
                const long long ns = static_cast<long long>(std::llround(n.startTime * rate));
                if (ns == nextT) {
                    fluid_synth_noteon(s, 0, n.pitch, n.velocity);
                }
            }
        }
        cur = nextT;
        m_sfCursorSample = cur;
    }

    for (size_t i = 0; i < len; ++i) {
        out[i] += 0.5f * (tmpL[i] + tmpR[i]);
    }
}

namespace au3_midi
{
void RenderProceduralNote(const MidiInstrumentSpec& spec, int pitch, int velocity, double durationSec,
                          double sampleRate, std::vector<float>& leftOut, std::vector<float>& rightOut)
{
    const size_t len = static_cast<size_t>(std::max(1.0, durationSec * sampleRate));
    leftOut.assign(len, 0.0f);
    rightOut.assign(len, 0.0f);

    double normH[6];
    double hSum = 0.0;
    for (double w : spec.harmonics) {
        hSum += w;
    }
    hSum = std::max(1e-6, hSum);
    for (int k = 0; k < 6; ++k) {
        normH[k] = spec.harmonics[k] / hSum;
    }

    pitch = std::clamp(pitch, 0, 127);
    velocity = std::clamp(velocity, 1, 127);
    const double freq = 440.0 * std::pow(2.0, (pitch - 69) / 12.0);
    const double omega = TWO_PI * freq / sampleRate;
    const double attack = std::max(0.001, std::min(spec.attackSec, durationSec * 0.45));
    const double release = std::max(0.005, std::min(spec.releaseSec * 1.5, durationSec * 0.45));
    const double amp = (static_cast<double>(velocity) / 127.0) * 0.35;

    double phase = 0.0;
    double phase2 = 0.0;
    double decayEnv = 1.0 - spec.sustain;
    const double decayMul = spec.decayRate > 0.0 ? std::exp(-spec.decayRate / sampleRate) : 1.0;

    for (size_t i = 0; i < len; ++i) {
        const double tau = i / sampleRate;
        const double remaining = durationSec - tau;
        double env = spec.sustain + decayEnv;
        decayEnv *= decayMul;
        if (tau < attack) {
            env *= tau / attack;
        }
        if (remaining < release) {
            env *= std::max(0.0, remaining / release);
        }

        double sample = normH[0] * std::sin(phase)
                        + normH[1] * std::sin(2.0 * phase)
                        + normH[2] * std::sin(3.0 * phase)
                        + normH[3] * std::sin(4.0 * phase)
                        + normH[4] * std::sin(5.0 * phase)
                        + normH[5] * std::sin(6.0 * phase);
        if (spec.unisonMix > 0.0f) {
            const double u = std::sin(phase2) + 0.5 * std::sin(2.0 * phase2);
            sample = (sample + spec.unisonMix * u * 0.3) / (1.0 + spec.unisonMix * 0.3);
        }

        const float v = static_cast<float>(amp * env * sample);
        leftOut[i] = v;
        rightOut[i] = v;

        double inc = omega;
        if (spec.vibratoDepth > 0.0 && spec.vibratoRate > 0.0) {
            inc *= 1.0 + spec.vibratoDepth * std::sin(TWO_PI * spec.vibratoRate * tau);
        }
        phase += inc;
        phase2 += inc * spec.detuneRatio;
    }
}
}

bool MidiTrack::HandleXMLTag(const std::string_view& tag, const AttributesList& attrs)
{
    if (tag == "miditrack") {
        m_notes.clear();
        m_clips.clear();
        m_nextNoteId = 1;
        m_nextClipId = 1;
        m_activeClipId = 0;
        std::string instRef;
        for (const auto& pair : attrs) {
            const auto& attr = pair.first;
            const auto& value = pair.second;

            double dblValue = 0.0;
            long long int64Value = 0;
            if (Track::HandleCommonXMLAttribute(attr, value)) {
            } else if (PlayableTrack::HandleXMLAttribute(attr, value)) {
            } else if (attr == "volume" && value.TryGet(dblValue)) {
                m_volume = std::clamp(static_cast<float>(dblValue), 0.0f, 4.0f);
            } else if (attr == "pan" && value.TryGet(dblValue)) {
                m_pan = std::clamp(static_cast<float>(dblValue), -1.0f, 1.0f);
            } else if (attr == "instrument") {
                instRef = value.ToString();
            } else if (attr == "rate" && value.TryGet(dblValue)) {
                if (dblValue > 0.0) {
                    m_rate = dblValue;
                }
            } else if (attr == "nextnoteid" && value.TryGet(int64Value)) {
                if (int64Value > 0) {
                    m_nextNoteId = int64Value;
                }
            } else if (attr == "activeclip" && value.TryGet(int64Value)) {
                if (int64Value > 0) {
                    m_activeClipId = int64Value;
                }
            }
        }
        const std::string resolved = InstrumentCatalog::instance().normalizeInstrumentRef(instRef);
        m_instrumentRef.store(std::make_shared<const std::string>(resolved), std::memory_order_relaxed);
        syncSnapshot();
        return true;
    }

    if (tag == "mclip") {
        MidiClipSpan span;
        long long idValue = 0;
        double dblValue = 0.0;
        for (const auto& pair : attrs) {
            const auto& attr = pair.first;
            const auto& value = pair.second;
            if (attr == "id" && value.TryGet(idValue)) {
                span.id = static_cast<int64_t>(idValue);
            } else if (attr == "start" && value.TryGet(dblValue)) {
                span.startTime = std::max(0.0, dblValue);
            } else if (attr == "duration" && value.TryGet(dblValue)) {
                span.duration = std::max(0.0, dblValue);
            }
        }
        if (span.id > 0 && span.duration > 0.0) {
            m_nextClipId = std::max(m_nextClipId, span.id + 1);
            m_clips.push_back(span);
        }
        return true;
    }

    if (tag == "note") {
        MidiNote n;
        long long idValue = 0;
        int intValue = 0;
        double dblValue = 0.0;
        for (const auto& pair : attrs) {
            const std::string_view attr = pair.first;
            const auto& pairVal = pair.second;
            if (attr == "id" && pairVal.TryGet(idValue)) {
                n.id = static_cast<int64_t>(idValue);
            } else if (attr == "pitch" && pairVal.TryGet(intValue)) {
                n.pitch = ClampPitch(intValue);
            } else if (attr == "velocity" && pairVal.TryGet(intValue)) {
                n.velocity = ClampVelocity(intValue);
            } else if (attr == "start" && pairVal.TryGet(dblValue)) {
                n.startTime = std::max(0.0, dblValue);
            } else if (attr == "duration" && pairVal.TryGet(dblValue)) {
                n.duration = std::max(MIN_NOTE_DURATION, dblValue);
            } else if (attr == "channel" && pairVal.TryGet(intValue)) {
                n.channel = ((intValue % NUM_MIDI_CHANNELS) + NUM_MIDI_CHANNELS) % NUM_MIDI_CHANNELS;
            } else if (attr == "clip" && pairVal.TryGet(idValue)) {
                n.clipId = static_cast<int64_t>(idValue);
            }
        }

        if (n.id <= 0 || n.duration <= 0.0) {
            return true;
        }

        if (n.id >= m_nextNoteId) {
            m_nextNoteId = n.id + 1;
        }
        AddNoteInternal(n);
        return true;
    }

    return false;
}

XMLTagHandler* MidiTrack::HandleXMLChild(const std::string_view& tag)
{
    if (tag == "note" || tag == "mclip") {
        return this;
    }
    return nullptr;
}

void MidiTrack::HandleXMLEndTag(const std::string_view& tag)
{
    if (tag == "miditrack") {
        ensureClipSpans();
        syncSnapshot();
    }
}

void MidiTrack::WriteXML(XMLWriter& xmlFile) const
{
    xmlFile.StartTag(wxT("miditrack"));
    Track::WriteCommonXMLAttributes(xmlFile);
    PlayableTrack::WriteXMLAttributes(xmlFile);
    xmlFile.WriteAttr(wxT("volume"), static_cast<double>(m_volume), 12);
    xmlFile.WriteAttr(wxT("pan"), static_cast<double>(m_pan), 12);
    xmlFile.WriteAttr(wxT("instrument"), wxString::FromUTF8(GetInstrumentRef().c_str()));
    xmlFile.WriteAttr(wxT("rate"), m_rate, 17);
    xmlFile.WriteAttr(wxT("nextnoteid"), static_cast<long long>(m_nextNoteId));
    xmlFile.WriteAttr(wxT("activeclip"), static_cast<long long>(m_activeClipId));

    for (const auto& span : m_clips) {
        xmlFile.StartTag(wxT("mclip"));
        xmlFile.WriteAttr(wxT("id"), static_cast<long long>(span.id));
        xmlFile.WriteAttr(wxT("start"), span.startTime, 17);
        xmlFile.WriteAttr(wxT("duration"), span.duration, 17);
        xmlFile.EndTag(wxT("mclip"));
    }

    for (const auto& note : m_notes) {
        xmlFile.StartTag(wxT("note"));
        xmlFile.WriteAttr(wxT("id"), static_cast<long long>(note.id));
        xmlFile.WriteAttr(wxT("pitch"), note.pitch);
        xmlFile.WriteAttr(wxT("velocity"), note.velocity);
        xmlFile.WriteAttr(wxT("start"), note.startTime, 17);
        xmlFile.WriteAttr(wxT("duration"), note.duration, 17);
        xmlFile.WriteAttr(wxT("channel"), note.channel);
        xmlFile.WriteAttr(wxT("clip"), static_cast<long long>(note.clipId));
        xmlFile.EndTag(wxT("note"));
    }

    xmlFile.EndTag(wxT("miditrack"));
}

size_t MidiTrack::NIntervals() const
{
    return m_notes.size();
}

std::shared_ptr<WideChannelGroupInterval> MidiTrack::DoGetInterval(size_t iInterval)
{
    if (iInterval >= m_notes.size()) {
        return {};
    }
    return std::make_shared<Interval>(*this, iInterval);
}

Track::Holder MidiTrack::Clone(bool) const
{
    auto result = std::make_shared<MidiTrack>();
    result->Init(*this);
    result->m_notes = m_notes;
    result->m_clips = m_clips;
    result->m_nextNoteId = m_nextNoteId;
    result->m_nextClipId = m_nextClipId;
    result->m_activeClipId = m_activeClipId;
    result->m_clipLen = m_clipLen;
    result->m_volume = m_volume;
    result->m_pan = m_pan;
    result->m_rate = m_rate;
    result->m_instrumentRef.store(std::make_shared<const std::string>(GetInstrumentRef()), std::memory_order_relaxed);
    result->syncSnapshot();
    return result;
}

Track::Holder MidiTrack::TrackEmptyCopy() const
{
    auto result = std::make_shared<MidiTrack>();
    result->Init(*this);
    result->m_nextNoteId = m_nextNoteId;
    result->m_nextClipId = m_nextClipId;
    result->m_volume = m_volume;
    result->m_pan = m_pan;
    result->m_rate = m_rate;
    result->m_instrumentRef.store(std::make_shared<const std::string>(GetInstrumentRef()), std::memory_order_relaxed);
    result->syncSnapshot();
    return result;
}
