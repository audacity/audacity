/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <algorithm>
#include <cmath>
#include <memory>
#include <vector>

#include <QFile>
#include <QTemporaryDir>

#include "au3-midi-track/MidiTrack.h"
#include "au3-midi-track/InstrumentCatalog.h"
#include "au3-midi-track/NoteAuditioner.h"
#include "au3-xml/XMLWriter.h"
#include "au3wrap/internal/au3project.h"
#include "au3wrap/internal/domconverter.h"

#include "project/tests/testtools.h"

using namespace au;
using namespace au::au3;

namespace
{
MidiNote makeMidiNote(int pitch, double start, double dur, int velocity = 100, int channel = 0)
{
    MidiNote n;
    n.pitch = pitch;
    n.startTime = start;
    n.duration = dur;
    n.velocity = velocity;
    n.channel = channel;
    return n;
}

std::vector<MidiNote> sortedNotesByStart(const MidiTrack& track)
{
    auto notes = track.GetNotes();
    std::sort(notes.begin(), notes.end(), [](const MidiNote& a, const MidiNote& b) { return a.startTime < b.startTime; });
    return notes;
}

class MidiTrackTests : public ::testing::Test
{
protected:
    void SetUp() override
    {
        m_tempDir = std::make_unique<QTemporaryDir>();
        ASSERT_TRUE(m_tempDir->isValid());
        m_au3ProjectAccessor = std::make_shared<au::au3::Au3ProjectAccessor>(muse::modularity::globalCtx());
        const std::string source = (muse::String::fromUtf8(trackedit_tests_DATA_ROOT) + "/data/empty.aup4").toStdString();
        m_workingPath = (m_tempDir->path() + "/midi_working.aup4").toStdString();
        m_savedPath = (m_tempDir->path() + "/midi_saved.aup4").toStdString();
        testtools::removeProjectIfExists(m_workingPath);
        testtools::copyFile(source, m_workingPath);
        ASSERT_TRUE(m_au3ProjectAccessor->load(muse::io::path_t(m_workingPath), false).success());
    }

    void TearDown() override
    {
        Au3TrackList::Get(projectRef()).Clear();
        m_au3ProjectAccessor->close();
        testtools::removeProjectIfExists(m_workingPath);
        testtools::removeProjectIfExists(m_savedPath);
        m_tempDir.reset();
    }

    Au3Project& projectRef() const
    {
        return *reinterpret_cast<Au3Project*>(m_au3ProjectAccessor->au3ProjectPtr());
    }

    std::shared_ptr<au::au3::Au3ProjectAccessor> m_au3ProjectAccessor;
    std::unique_ptr<QTemporaryDir> m_tempDir;
    std::string m_workingPath;
    std::string m_savedPath;
};
}

TEST_F(MidiTrackTests, AddUpdateRemoveNotesClampsAndAssignsUniqueIds)
{
    auto track = std::make_shared<MidiTrack>();
    EXPECT_EQ(track->GetNotes().size(), 0u);
    EXPECT_DOUBLE_EQ(track->GetEndTime(), 0.0);

    const int64_t id1 = track->AddNote(makeMidiNote(200, -1.5, 0.0001, 0, 25));
    const int64_t id2 = track->AddNote(makeMidiNote(-10, 2.0, 0.5, 200, -3));

    EXPECT_GT(id1, 0);
    EXPECT_NE(id1, id2);
    EXPECT_EQ(track->GetNotes().size(), 2u);

    const MidiNote* n1 = track->FindNote(id1);
    ASSERT_NE(n1, nullptr);
    EXPECT_EQ(n1->pitch, 127);
    EXPECT_DOUBLE_EQ(n1->startTime, 0.0);
    EXPECT_DOUBLE_EQ(n1->duration, MidiTrack::MIN_NOTE_DURATION);
    EXPECT_EQ(n1->velocity, 1);
    EXPECT_GE(n1->channel, 0);
    EXPECT_LT(n1->channel, 16);

    MidiNote upd = makeMidiNote(64, 3.0, 0.75, 90, 2);
    upd.id = id2;
    EXPECT_TRUE(track->UpdateNote(upd));
    const MidiNote* n2 = track->FindNote(id2);
    ASSERT_NE(n2, nullptr);
    EXPECT_EQ(n2->pitch, 64);
    EXPECT_DOUBLE_EQ(n2->startTime, 3.0);
    EXPECT_DOUBLE_EQ(n2->duration, 0.75);

    EXPECT_TRUE(track->RemoveNoteById(id1));
    EXPECT_FALSE(track->RemoveNoteById(id1));
    EXPECT_EQ(track->GetNotes().size(), 1u);
}

TEST_F(MidiTrackTests, DuplicateClonesNotesAndEditingStateIndependently)
{
    auto track = std::make_shared<MidiTrack>();
    track->SetName(wxT("Cloned MIDI"));
    track->SetVolume(0.75f);
    track->SetPan(-0.4f);
    track->SetMute(true);
    track->AddNote(makeMidiNote(60, 1.0, 0.5, 110));
    track->AddNote(makeMidiNote(67, 2.0, 0.25, 80));

    Track::Holder dupHolder = track->Duplicate();
    auto dup = std::dynamic_pointer_cast<MidiTrack>(dupHolder);
    ASSERT_NE(dup, nullptr);
    EXPECT_EQ(dup->GetId(), track->GetId());
    EXPECT_EQ(dup->GetNotes().size(), 2u);
    EXPECT_FLOAT_EQ(dup->GetVolume(), 0.75f);
    EXPECT_FLOAT_EQ(dup->GetPan(), -0.4f);
    EXPECT_TRUE(dup->GetMute());

    track->ClearNotes();
    EXPECT_EQ(track->GetNotes().size(), 0u);
    EXPECT_EQ(dup->GetNotes().size(), 2u);
}

TEST_F(MidiTrackTests, CopyCutPasteClearAndTimeSpansBehaveConsistently)
{
    auto track = std::make_shared<MidiTrack>();
    track->AddNote(makeMidiNote(60, 0.5, 0.4));
    track->AddNote(makeMidiNote(62, 2.0, 0.4));
    track->AddNote(makeMidiNote(64, 3.0, 0.4));

    EXPECT_DOUBLE_EQ(track->GetStartTime(), 0.5);
    EXPECT_DOUBLE_EQ(track->GetEndTime(), 3.4);
    EXPECT_EQ(track->NIntervals(), 3u);

    auto copiedMidi = std::dynamic_pointer_cast<MidiTrack>(track->Copy(1.0, 2.5));
    ASSERT_NE(copiedMidi, nullptr);
    ASSERT_EQ(copiedMidi->GetNotes().size(), 1u);
    // Copy normalizes to region start (2.0 - 1.0 = 1.0)
    EXPECT_DOUBLE_EQ(copiedMidi->GetNotes().front().startTime, 1.0);

    track->Paste(5.0, *copiedMidi, false);
    EXPECT_EQ(track->GetNotes().size(), 4u);
    // Pasting at 5.0 places copied note at 5.0 + 1.0 = 6.0
    const auto notes = sortedNotesByStart(*track);
    EXPECT_DOUBLE_EQ(notes.back().startTime, 6.0);

    std::vector<int64_t> ids;
    for (const auto& n : track->GetNotes()) {
        ids.push_back(n.id);
    }
    std::sort(ids.begin(), ids.end());
    EXPECT_EQ(std::adjacent_find(ids.begin(), ids.end()), ids.end());

    auto cutMidi = std::dynamic_pointer_cast<MidiTrack>(track->Cut(5.0, 7.0, false));
    ASSERT_NE(cutMidi, nullptr);
    EXPECT_EQ(cutMidi->GetNotes().size(), 1u);
    EXPECT_EQ(track->GetNotes().size(), 3u);

    // Ripple clear [0, 1) removes the 0.5 note and shifts later notes left by 1.0
    track->Clear(0.0, 1.0, true);
    EXPECT_EQ(track->GetNotes().size(), 2u);
    const auto shifted = sortedNotesByStart(*track);
    EXPECT_DOUBLE_EQ(shifted.front().startTime, 1.0);
    EXPECT_DOUBLE_EQ(shifted.back().startTime, 2.0);

    track->InsertSilence(0.0, 2.5);
    const auto inserted = sortedNotesByStart(*track);
    EXPECT_DOUBLE_EQ(inserted.front().startTime, 3.5);
}

TEST_F(MidiTrackTests, SoftwareSynthesisProducesAudioOnlyDuringNotes)
{
    auto track = std::make_shared<MidiTrack>();
    track->SetInstrumentRef("proc:0");
    // Note plays from 0.2s to 0.7s (A4 = 440Hz)
    track->AddNote(makeMidiNote(69, 0.2, 0.5, 110));

    const size_t rate = 44100;
    std::vector<float> buffer(rate, 0.0f);
    const samplePtr ptrs[1] = { reinterpret_cast<samplePtr>(buffer.data()) };

    // Before note start: all silence
    sampleCount within = sampleCount(0);
    ASSERT_TRUE(track->DoGet(0, 1, ptrs, floatSample, sampleCount(0), rate / 10, false, FillFormat::fillZero, true, &within));
    for (size_t i = 0; i < rate / 10; ++i) {
        ASSERT_EQ(buffer[i], 0.0f) << "Expected silence before note start at sample " << i;
    }

    // During note: non-zero, bounded samples with audible RMS
    std::fill(buffer.begin(), buffer.end(), 0.0f);
    const size_t len = rate / 2;
    ASSERT_TRUE(track->DoGet(0, 1, ptrs, floatSample, sampleCount(static_cast<int64_t>(0.25 * rate)), len, false,
                             FillFormat::fillZero, true, &within));
    double maxAbs = 0.0;
    double rmsSum = 0.0;
    for (size_t i = 0; i < len; ++i) {
        maxAbs = std::max(maxAbs, std::abs(static_cast<double>(buffer[i])));
        rmsSum += buffer[i] * buffer[i];
    }
    EXPECT_GT(maxAbs, 0.01);
    EXPECT_LE(maxAbs, 1.0);
    EXPECT_GT(std::sqrt(rmsSum / len), 0.01);

    // After note end: silence
    std::fill(buffer.begin(), buffer.end(), 42.0f);
    ASSERT_TRUE(track->DoGet(0, 1, ptrs, floatSample, sampleCount(static_cast<int64_t>(0.8 * rate)), rate / 10, false,
                             FillFormat::fillZero, true, &within));
    for (size_t i = 0; i < rate / 10; ++i) {
        ASSERT_EQ(buffer[i], 0.0f) << "Expected silence after note end at sample " << i;
    }
}

TEST_F(MidiTrackTests, MidFileExportImportRoundTripPreservesNotes)
{
    QTemporaryDir dir;
    ASSERT_TRUE(dir.isValid());
    const std::string midiPath = (dir.path() + "/export_test.mid").toStdString();

    auto track = std::make_shared<MidiTrack>();
    track->AddNote(makeMidiNote(60, 0.0, 0.5, 100));
    track->AddNote(makeMidiNote(64, 0.5, 0.25, 80, 1));
    track->AddNote(makeMidiNote(67, 1.0, 1.0, 120, 2));
    track->AddNote(makeMidiNote(48, 0.25, 0.125, 64, 9));

    ASSERT_TRUE(track->ExportMIDI(wxString::FromUTF8(midiPath.c_str()), 120.0));

    QFile f(QString::fromStdString(midiPath));
    ASSERT_TRUE(f.open(QIODevice::ReadOnly));
    const QByteArray header = f.read(4);
    EXPECT_EQ(header, QByteArray("MThd"));
    f.close();

    auto imported = std::make_shared<MidiTrack>();
    ASSERT_TRUE(imported->ImportMIDI(wxString::FromUTF8(midiPath.c_str())));

    const auto orig = sortedNotesByStart(*track);
    const auto got = sortedNotesByStart(*imported);
    ASSERT_EQ(got.size(), orig.size());
    for (size_t i = 0; i < orig.size(); ++i) {
        EXPECT_EQ(got[i].pitch, orig[i].pitch) << "pitch mismatch at " << i;
        EXPECT_EQ(got[i].velocity, orig[i].velocity) << "velocity mismatch at " << i;
        EXPECT_EQ(got[i].channel, orig[i].channel) << "channel mismatch at " << i;
        EXPECT_NEAR(got[i].startTime, orig[i].startTime, 0.01) << "start mismatch at " << i;
        EXPECT_NEAR(got[i].duration, orig[i].duration, 0.01) << "duration mismatch at " << i;
    }

    auto missing = std::make_shared<MidiTrack>();
    EXPECT_FALSE(missing->ImportMIDI(wxString::FromUTF8((dir.path() + "/nonexistent.mid").toStdString().c_str())));
}

TEST_F(MidiTrackTests, ImportMidiTempoDefaultsAndExplicitTempoAreHonored)
{
    QTemporaryDir dir;
    ASSERT_TRUE(dir.isValid());

    // Build a format-0 SMF at 480 PPQ with one note spanning 240 ticks (0.5 beats).
    // Optional tempo meta event is placed at tick 0 before the note-on.
    auto writeSmf = [](const std::string& path, const std::vector<uint8_t>& tempoMeta) {
        std::vector<uint8_t> trackData;
        auto append = [&trackData](std::initializer_list<uint8_t> bytes) { trackData.insert(trackData.end(), bytes); };
        if (!tempoMeta.empty()) {
            append({ 0x00, 0xFF, 0x51, 0x03 });
            trackData.insert(trackData.end(), tempoMeta.begin(), tempoMeta.end());
        }
        append({
            0x00, 0x90, 0x3C, 0x64,             // delta 0: note-on C4 vel 100
            0x81, 0x70, 0x80, 0x3C, 0x00,       // delta 240: note-off C4
            0x00, 0xFF, 0x2F, 0x00              // delta 0: end of track
        });

        std::vector<uint8_t> file = {
            'M', 'T', 'h', 'd', 0x00, 0x00, 0x00, 0x06, 0x00, 0x00, 0x00, 0x01, 0x01, 0xE0,
            'M', 'T', 'r', 'k',
            0x00, 0x00, 0x00, static_cast<uint8_t>(trackData.size())
        };
        file.insert(file.end(), trackData.begin(), trackData.end());

        QFile f(QString::fromStdString(path));
        if (!f.open(QIODevice::WriteOnly)) {
            return false;
        }
        return f.write(reinterpret_cast<const char*>(file.data()), static_cast<qint64>(file.size())) == static_cast<qint64>(file.size());
    };

    // 1) No tempo meta event: SMF spec defaults to 120 BPM -> 0.5 beats = 0.25 s
    const std::string noTempoPath = (dir.path() + "/no_tempo.mid").toStdString();
    ASSERT_TRUE(writeSmf(noTempoPath, {}));
    auto noTempoTrack = std::make_shared<MidiTrack>();
    ASSERT_TRUE(noTempoTrack->ImportMIDI(wxString::FromUTF8(noTempoPath.c_str())));
    ASSERT_EQ(noTempoTrack->GetNotes().size(), 1u);
    EXPECT_NEAR(noTempoTrack->GetNotes()[0].startTime, 0.0, 1e-6);
    EXPECT_NEAR(noTempoTrack->GetNotes()[0].duration, 0.25, 0.01);

    // 2) Explicit 100 BPM tempo (600000 us/beat = 0x09 0x27 0xC0) -> 0.5 beats = 0.3 s
    const std::string bpm100Path = (dir.path() + "/bpm100.mid").toStdString();
    ASSERT_TRUE(writeSmf(bpm100Path, { 0x09, 0x27, 0xC0 }));
    auto bpm100Track = std::make_shared<MidiTrack>();
    ASSERT_TRUE(bpm100Track->ImportMIDI(wxString::FromUTF8(bpm100Path.c_str())));
    ASSERT_EQ(bpm100Track->GetNotes().size(), 1u);
    EXPECT_NEAR(bpm100Track->GetNotes()[0].duration, 0.3, 0.01);

    // 3) Truncated / corrupt MIDI payload fails cleanly
    const std::string corruptPath = (dir.path() + "/corrupt.mid").toStdString();
    {
        QFile f(QString::fromStdString(corruptPath));
        ASSERT_TRUE(f.open(QIODevice::WriteOnly));
        f.write("MThd\x00\x00", 6);
        f.close();
    }
    auto corruptTrack = std::make_shared<MidiTrack>();
    EXPECT_FALSE(corruptTrack->ImportMIDI(wxString::FromUTF8(corruptPath.c_str())));
}

TEST_F(MidiTrackTests, InstrumentRefsCloneAndRoundTripGmProgram)
{
    auto& cat = InstrumentCatalog::instance();
    cat.initialize();

    auto track = std::make_shared<MidiTrack>();
    EXPECT_FALSE(track->GetInstrumentRef().empty());

    track->SetInstrumentRef("proc:4");
    EXPECT_EQ(track->GetInstrumentRef(), "proc:4");

    // Unknown refs normalize to catalog default
    track->SetInstrumentRef("nonexistent-ref");
    EXPECT_EQ(track->GetInstrumentRef(), cat.defaultInstrumentRef());

    track->SetInstrumentRef("proc:4");
    auto dup = std::dynamic_pointer_cast<MidiTrack>(track->Duplicate());
    ASSERT_NE(dup, nullptr);
    EXPECT_EQ(dup->GetInstrumentRef(), "proc:4");

    // MIDI export/import writes GM program change and selects matching SoundFont GM preset (or synth fallback)
    track->AddNote(makeMidiNote(60, 0.0, 0.5, 100));
    QTemporaryDir dir;
    ASSERT_TRUE(dir.isValid());
    const std::string midiPath = (dir.path() + "/instrument_roundtrip.mid").toStdString();
    ASSERT_TRUE(track->ExportMIDI(wxString::FromUTF8(midiPath.c_str()), 120.0));

    auto imported = std::make_shared<MidiTrack>();
    ASSERT_TRUE(imported->ImportMIDI(wxString::FromUTF8(midiPath.c_str())));
    const std::string expectedImportRef = cat.findEntry("sf:gm:0:48") ? "sf:gm:0:48" : "proc:4";
    EXPECT_EQ(imported->GetInstrumentRef(), expectedImportRef);
    ASSERT_EQ(imported->GetNotes().size(), 1u);
}

TEST_F(MidiTrackTests, SoftwareInstrumentsProduceDistinctBoundedAudio)
{
    auto render = [](const std::string& ref) {
        auto track = std::make_shared<MidiTrack>();
        track->SetInstrumentRef(ref);
        track->AddNote(makeMidiNote(60, 0.0, 0.4, 100));
        std::vector<float> buf(22050, 0.0f);
        const samplePtr ptrs[1] = { reinterpret_cast<samplePtr>(buf.data()) };
        sampleCount within(0);
        track->DoGet(0, 1, ptrs, floatSample, sampleCount(0), 22050, false, FillFormat::fillZero, true, &within);
        return buf;
    };

    const auto piano = render("proc:0");
    const auto strings = render("proc:4");
    const auto organ = render("proc:3");

    double maxDiffPianoStrings = 0.0;
    double maxAbs = 0.0;
    for (size_t i = 0; i < piano.size(); ++i) {
        maxDiffPianoStrings = std::max(maxDiffPianoStrings, std::abs(static_cast<double>(piano[i] - strings[i])));
        maxAbs = std::max(maxAbs, std::abs(static_cast<double>(organ[i])));
        EXPECT_LE(std::abs(piano[i]), 0.95f);
        EXPECT_LE(std::abs(strings[i]), 0.95f);
    }
    EXPECT_GT(maxDiffPianoStrings, 0.02);
    EXPECT_GT(maxAbs, 0.01);
}

TEST_F(MidiTrackTests, Aup4SaveAndReloadPreservesInstrumentAndClips)
{
    testtools::removeProjectIfExists(m_savedPath);
    auto& tracks = Au3TrackList::Get(projectRef());
    MidiTrack* track = ::MidiTrack::Create(tracks, wxT("Lead"));
    track->SetInstrumentRef("proc:7");
    track->AddNote(makeMidiNote(64, 0.5, 0.5, 105));
    track->AddNote(makeMidiNote(67, 0.75, 0.5, 95));
    track->EnsureClipSpans();

    const size_t spansBefore = track->GetClipSpans().size();
    ASSERT_GE(spansBefore, 1u);
    const double firstSpanStart = track->GetClipSpans()[0].startTime;

    ASSERT_TRUE(m_au3ProjectAccessor->save(muse::io::path_t(m_savedPath)));

    auto loadedAccessor = std::make_shared<au::au3::Au3ProjectAccessor>(muse::modularity::globalCtx());
    ASSERT_TRUE(loadedAccessor->load(muse::io::path_t(m_savedPath), false).success());
    auto& loadedPrj = *reinterpret_cast<Au3Project*>(loadedAccessor->au3ProjectPtr());

    const MidiTrack* loadedMidi = nullptr;
    for (auto* t : Au3TrackList::Get(loadedPrj)) {
        if (auto* mt = dynamic_cast<MidiTrack*>(t)) {
            loadedMidi = mt;
            break;
        }
    }
    ASSERT_NE(loadedMidi, nullptr);
    EXPECT_EQ(loadedMidi->GetInstrumentRef(), "proc:7");
    ASSERT_EQ(loadedMidi->GetClipSpans().size(), spansBefore);
    EXPECT_NEAR(loadedMidi->GetClipSpans()[0].startTime, firstSpanStart, 1e-9);

    loadedAccessor->close();
    testtools::removeProjectIfExists(m_savedPath);
}

TEST_F(MidiTrackTests, Aup4SaveAndReloadPreservesMidiTracksAndNotes)
{
    testtools::removeProjectIfExists(m_savedPath);

    auto& tracks = Au3TrackList::Get(projectRef());
    MidiTrack* track = ::MidiTrack::Create(tracks, wxT("Lead Synth"));
    track->SetVolume(0.8f);
    track->SetPan(-0.25f);
    track->AddNote(makeMidiNote(60, 0.5, 0.25, 110, 0));
    track->AddNote(makeMidiNote(72, 1.25, 0.5, 90, 3));
    track->AddNote(makeMidiNote(36, 2.0, 1.0, 64, 9));

    const trackedit::Track domainTrack = DomConverter::track(track);
    ASSERT_EQ(domainTrack.type, trackedit::TrackType::Midi);
    EXPECT_FLOAT_EQ(domainTrack.pan, -0.25f);
    EXPECT_FALSE(domainTrack.mute);

    ASSERT_TRUE(m_au3ProjectAccessor->save(muse::io::path_t(m_savedPath)));

    auto loadedAccessor = std::make_shared<au::au3::Au3ProjectAccessor>(muse::modularity::globalCtx());
    const muse::Ret loadRet = loadedAccessor->load(muse::io::path_t(m_savedPath), false);
    ASSERT_TRUE(loadRet.success()) << loadRet.text();

    auto& loadedAu3Project = *reinterpret_cast<Au3Project*>(loadedAccessor->au3ProjectPtr());
    const MidiTrack* loadedMidiTrack = nullptr;
    for (auto* t : Au3TrackList::Get(loadedAu3Project)) {
        if (auto* mt = dynamic_cast<MidiTrack*>(t)) {
            loadedMidiTrack = mt;
            break;
        }
    }

    ASSERT_NE(loadedMidiTrack, nullptr) << "MidiTrack tag was not restored from saved .aup4 project";
    EXPECT_EQ(loadedMidiTrack->GetName(), wxT("Lead Synth"));
    ASSERT_EQ(loadedMidiTrack->GetNotes().size(), 3u);
    EXPECT_NEAR(loadedMidiTrack->GetVolume(), 0.8f, 1e-5);
    EXPECT_NEAR(loadedMidiTrack->GetPan(), -0.25f, 1e-5);

    const auto expected = sortedNotesByStart(*track);
    const auto actual = sortedNotesByStart(*loadedMidiTrack);
    ASSERT_EQ(actual.size(), expected.size());
    for (size_t i = 0; i < expected.size(); ++i) {
        EXPECT_EQ(actual[i].pitch, expected[i].pitch);
        EXPECT_EQ(actual[i].velocity, expected[i].velocity);
        EXPECT_EQ(actual[i].channel, expected[i].channel);
        EXPECT_EQ(actual[i].id, expected[i].id);
        EXPECT_NEAR(actual[i].startTime, expected[i].startTime, 1e-9);
        EXPECT_NEAR(actual[i].duration, expected[i].duration, 1e-9);
    }

    loadedAccessor->close();
    testtools::removeProjectIfExists(m_savedPath);
}

TEST_F(MidiTrackTests, SoundFontInstrumentsRenderAudioAndAuditionPcm)
{
    auto& cat = InstrumentCatalog::instance();
    if (cat.defaultGmSoundFontPath().empty()) {
        GTEST_SKIP() << "No system GM SoundFont installed";
    }

    auto track = std::make_shared<MidiTrack>();
    const std::string ref = InstrumentCatalog::makeSfRef("gm", 0, 0); // Acoustic Grand Piano preset 0
    ASSERT_NE(cat.findEntry(ref), nullptr);
    track->SetInstrumentRef(ref);
    EXPECT_EQ(track->GetInstrumentRef(), ref);

    track->AddNote(makeMidiNote(60, 0.0, 0.5, 100));
    track->AddNote(makeMidiNote(64, 0.5, 0.5, 90));
    track->PrepareInstrument();

    const size_t rate = 44100;
    std::vector<float> buf(rate, 0.0f);
    const samplePtr ptrs[1] = { reinterpret_cast<samplePtr>(buf.data()) };
    sampleCount within(0);
    ASSERT_TRUE(track->DoGet(0, 1, ptrs, floatSample, sampleCount(0), rate / 2, false, FillFormat::fillZero, true, &within));
    double maxAbs = 0.0;
    for (float v : buf) {
        maxAbs = std::max(maxAbs, std::abs(static_cast<double>(v)));
    }
    EXPECT_GT(maxAbs, 0.001);
    EXPECT_LE(maxAbs, 0.95);

    // Offline audition rendering with applied SoundFont tone and group chord
    auto& auditioner = NoteAuditioner::instance();
    const std::vector<float> pcm = auditioner.renderAuditionPcm(ref, { 60, 64, 67 }, 100, 0.35);
    ASSERT_FALSE(pcm.empty());
    EXPECT_EQ(pcm.size() % 2, 0u);
    double pcmPeak = 0.0;
    for (float v : pcm) {
        pcmPeak = std::max(pcmPeak, std::abs(static_cast<double>(v)));
    }
    EXPECT_GT(pcmPeak, 0.1);
    EXPECT_LE(pcmPeak, 0.4);
}

TEST_F(MidiTrackTests, DrawingNotesAcrossGapsExtendsSingleOriginalClip)
{
    auto track = std::make_shared<MidiTrack>();
    track->AddNote(makeMidiNote(60, 0.2, 0.4, 100));
    track->AddNote(makeMidiNote(62, 4.5, 0.3, 90));
    track->AddNote(makeMidiNote(64, 12.0, 0.5, 80));

    ASSERT_EQ(track->GetClipSpans().size(), 1u);
    const auto& span = track->GetClipSpans()[0];
    EXPECT_NEAR(span.startTime, 0.2, 1e-6);
    EXPECT_GE(span.endTime(), 12.5 - 1e-6);
    for (const auto& n : track->GetNotes()) {
        EXPECT_EQ(n.clipId, span.id);
    }
}

TEST_F(MidiTrackTests, CreateRegionAddsSeparateClipMoveClampsAtZeroAndDeleteIsIsolated)
{
    auto track = std::make_shared<MidiTrack>();
    const int64_t r1 = track->CreateRegion(0.0, 1.0);
    track->AddNotes({ makeMidiNote(60, 0.1, 0.4, 100), makeMidiNote(62, 0.5, 0.4, 100) });

    const int64_t r2 = track->CreateRegion(10.0, 2.0);
    track->AddNotes({ makeMidiNote(64, 10.2, 0.5, 90), makeMidiNote(65, 10.8, 0.5, 90) });

    ASSERT_EQ(track->GetClipSpans().size(), 2u);
    ASSERT_EQ(track->GetNotes().size(), 4u);

    ASSERT_TRUE(track->ShiftNotesInSpan(r2, -50.0));
    const MidiClipSpan* sp2 = track->FindClipSpan(r2);
    ASSERT_NE(sp2, nullptr);
    EXPECT_NEAR(sp2->startTime, 0.0, 1e-6);
    double nA = -1, nB = -1;
    for (const auto& n : track->GetNotes()) {
        if (n.pitch == 64) nA = n.startTime;
        if (n.pitch == 65) nB = n.startTime;
    }
    EXPECT_GE(nA, 0.0);
    EXPECT_GE(nB, 0.0);
    EXPECT_NEAR(nB - nA, 0.6, 1e-6);

    EXPECT_TRUE(track->RemoveRegionAndNotes(r1));
    EXPECT_EQ(track->FindClipSpan(r1), nullptr);
    EXPECT_NE(track->FindClipSpan(r2), nullptr);
    ASSERT_EQ(track->GetNotes().size(), 2u);
    for (const auto& n : track->GetNotes()) {
        EXPECT_EQ(n.clipId, r2);
    }
}

TEST_F(MidiTrackTests, PastedClipStaysSeparateFromExistingClipsEvenWhenAdjacent)
{
    auto track = std::make_shared<MidiTrack>();
    const int64_t rA = track->CreateRegion(0.0, 1.0);
    track->AddNote(makeMidiNote(60, 0.2, 0.4, 100));

    const int64_t rB = track->CreateRegion(10.0, 1.0);
    track->AddNote(makeMidiNote(72, 10.2, 0.4, 100));
    ASSERT_EQ(track->GetClipSpans().size(), 2u);

    auto copiedHolder = track->Copy(10.0, 11.0);
    auto copied = std::dynamic_pointer_cast<MidiTrack>(copiedHolder);
    ASSERT_NE(copied, nullptr);
    track->Paste(3.0, *copied, false);

    ASSERT_EQ(track->GetClipSpans().size(), 3u);
    ASSERT_EQ(track->GetNotes().size(), 3u);
    bool hasHighPitchInNewSpan = false;
    for (const auto& n : track->GetNotes()) {
        EXPECT_NE(track->FindClipSpan(n.clipId), nullptr);
        if (n.pitch == 72 && std::abs(n.startTime - 3.2) < 0.05) {
            hasHighPitchInNewSpan = true;
        }
    }
    EXPECT_TRUE(hasHighPitchInNewSpan);
    EXPECT_NE(track->FindClipSpan(rA), nullptr);
    EXPECT_NE(track->FindClipSpan(rB), nullptr);
}

TEST_F(MidiTrackTests, ClipSpansCopyPasteClearAndShiftBehaveConsistently)
{
    auto track = std::make_shared<MidiTrack>();
    track->CreateRegion(0.0, 1.2);
    track->AddNotes({ makeMidiNote(60, 0.2, 0.4, 100), makeMidiNote(62, 0.6, 0.3, 90) });
    track->CreateRegion(5.0, 1.0);
    track->AddNote(makeMidiNote(64, 5.0, 0.5, 80));

    ASSERT_EQ(track->GetClipSpans().size(), 2u);
    const auto spans = track->GetClipSpans();

    EXPECT_TRUE(track->ShiftNotesInSpan(spans[0].id, 2.0));
    const MidiClipSpan* shifted = track->FindClipSpan(spans[0].id);
    ASSERT_NE(shifted, nullptr);
    EXPECT_NEAR(shifted->startTime, spans[0].startTime + 2.0, 1e-6);

    auto copiedHolder = track->Copy(shifted->startTime, shifted->endTime());
    auto copied = std::dynamic_pointer_cast<MidiTrack>(copiedHolder);
    ASSERT_NE(copied, nullptr);

    auto dest = std::make_shared<MidiTrack>();
    dest->Paste(20.0, *copied, false);
    ASSERT_EQ(dest->GetNotes().size(), 2u);
    ASSERT_EQ(dest->GetClipSpans().size(), 1u);
    EXPECT_GE(dest->GetClipSpans()[0].startTime, 20.0 - 0.01);

    const int64_t secondId = track->GetClipSpans().back().id;
    track->RemoveRegionAndNotes(spans[0].id);
    EXPECT_EQ(track->FindClipSpan(spans[0].id), nullptr);
    EXPECT_NE(track->FindClipSpan(secondId), nullptr);
    EXPECT_EQ(track->GetNotes().size(), 1u);
}

TEST_F(MidiTrackTests, CatalogCustomTonePersistenceAndAuditionRender)
{
    QTemporaryDir sfDir;
    QTemporaryDir presetDir;
    ASSERT_TRUE(sfDir.isValid() && presetDir.isValid());

    auto& cat = InstrumentCatalog::instance();
    cat.setUserDirectories(sfDir.path().toStdString(), presetDir.path().toStdString());

    MidiInstrumentSpec spec;
    spec.harmonics[0] = 1.0f;
    spec.harmonics[1] = 0.7f;
    spec.harmonics[2] = 0.5f;
    spec.attackSec = 0.02;
    spec.sustain = 0.8;

    const std::string ref = cat.saveCustomTone("My Test Tone", spec, "#61d9a4");
    EXPECT_TRUE(ref.rfind("procu:") == 0);
    ASSERT_NE(cat.findEntry(ref), nullptr);

    // Persisted to JSON on disk and reloadable via reloadUserFiles
    bool jsonFound = false;
    for (const auto& entry : std::filesystem::directory_iterator(sfDir.path().toStdString().empty() ? "." : presetDir.path().toStdString())) {
        if (entry.path().extension() == ".json") {
            jsonFound = true;
        }
    }
    EXPECT_TRUE(jsonFound);

    cat.reloadUserFiles();
    EXPECT_NE(cat.findEntry(ref), nullptr);
    MidiInstrumentSpec loadedSpec;
    ASSERT_TRUE(cat.getProceduralSpec(ref, loadedSpec));
    EXPECT_NEAR(loadedSpec.sustain, 0.8, 1e-4);

    // Custom spec renders audible PCM without opening audio hardware
    auto& aud = NoteAuditioner::instance();
    const auto pcm = aud.renderProceduralAuditionPcm(spec, { 60, 67 }, 100, 0.3);
    ASSERT_FALSE(pcm.empty());
    double peak = 0.0;
    for (float v : pcm) {
        peak = std::max(peak, std::abs(static_cast<double>(v)));
    }
    EXPECT_GT(peak, 0.05);

    // Restore empty user dirs so singleton doesn't leak temp paths into other tests
    cat.setUserDirectories("", "");
}

namespace {
void sfAppendLE16(QByteArray& b, uint16_t v)
{
    b.append(char(v & 0xFF));
    b.append(char((v >> 8) & 0xFF));
}

void sfAppendLE32(QByteArray& b, uint32_t v)
{
    for (int s = 0; s < 32; s += 8) {
        b.append(char((v >> s) & 0xFF));
    }
}

QByteArray sfRiffChunk(const char* id, const QByteArray& payload)
{
    QByteArray out(id, 4);
    sfAppendLE32(out, static_cast<uint32_t>(payload.size()));
    out.append(payload);
    return out;
}

QByteArray sfListChunk(const char* type, const QByteArray& payload)
{
    QByteArray inner(type, 4);
    inner.append(payload);
    return sfRiffChunk("LIST", inner);
}

QByteArray sfName20(const char* name)
{
    QByteArray out(name);
    while (out.size() < 20) {
        out.append(char(0));
    }
    return out.left(20);
}

QByteArray buildMiniSoundFont()
{
    constexpr int SR = 22050;
    QByteArray smpl;
    for (int wave = 0; wave < 2; ++wave) {
        for (int i = 0; i < SR; ++i) {
            const double t = static_cast<double>(i) / SR;
            const double v = (wave == 0)
                ? 16000.0 * std::sin(2.0 * M_PI * 261.626 * t)
                : 9000.0 * std::sin(2.0 * M_PI * 261.626 * t) + 6000.0 * std::sin(4.0 * M_PI * 261.626 * t);
            sfAppendLE16(smpl, static_cast<uint16_t>(static_cast<int16_t>(v)));
        }
        smpl.append(QByteArray(92, char(0)));
    }
    const uint32_t totalSmplSamples = static_cast<uint32_t>(smpl.size() / 2);

    QByteArray ifil, isng, inam;
    sfAppendLE16(ifil, 2);
    sfAppendLE16(ifil, 1);
    isng.append("EMU8000\0", 8);
    inam.append("Mini Test SF2\0", 14);

    const QByteArray info = sfListChunk("INFO", sfRiffChunk("ifil", ifil) + sfRiffChunk("isng", isng) + sfRiffChunk("INAM", inam));
    const QByteArray sdta = sfListChunk("sdta", sfRiffChunk("smpl", smpl));

    QByteArray phdr;
    phdr.append(sfName20("Test Lead"));
    sfAppendLE16(phdr, 0); sfAppendLE16(phdr, 0); sfAppendLE16(phdr, 0); sfAppendLE32(phdr, 0); sfAppendLE32(phdr, 0); sfAppendLE32(phdr, 0);
    phdr.append(sfName20("Test Strings"));
    sfAppendLE16(phdr, 24); sfAppendLE16(phdr, 0); sfAppendLE16(phdr, 1); sfAppendLE32(phdr, 0); sfAppendLE32(phdr, 0); sfAppendLE32(phdr, 0);
    phdr.append(sfName20("EOP"));
    sfAppendLE16(phdr, 0); sfAppendLE16(phdr, 0); sfAppendLE16(phdr, 2); sfAppendLE32(phdr, 0); sfAppendLE32(phdr, 0); sfAppendLE32(phdr, 0);

    QByteArray pbag, pgen, pmod, inst, ibag, imod, igen, shdr;
    sfAppendLE16(pbag, 0); sfAppendLE16(pbag, 0);
    sfAppendLE16(pbag, 1); sfAppendLE16(pbag, 0);
    sfAppendLE16(pbag, 2); sfAppendLE16(pbag, 0);
    pmod = QByteArray(10, char(0));
    sfAppendLE16(pgen, 41); sfAppendLE16(pgen, 0);
    sfAppendLE16(pgen, 41); sfAppendLE16(pgen, 1);
    sfAppendLE16(pgen, 0); sfAppendLE16(pgen, 0);

    inst.append(sfName20("LeadInst")); sfAppendLE16(inst, 0);
    inst.append(sfName20("StrInst")); sfAppendLE16(inst, 1);
    inst.append(sfName20("EOI")); sfAppendLE16(inst, 2);
    sfAppendLE16(ibag, 0); sfAppendLE16(ibag, 0);
    sfAppendLE16(ibag, 1); sfAppendLE16(ibag, 0);
    sfAppendLE16(ibag, 2); sfAppendLE16(ibag, 0);
    imod = QByteArray(10, char(0));
    sfAppendLE16(igen, 53); sfAppendLE16(igen, 0);
    sfAppendLE16(igen, 53); sfAppendLE16(igen, 1);
    sfAppendLE16(igen, 0); sfAppendLE16(igen, 0);

    auto addShdr = [&](const char* nm, uint32_t start, uint32_t end, uint32_t sr) {
        shdr.append(sfName20(nm));
        sfAppendLE32(shdr, start); sfAppendLE32(shdr, end); sfAppendLE32(shdr, start); sfAppendLE32(shdr, end);
        sfAppendLE32(shdr, sr);
        shdr.append(char(60)); shdr.append(char(0));
        sfAppendLE16(shdr, 0); sfAppendLE16(shdr, 1);
    };
    addShdr("sample0", 0, SR, SR);
    addShdr("sample1", SR + 46, SR * 2 + 46, SR);
    addShdr("EOS", totalSmplSamples, totalSmplSamples, 0);

    const QByteArray pdtaPayload = sfRiffChunk("phdr", phdr) + sfRiffChunk("pbag", pbag) + sfRiffChunk("pmod", pmod)
        + sfRiffChunk("pgen", pgen) + sfRiffChunk("inst", inst) + sfRiffChunk("ibag", ibag) + sfRiffChunk("imod", imod)
        + sfRiffChunk("igen", igen) + sfRiffChunk("shdr", shdr);
    QByteArray body("sfbk", 4);
    body.append(info);
    body.append(sdta);
    body.append(sfListChunk("pdta", pdtaPayload));
    return sfRiffChunk("RIFF", body);
}
} // namespace

TEST_F(MidiTrackTests, UserSoundFontUploadCatalogIndexingAndPlayback)
{
    QTemporaryDir srcDir, sfDir, presetDir;
    ASSERT_TRUE(srcDir.isValid() && sfDir.isValid() && presetDir.isValid());

    const QString srcPath = srcDir.path() + "/custombank.sf2";
    {
        QFile f(srcPath);
        ASSERT_TRUE(f.open(QIODevice::WriteOnly));
        ASSERT_TRUE(f.write(buildMiniSoundFont()) > 0);
        f.close();
    }

    auto& cat = InstrumentCatalog::instance();
    cat.setUserDirectories(sfDir.path().toStdString(), presetDir.path().toStdString());

    std::vector<std::string> importedRefs;
    ASSERT_TRUE(cat.importSoundFontFile(srcPath.toStdString(), &importedRefs));

    const std::string ref0 = InstrumentCatalog::makeSfRef("custombank.sf2", 0, 0);
    const std::string ref24 = InstrumentCatalog::makeSfRef("custombank.sf2", 0, 24);
    const auto* e0 = cat.findEntry(ref0);
    const auto* e24 = cat.findEntry(ref24);
    ASSERT_NE(e0, nullptr);
    ASSERT_NE(e24, nullptr);
    EXPECT_EQ(e0->name, "Test Lead");
    EXPECT_EQ(e24->name, "Test Strings");
    EXPECT_EQ(e0->group, std::string("custombank"));
    ASSERT_EQ(importedRefs.size(), 2u);

    auto track = std::make_shared<MidiTrack>();
    track->SetInstrumentRef(ref24);
    EXPECT_EQ(track->GetInstrumentRef(), ref24);
    track->AddNote(makeMidiNote(60, 0.0, 0.4, 110));

    const size_t rate = 22050;
    std::vector<float> buf(rate, 0.0f);
    const samplePtr ptrs[1] = { reinterpret_cast<samplePtr>(buf.data()) };
    sampleCount within(0);
    ASSERT_TRUE(track->DoGet(0, 1, ptrs, floatSample, sampleCount(0), rate, false, FillFormat::fillZero, true, &within));
    double peak = 0.0;
    for (float v : buf) {
        peak = std::max(peak, std::abs(static_cast<double>(v)));
    }
    EXPECT_GT(peak, 0.001);

    const std::vector<float> aud = NoteAuditioner::instance().renderAuditionPcm(ref0, { 64 }, 100, 0.3);
    EXPECT_FALSE(aud.empty());

    cat.setUserDirectories("", "");
}

TEST_F(MidiTrackTests, LiveAuditionRendersIntoOutputRingAndReplacesQueuedChimes)
{
    auto& aud = NoteAuditioner::instance();
    aud.audition("proc:3", { 60, 67 }, 110, 0.35);

    std::vector<float> out(4096 * 2, 0.0f);
    const size_t read = aud.readSamples(out.data(), out.size());
    EXPECT_GT(read, 0u);
    double peak = 0.0;
    for (size_t i = 0; i < read; ++i) {
        peak = std::max(peak, std::abs(static_cast<double>(out[i])));
    }
    EXPECT_GT(peak, 0.05);

    aud.audition("proc:4", { 72 }, 110, 0.25);
    std::vector<float> out2(512, 0.0f);
    EXPECT_GT(aud.readSamples(out2.data(), out2.size()), 0u);
}
