/*
 * MIDI track with a simple note list and software synthesis for playback.
 */
#pragma once

#include <atomic>
#include <memory>
#include <string>
#include <vector>

#include "au3-mixer/AudioIOSequences.h"
#include "au3-playable-track/PlayableTrack.h"
#include "au3-track/Track.h"

class AudacityProject;

//! A single MIDI note on a track. Times are absolute timeline positions in seconds.
struct MIDI_TRACK_API MidiNote
{
    int64_t id = 0;
    int pitch = 60;      //!< MIDI key 0..127 (69 = A4 = 440 Hz)
    int velocity = 100;  //!< MIDI velocity 1..127
    double startTime = 0.0; //!< seconds
    double duration = 0.0;  //!< seconds, always > 0
    int channel = 0;        //!< MIDI channel 0..15
};

class MIDI_TRACK_API MidiTrack final : public UniqueChannelTrack<PlayableTrack>, public PlayableSequence
{
public:
    static constexpr double MIN_NOTE_DURATION = 0.01;
    static constexpr double DEFAULT_RATE = 44100.0;

    static constexpr int NUM_INSTRUMENTS = 12;

    static wxString GetDefaultName();

    static int ClampInstrument(int instrument);
    static int GmProgramForInstrument(int instrument);
    static int InstrumentForGmProgram(int gmProgram);

    //! Construct and attach registered track attachments (for XML project loading)
    static MidiTrack* New(AudacityProject& project);

    static MidiTrack* Create(TrackList& trackList, const wxString& name);
    static MidiTrack* Create(TrackList& trackList);

    MidiTrack();
    MidiTrack(const MidiTrack&) = delete;
    MidiTrack& operator=(const MidiTrack&) = delete;
    ~MidiTrack() override;

    using Holder = std::shared_ptr<MidiTrack>;

    const TypeInfo& GetTypeInfo() const override;
    static const TypeInfo& ClassTypeInfo();

    const std::vector<MidiNote>& GetNotes() const { return m_notes; }
    const MidiNote* FindNote(int64_t noteId) const;
    int64_t NewNoteId() { return m_nextNoteId++; }
    int64_t AddNote(const MidiNote& note);
    std::vector<int64_t> AddNotes(const std::vector<MidiNote>& notes);
    bool UpdateNote(const MidiNote& note);
    std::vector<int64_t> UpdateNotes(const std::vector<MidiNote>& notes); //!< returns ids of changed notes
    bool RemoveNoteById(int64_t noteId);
    std::vector<int64_t> RemoveNotes(const std::vector<int64_t>& noteIds); //!< returns ids of removed notes
    void ClearNotes();
    void NotifyNotesChanged();
    void BuildAttachments();

    void MoveTo(double o) override;
    void ShiftBy(double t0, double delta) override;
    using ChannelGroup::ShiftBy;

    Track::Holder Cut(double t0, double t1, bool moveClips) override;
    Track::Holder Copy(double t0, double t1, bool forClipboard = true) const override;
    void Clear(double t0, double t1, bool moveClips) override;
    void Paste(double t, const Track& src, bool moveClips) override;
    void Silence(double t0, double t1, ProgressReporter reportProgress = {}) override;
    void InsertSilence(double t, double len) override;

    Track::Holder PasteInto(AudacityProject& project, TrackList& list) const override;

    bool ImportMIDI(const wxString& fileName);
    bool ExportMIDI(const wxString& fileName, double tempoBpm) const;

    // Volume, pan and software instrument
    void SetVolume(float volume);
    void SetPan(float pan);
    float GetPan() const { return m_pan; }

    //! Built-in software instrument preset index (0..NUM_INSTRUMENTS-1)
    int GetInstrument() const { return m_instrument.load(std::memory_order_relaxed); }
    void SetInstrument(int instrument);

    // PlayableSequence / WideSampleSequence
    const ChannelGroup* FindChannelGroup() const override { return this; }
    bool GetSolo() const override { return PlayableTrack::GetSolo(); }
    bool GetMute() const override { return PlayableTrack::GetMute(); }

    size_t NChannels() const override { return 1; }
    float GetChannelVolume(int channel) const override;
    float GetVolume() const override { return m_volume; }
    double GetStartTime() const override;
    double GetEndTime() const override;
    double GetRate() const override { return m_rate; }
    sampleFormat WidestEffectiveFormat() const override { return floatSample; }
    bool HasTrivialEnvelope() const override { return true; }
    void GetEnvelopeValues(double* buffer, size_t bufferLen, double t0, bool backwards) const override;

    AudioGraph::ChannelType GetChannelType() const override { return AudioGraph::MonoChannel; }

    bool DoGet(size_t iChannel, size_t nBuffers, const samplePtr buffers[], sampleFormat format,
               sampleCount start, size_t len, bool backwards, fillFormat fill = FillFormat::fillZero,
               bool mayThrow = true, sampleCount* pNumWithinClips = nullptr) const override;

    // XMLTagHandler
    bool HandleXMLTag(const std::string_view& tag, const AttributesList& attrs) override;
    XMLTagHandler* HandleXMLChild(const std::string_view& tag) override;
    void HandleXMLEndTag(const std::string_view& tag) override;
    void WriteXML(XMLWriter& xmlFile) const override;

    size_t NIntervals() const override;

private:
    struct Interval;
    std::shared_ptr<WideChannelGroupInterval> DoGetInterval(size_t iInterval) override;

    Track::Holder Clone(bool backup) const override;
    Track::Holder TrackEmptyCopy() const override;

    static int ClampPitch(int pitch);
    static int ClampVelocity(int velocity);
    void AddNoteInternal(const MidiNote& note);
    void syncSnapshot() const;
    double clipLengthOf(const MidiTrack& other) const;

    std::vector<MidiNote> m_notes;
    int64_t m_nextNoteId{ 1 };
    double m_clipLen{ 0.0 }; //!< region length stored by Copy(), in seconds
    float m_volume{ 1.0f };
    float m_pan{ 0.0f };
    double m_rate{ DEFAULT_RATE };
    std::atomic<int> m_instrument{ 0 };

    //! Immutable note snapshot read by the audio thread without locking.
    //! Updated on the main thread after every modification.
    mutable std::atomic<std::shared_ptr<const std::vector<MidiNote>>> m_synthSnapshot;
};

ENUMERATE_TRACK_TYPE(MidiTrack);
