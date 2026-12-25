/*
 * Lightweight note audition player for MIDI editor feedback (note selection, pitch shift).
 * Renders short PCM clips offline and plays them through a dedicated PortAudio output stream.
 */
#pragma once

#include <atomic>
#include <map>
#include <memory>
#include <mutex>
#include <string>
#include <vector>

#include "MidiInstrumentSpec.h"

class MIDI_TRACK_API NoteAuditioner
{
public:
    static NoteAuditioner& instance();

    //! Render stereo interleaved float PCM for given pitches with an instrument reference.
    std::vector<float> renderAuditionPcm(const std::string& instrumentRef, const std::vector<int>& pitches,
                                         int velocity, double durationSec = 0.38, int maxNotes = 8);

    //! Render stereo interleaved float PCM from raw procedural timbre parameters.
    std::vector<float> renderProceduralAuditionPcm(const MidiInstrumentSpec& spec, const std::vector<int>& pitches,
                                                  int velocity, double durationSec = 0.38, int maxNotes = 8);

    //! Play pitches immediately with instrument tone, replacing any still-queued audition audio.
    void audition(const std::string& instrumentRef, const std::vector<int>& pitches, int velocity,
                  double durationSec = 0.38, int maxNotes = 8);

    void auditionProceduralSpec(const MidiInstrumentSpec& spec, const std::vector<int>& pitches, int velocity,
                                double durationSec = 0.42);

    ~NoteAuditioner();

private:
    struct SfHandle
    {
        void* settings = nullptr;
        void* synth = nullptr;
        int sfid = -1;
        std::string sfPath;
        ~SfHandle();
    };

    NoteAuditioner() = default;
    bool ensureStreamLocked();
    void pushPcmLocked(const std::vector<float>& interleaved);

public:
    size_t readSamples(float* out, size_t samples);

private:


    std::mutex m_mutex;
    std::map<std::string, std::unique_ptr<SfHandle>> m_sfHandles;

    static constexpr double SAMPLE_RATE = 44100.0;
    static constexpr size_t RING_SAMPLES = 2 * 131072; // ~6 seconds stereo
    std::vector<float> m_ring = std::vector<float>(RING_SAMPLES, 0.0f);
    std::atomic<size_t> m_readIdx{ 0 };
    std::atomic<size_t> m_writeIdx{ 0 };

    void* m_stream{ nullptr };
    bool m_paInitialized = false;
    bool m_disabled = false;
};
