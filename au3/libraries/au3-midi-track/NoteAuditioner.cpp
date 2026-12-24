/*
 * Note audition implementation.
 */
#include "NoteAuditioner.h"
#include "portaudio.h"

#include <algorithm>
#include <cmath>

#include "fluidsynth.h"
#include "InstrumentCatalog.h"

using namespace std;

namespace {
vector<int> sanitizePitches(const vector<int>& pitches, int maxNotes)
{
    vector<int> uniq = pitches;
    sort(uniq.begin(), uniq.end());
    uniq.erase(unique(uniq.begin(), uniq.end()), uniq.end());
    vector<int> out;
    for (int p : uniq) {
        if (p >= 0 && p <= 127) {
            out.push_back(p);
        }
    }
    maxNotes = std::max(1, maxNotes);
    if (static_cast<int>(out.size()) <= maxNotes) {
        return out;
    }
    // Pick evenly spaced pitches across the selected range so chord character is preserved
    vector<int> sampled;
    for (int i = 0; i < maxNotes; ++i) {
        const size_t idx = static_cast<size_t>(i) * (out.size() - 1) / std::max(1, maxNotes - 1);
        sampled.push_back(out[idx]);
    }
    sort(sampled.begin(), sampled.end());
    return sampled;
}

vector<float> normalizeAndInterleave(const vector<float>& L, const vector<float>& R, float targetPeak)
{
    double peak = 0.0;
    for (size_t i = 0; i < L.size(); ++i) {
        peak = std::max(peak, static_cast<double>(std::max(std::fabs(L[i]), std::fabs(R[i]))));
    }
    const double gain = peak > 1e-6 ? targetPeak / peak : 1.0;
    const size_t n = L.size();
    vector<float> out(n * 2, 0.0f);
    for (size_t i = 0; i < n; ++i) {
        out[2 * i] = static_cast<float>(L[i] * gain);
        out[2 * i + 1] = static_cast<float>(R[i] * gain);
    }
    return out;
}
}

NoteAuditioner::SfHandle::~SfHandle()
{
    if (synth) {
        delete_fluid_synth(reinterpret_cast<fluid_synth_t*>(synth));
    }
    if (settings) {
        delete_fluid_settings(reinterpret_cast<fluid_settings_t*>(settings));
    }
}

NoteAuditioner& NoteAuditioner::instance()
{
    static NoteAuditioner s_instance;
    return s_instance;
}

NoteAuditioner::~NoteAuditioner()
{
    std::lock_guard<std::mutex> lock(m_mutex);
    if (m_stream) {
        Pa_CloseStream(static_cast<PaStream*>(m_stream));
        m_stream = nullptr;
    }
    if (m_paInitialized) {
        Pa_Terminate();
        m_paInitialized = false;
    }
}

vector<float> NoteAuditioner::renderProceduralAuditionPcm(const MidiInstrumentSpec& spec, const vector<int>& pitches,
                                                          int velocity, double durationSec, int maxNotes)
{
    const auto clean = sanitizePitches(pitches, maxNotes);
    if (clean.empty()) {
        return {};
    }
    velocity = std::clamp(velocity, 1, 127);
    durationSec = std::clamp(durationSec, 0.05, 2.0);

    const size_t totalFrames = static_cast<size_t>(durationSec * SAMPLE_RATE);
    vector<float> L(totalFrames, 0.0f), R(totalFrames, 0.0f);
    for (int pitch : clean) {
        vector<float> l1, r1;
        au3_midi::RenderProceduralNote(spec, pitch, velocity, durationSec, SAMPLE_RATE, l1, r1);
        for (size_t i = 0; i < totalFrames; ++i) {
            L[i] += l1[i];
            R[i] += r1[i];
        }
    }
    // Short 4ms edge fades to guarantee click-free playback
    const size_t fade = static_cast<size_t>(0.004 * SAMPLE_RATE);
    for (size_t i = 0; i < std::min(fade, totalFrames); ++i) {
        const float g = static_cast<float>(i) / std::max<size_t>(1, fade);
        L[i] *= g;
        R[i] *= g;
        L[totalFrames - 1 - i] *= g;
        R[totalFrames - 1 - i] *= g;
    }
    return normalizeAndInterleave(L, R, 0.3f);
}

vector<float> NoteAuditioner::renderAuditionPcm(const std::string& instrumentRef, const vector<int>& pitches,
                                                int velocity, double durationSec, int maxNotes)
{
    auto& cat = InstrumentCatalog::instance();
    const string ref = cat.normalizeInstrumentRef(instrumentRef);

    if (!cat.isSoundFontRef(ref)) {
        MidiInstrumentSpec spec;
        cat.getProceduralSpec(ref, spec);
        return renderProceduralAuditionPcm(spec, pitches, velocity, durationSec, maxNotes);
    }

    string sfPath;
    int bank = 0, prog = 0;
    if (!cat.resolveSoundFontRef(ref, sfPath, bank, prog)) {
        MidiInstrumentSpec spec;
        cat.getProceduralSpec("proc:0", spec);
        return renderProceduralAuditionPcm(spec, pitches, velocity, durationSec, maxNotes);
    }

    auto it = m_sfHandles.find(sfPath);
    if (it == m_sfHandles.end()) {
        auto handle = std::make_unique<SfHandle>();
        handle->settings = new_fluid_settings();
        fluid_settings_setnum(reinterpret_cast<fluid_settings_t*>(handle->settings), "synth.sample-rate", SAMPLE_RATE);
        fluid_settings_setint(reinterpret_cast<fluid_settings_t*>(handle->settings), "synth.polyphony", 64);
        fluid_settings_setint(reinterpret_cast<fluid_settings_t*>(handle->settings), "synth.reverb.active", 1);
        handle->synth = new_fluid_synth(reinterpret_cast<fluid_settings_t*>(handle->settings));
        if (handle->synth) {
            handle->sfid = fluid_synth_sfload(reinterpret_cast<fluid_synth_t*>(handle->synth), sfPath.c_str(), 1);
            fluid_synth_set_gain(reinterpret_cast<fluid_synth_t*>(handle->synth), 0.5f);
        }
        handle->sfPath = sfPath;
        it = m_sfHandles.emplace(sfPath, std::move(handle)).first;
    }

    SfHandle& h = *it->second;
    if (!h.synth || h.sfid < 0) {
        return {};
    }

    const auto clean = sanitizePitches(pitches, maxNotes);
    if (clean.empty()) {
        return {};
    }
    velocity = std::clamp(velocity, 1, 127);
    durationSec = std::clamp(durationSec, 0.05, 2.0);

    auto* synth = reinterpret_cast<fluid_synth_t*>(h.synth);
    fluid_synth_all_notes_off(synth, 0);
    if (fluid_synth_program_select(synth, 0, h.sfid, bank, prog) != 0) {
        return {};
    }

    const size_t onFrames = static_cast<size_t>(durationSec * SAMPLE_RATE);
    const size_t tailFrames = static_cast<size_t>(0.12 * SAMPLE_RATE);
    const size_t totalFrames = onFrames + tailFrames;
    vector<float> L(totalFrames, 0.0f), R(totalFrames, 0.0f);

    for (int p : clean) {
        fluid_synth_noteon(synth, 0, p, velocity);
    }

    size_t rendered = 0;
    while (rendered < totalFrames) {
        const int block = static_cast<int>(std::min<size_t>(256, totalFrames - rendered));
        fluid_synth_write_float(synth, block, L.data() + rendered, 0, 1, R.data() + rendered, 0, 1);
        rendered += block;
        if (rendered >= onFrames) {
            for (int p : clean) {
                fluid_synth_noteoff(synth, 0, p);
            }
            // Render remaining tail once
            while (rendered < totalFrames) {
                const int b2 = static_cast<int>(std::min<size_t>(256, totalFrames - rendered));
                fluid_synth_write_float(synth, b2, L.data() + rendered, 0, 1, R.data() + rendered, 0, 1);
                rendered += b2;
            }
            break;
        }
    }

    const size_t fade = static_cast<size_t>(0.004 * SAMPLE_RATE);
    for (size_t i = 0; i < std::min(fade, totalFrames); ++i) {
        const float g = static_cast<float>(i) / std::max<size_t>(1, fade);
        L[i] *= g;
        R[i] *= g;
        L[totalFrames - 1 - i] *= g;
        R[totalFrames - 1 - i] *= g;
    }
    return normalizeAndInterleave(L, R, 0.3f);
}

size_t NoteAuditioner::readSamples(float* out, size_t samplesNeeded)
{

    size_t r = m_readIdx.load(std::memory_order_relaxed);
    const size_t w = m_writeIdx.load(std::memory_order_acquire);
    size_t avail = (w >= r) ? (w - r) : (RING_SAMPLES - r + w);
    avail -= (avail % 2);

    const size_t toCopy = std::min(samplesNeeded, avail);
    for (size_t i = 0; i < toCopy; ++i) {
        out[i] = m_ring[(r + i) % RING_SAMPLES];
    }
    for (size_t i = toCopy; i < samplesNeeded; ++i) {
        out[i] = 0.0f;
    }

    m_readIdx.store((r + toCopy) % RING_SAMPLES, std::memory_order_release);
    return toCopy;
}

namespace {
int noteAuditionerPaCallback(const void*, void* output, unsigned long frameCount,
                             const PaStreamCallbackTimeInfo*, PaStreamCallbackFlags, void* userData)
{
    auto* self = static_cast<NoteAuditioner*>(userData);
    self->readSamples(static_cast<float*>(output), static_cast<size_t>(frameCount) * 2);
    return paContinue;
}
}

bool NoteAuditioner::ensureStreamLocked()
{
    if (m_disabled) {
        return false;
    }
    if (m_stream) {
        return true;
    }

    if (!m_paInitialized) {
        if (Pa_Initialize() != paNoError) {
            m_disabled = true;
            return false;
        }
        m_paInitialized = true;
    }

    const PaDeviceIndex dev = Pa_GetDefaultOutputDevice();
    if (dev == paNoDevice) {
        m_disabled = true;
        return false;
    }

    PaStreamParameters outParams;
    outParams.device = dev;
    outParams.channelCount = 2;
    outParams.sampleFormat = paFloat32;
    const PaDeviceInfo* info = Pa_GetDeviceInfo(dev);
    outParams.suggestedLatency = info ? info->defaultLowOutputLatency : 0.03;
    outParams.hostApiSpecificStreamInfo = nullptr;

    outParams.suggestedLatency = info ? std::max(info->defaultHighOutputLatency, 0.04) : 0.05;

    PaStream* stream = nullptr;
    PaError err = Pa_OpenStream(&stream, nullptr, &outParams, SAMPLE_RATE, 256, paDitherOff, &noteAuditionerPaCallback, this);
    if (err != paNoError && info && std::abs(info->defaultSampleRate - SAMPLE_RATE) > 1.0) {
        stream = nullptr;
        err = Pa_OpenStream(&stream, nullptr, &outParams, info->defaultSampleRate, 256, paDitherOff, &noteAuditionerPaCallback, this);
    }
    if (err != paNoError || !stream) {
        if (stream) {
            Pa_CloseStream(stream);
        }
        // Do not permanently disable: a later audition can succeed once an output device is available.
        return false;
    }
    if (Pa_StartStream(stream) != paNoError) {
        Pa_CloseStream(stream);
        return false;
    }
    m_stream = stream;
    return true;
}

void NoteAuditioner::pushPcmLocked(const vector<float>& interleaved)
{
    if (interleaved.empty()) {
        return;
    }
    ensureStreamLocked();

    size_t w = m_writeIdx.load(std::memory_order_relaxed);
    // Replace still-queued audition audio so pitch changes feel immediate.
    m_readIdx.store(w, std::memory_order_release);

    const size_t count = std::min(interleaved.size(), RING_SAMPLES - 2);
    for (size_t i = 0; i < count; ++i) {
        m_ring[(w + i) % RING_SAMPLES] = interleaved[i];
    }
    m_writeIdx.store((w + count) % RING_SAMPLES, std::memory_order_release);
}

void NoteAuditioner::audition(const std::string& instrumentRef, const vector<int>& pitches, int velocity,
                              double durationSec, int maxNotes)
{
    std::lock_guard<std::mutex> lock(m_mutex);
    const vector<float> pcm = renderAuditionPcm(instrumentRef, pitches, velocity, durationSec, maxNotes);
    pushPcmLocked(pcm);
}

void NoteAuditioner::auditionProceduralSpec(const MidiInstrumentSpec& spec, const vector<int>& pitches, int velocity,
                                            double durationSec)
{
    std::lock_guard<std::mutex> lock(m_mutex);
    const vector<float> pcm = renderProceduralAuditionPcm(spec, pitches, velocity, durationSec, 8);
    pushPcmLocked(pcm);
}
