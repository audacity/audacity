/*
 * Timbre and envelope parameters for procedural MIDI synth presets.
 */
#pragma once

#ifndef MIDI_TRACK_API
#if defined(_WIN32) && defined(AUDACITY_DLL)
#define MIDI_TRACK_API __declspec(dllexport)
#else
#define MIDI_TRACK_API
#endif
#endif

struct MIDI_TRACK_API MidiInstrumentSpec
{
    float harmonics[6] = { 1.0f, 0.4f, 0.2f, 0.1f, 0.05f, 0.02f };
    double attackSec = 0.01;
    double decayRate = 2.0;
    double sustain = 0.5;
    double releaseSec = 0.05;
    double vibratoRate = 0.0;
    double vibratoDepth = 0.0;
    double detuneRatio = 1.0;
    float unisonMix = 0.0f;
};

#include <vector>

namespace au3_midi
{
//! Render a single procedural synth note into stereo float buffers (audition / offline preview).
void RenderProceduralNote(const MidiInstrumentSpec& spec, int pitch, int velocity, double durationSec,
                          double sampleRate, std::vector<float>& leftOut, std::vector<float>& rightOut);
}
