/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <array>

#include "global/types/translatablestring.h"

namespace au::trackedit {
//! A built-in software instrument preset selectable on a MIDI track.
//! `id` and `gmProgram` mirror the presets in au3-midi-track (`MidiTrack`).
struct SoftwareInstrument
{
    int id;
    muse::TranslatableString name;
    int gmProgram;
    const char* colorHex;
};

inline constexpr std::size_t SOFTWARE_INSTRUMENT_COUNT = 12;

inline const std::array<SoftwareInstrument, SOFTWARE_INSTRUMENT_COUNT>& availableSoftwareInstruments()
{
    //: Context "midi-instrument" - names of built-in software instruments
    static const std::array<SoftwareInstrument, SOFTWARE_INSTRUMENT_COUNT> INSTRUMENTS = { {
        { 0, muse::TranslatableString("midi-instrument", "Grand Piano"), 0, "#5b8ff9" },
        { 1, muse::TranslatableString("midi-instrument", "Electric Piano"), 4, "#61d9a4" },
        { 2, muse::TranslatableString("midi-instrument", "Marimba"), 12, "#f6bd16" },
        { 3, muse::TranslatableString("midi-instrument", "Organ"), 16, "#7262fd" },
        { 4, muse::TranslatableString("midi-instrument", "Strings"), 48, "#e8684a" },
        { 5, muse::TranslatableString("midi-instrument", "Warm Pad"), 89, "#6dc8ec" },
        { 6, muse::TranslatableString("midi-instrument", "Synth Lead"), 81, "#f08bb4" },
        { 7, muse::TranslatableString("midi-instrument", "Synth Brass"), 62, "#ff9d4d" },
        { 8, muse::TranslatableString("midi-instrument", "Bass"), 33, "#9270ca" },
        { 9, muse::TranslatableString("midi-instrument", "Acoustic Guitar"), 24, "#d4a76a" },
        { 10, muse::TranslatableString("midi-instrument", "Flute"), 73, "#5ad8a6" },
        { 11, muse::TranslatableString("midi-instrument", "Chiptune"), 80, "#c2c8d5" },
    } };
    return INSTRUMENTS;
}

inline int clampSoftwareInstrument(int instrumentId)
{
    return instrumentId < 0 ? 0 : (instrumentId >= static_cast<int>(SOFTWARE_INSTRUMENT_COUNT) ? static_cast<int>(SOFTWARE_INSTRUMENT_COUNT) - 1 : instrumentId);
}

inline const SoftwareInstrument& softwareInstrument(int instrumentId)
{
    return availableSoftwareInstruments()[clampSoftwareInstrument(instrumentId)];
}
}
