/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <vector>

#include "../trackedittypes.h"

namespace au::trackedit {
constexpr int MIDI_PITCH_MIN = 0;
constexpr int MIDI_PITCH_MAX = 127;
constexpr int MIDI_VELOCITY_MIN = 1;
constexpr int MIDI_VELOCITY_MAX = 127;
constexpr int DEFAULT_NOTE_VELOCITY = 100;
constexpr double MIN_NOTE_DURATION = 0.01;

//! MIDI note domain object. Times are absolute timeline positions in seconds.
struct Note
{
    NoteKey key;
    int pitch = 60;
    int velocity = DEFAULT_NOTE_VELOCITY;
    double startTime = 0.0;
    double duration = 0.0;
    int channel = 0;

    double endTime() const { return startTime + duration; }
    bool isValid() const { return key.isValid(); }
    bool operator==(const Note&) const = default;
};

using Notes = std::vector<Note>;
}
