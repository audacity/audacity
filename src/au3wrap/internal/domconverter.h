#pragma once

#include "trackedit/dom/clip.h"
#include "trackedit/dom/track.h"
#include "trackedit/dom/label.h"
#include "trackedit/dom/note.h"

#include "../au3types.h"

namespace au::au3 {
class DomConverter
{
public:

    static trackedit::Clip clip(const Au3WaveTrack* waveTrack, const Au3WaveClip* au3clip);

    static trackedit::Track track(const Au3Track* track);

    static trackedit::Track labelTrack(const Au3LabelTrack* labelTrack);

    static trackedit::Label label(const Au3LabelTrack* labelTrack, const Au3Label* au3label);

    static trackedit::Clip clip(const Au3MidiTrack* midiTrack, const MidiClipSpan* span);

    static trackedit::Note note(const Au3MidiTrack* midiTrack, const Au3MidiNote* midiNote);
};
}
