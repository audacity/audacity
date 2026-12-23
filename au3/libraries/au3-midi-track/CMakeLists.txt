#[[
MIDI track holding notes, with built-in software synthesis for playback
and Standard MIDI File import/export.
]]

set( TARGET au3-midi-track )

set( SOURCES
   MidiTrack.cpp
   MidiTrack.h
)

set( LIBRARIES
PUBLIC
   au3-math
   au3-mixer
   au3-playable-track
   au3-track
PRIVATE
   au3-preferences
   au3-project
   au3-strings
   au3-xml
   portsmf
   wxBase
)

audacity_library( ${TARGET} "${SOURCES}" "${LIBRARIES}"
   "" ""
)
