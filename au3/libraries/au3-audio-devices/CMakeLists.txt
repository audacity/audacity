#[[
A library linking PortAudio and sufficient for querying the existing audio
input/output devices and finding their preferred sample rates.

Also a place to store global settings related to the preferred device.

Also abstract class Meter for communicating buffers of samples for display
purposes.

Does not contain an audio engine.
]]

set( TARGET au3-audio-devices )

set( SOURCES
   AudioDeviceSettings.cpp
   AudioDeviceSettings.h
   AudioIOBase.cpp
   AudioIOBase.h
   DeviceChange.cpp
   DeviceChange.h
   DeviceManager.cpp
   DeviceManager.h
   DeviceMixer.cpp
   DeviceMixer.h
   IMeterSender.h
   InterleavedSpeedChanger.cpp
   InterleavedSpeedChanger.h
   VarispeedDevice.cpp
   VarispeedDevice.h
)
set( LIBRARIES
PUBLIC
   au3-preferences
   au3-time-and-pitch
   au3-utility
   # Keep public: AudioIOBase.h tests USE_PORTMIXER.
   # Client libraries who include this header otherwise will get a different
   # memory layout of the AudioIOBase class.
   $<$<BOOL:${AU_USE_PORTMIXER}>:portmixer>
PRIVATE
   au3-basic-ui
   au3-strings
   portaudio::portaudio
   wxBase
)
audacity_library( ${TARGET} "${SOURCES}" "${LIBRARIES}"
   "" ""
)
