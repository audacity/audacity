#[[
Provides time-stretching and pitch-shifting functionality.

Based on the more versatile time-stretching from StaffPad, but tailored for the needs of Audacity.
]]

set( TARGET au3-time-and-pitch )

set( SOURCES
   SpeedChangers/PassthroughSpeedChanger.cpp
   SpeedChangers/PassthroughSpeedChanger.h
   SpeedChangers/ResamplingSpeedChanger.cpp
   SpeedChangers/ResamplingSpeedChanger.h
   SpeedChangers/SpeedChangerFactory.cpp
   SpeedChangers/SpeedChangerSwitch.cpp
   SpeedChangers/SpeedChangerSwitch.h
   SpeedChangers/TimeStretchingSpeedChanger.cpp
   SpeedChangers/TimeStretchingSpeedChanger.h
   StaffPad/CircularSampleBuffer.h
   StaffPad/FourierTransform_pffft.cpp
   StaffPad/FourierTransform_pffft.h
   StaffPad/SamplesFloat.h
   StaffPad/SimdComplexConversions_sse2.h
   StaffPad/SimdTypes.h
   StaffPad/SimdTypes_neon.h
   StaffPad/SimdTypes_scalar.h
   StaffPad/SimdTypes_sse2.h
   StaffPad/TimeAndPitch.h
   StaffPad/TimeAndPitch.cpp
   StaffPad/TimeAndPitch.h
   StaffPad/VectorOps.h
   AudioContainer.cpp
   AudioContainer.h
   DummyFormantShifterLogger.cpp
   DummyFormantShifterLogger.h
   FormantShifter.cpp
   FormantShifter.h
   FormantShifterLogger.cpp
   FormantShifterLogger.h
   FormantShifterLoggerInterface.h
   ISpeedChanger.h
   SpeedChangerFactory.h
   StaffPadTimeAndPitch.cpp
   StaffPadTimeAndPitch.h
   TimeAndPitchExperimentalSettings.cpp
   TimeAndPitchExperimentalSettings.h
   TimeAndPitchInterface.cpp
   TimeAndPitchInterface.h
)
set( LIBRARIES
PRIVATE
   au3-files
   au3-math
   au3-preferences
   au3-strings
   au3-utility
   pffft
   wxBase
)
audacity_library( ${TARGET} "${SOURCES}" "${LIBRARIES}"
   "" ""
)
