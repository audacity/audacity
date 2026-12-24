#
# Audacity: A Digital Audio Editor
#

muse_create_module(record NO_UNITY)

target_sources(record PRIVATE
    #public
    recordmodule.cpp
    recordmodule.h
    recorderrors.h
    irecordconfiguration.h
    irecordcontroller.h
    irecordmetercontroller.h
    irecord.h
    itimedrecordingscenario.h
    iaudioinput.h
    recordcommands.h
    timedrecordingtypes.h

    #internal
    internal/recordcommandsregister.cpp
    internal/recordcommandsregister.h
    internal/recordcommandsstate.cpp
    internal/recordcommandsstate.h
    internal/recordconfiguration.cpp
    internal/recordconfiguration.h
    internal/recordcontroller.cpp
    internal/recordcontroller.h
    internal/recordmetercontroller.cpp
    internal/recordmetercontroller.h
    internal/recordingplaybackmapper.cpp
    internal/recordingplaybackmapper.h
    internal/timedrecordingscenario.cpp
    internal/timedrecordingscenario.h
    internal/timedrecordingformatter.cpp
    internal/timedrecordingformatter.h

    #internal/au3
    internal/au3/au3audioinput.cpp
    internal/au3/au3audioinput.h
    internal/au3/au3record.cpp
    internal/au3/au3record.h
    internal/au3/au3recordingtracks.cpp
    internal/au3/au3recordingtracks.h
)

target_link_libraries(record PRIVATE
        au3wrap
        au3-audio-devices
        au3-label-track
        au3-project-file-io
        au3-project-history
        au3-project-rate
        au3-recording
        au3-clip-processing
        au3-strings
        au3-time-frequency-selection
        au3-track
        au3-wave-track
)

add_subdirectory(qml/Audacity/Record)

if (AU_BUILD_RECORD_TESTS)
    add_subdirectory(tests)
endif()
