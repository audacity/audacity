#
# Audacity: A Digital Audio Editor
#

# The audio engine of graphs of nodes, over any audio library
declare_module(au4audio)

set(MODULE_SRC
    ${CMAKE_CURRENT_LIST_DIR}/au4audiomodule.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au4audiomodule.h

    ${CMAKE_CURRENT_LIST_DIR}/internal/au4audioengine.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/au4audioengine.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/blockcontext.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/blockcontext.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/busgraph.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/busgraph.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/captureinput.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/captureinput.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/effectscratch.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/effectscratch.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/effectslatency.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/effectslatency.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/effectsnode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/effectsnode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/endoftracknode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/endoftracknode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/gainpannode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/gainpannode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/ieffectscontext.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/iendoftrackcontext.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/imutesolocontext.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/iocallback.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/iocallback.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/metersender.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/metersender.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/metertapnode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/metertapnode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/monitoredinput.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/monitoredinput.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/monitoringcallback.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/monitoringcallback.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/speedchangingdevice.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/speedchangingdevice.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/mutesolonode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/mutesolonode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/playedrange.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/playheadmapper.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/playheadmapper.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/recordingcapture.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/recordingcapture.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/sendnode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/sendnode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/sequentialmixnode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/sequentialmixnode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/sharedoutputnode.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/sharedoutputnode.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/stereo.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/track.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/track.h
)
# Their `using namespace au::au4audio` would leak into other unity-combined sources
set_source_files_properties(${MODULE_SRC} PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)

set(MODULE_LINK
    au3-audio-devices
    au3-bus-track
    au3-clip-processing
    au3-mixer
    audio
    portaudiodevices
    au3wrap
    au3-project
    au3-realtime-effects
    au3-wave-track
    au3-project-rate
    au3-recording
)

if (AU_USE_JUCE)
    set(MODULE_LINK ${MODULE_LINK} jucedevices)
    set(MODULE_DEF ${MODULE_DEF} AU_USE_JUCE)
endif()

setup_module()

if (AU_BUILD_AU4AUDIO_TESTS)
    add_subdirectory(tests)
endif()
