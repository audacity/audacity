#
# Audacity: A Digital Audio Editor
#

set(MODULE_TEST au4audio_tests)

set(MODULE_TEST_SRC
    ${CMAKE_CURRENT_LIST_DIR}/environment.cpp

    ${CMAKE_CURRENT_LIST_DIR}/busgraph_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/captureinput_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/chainnodes_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/iocallback_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/meters_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/monitoringcallback_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/playheadmapper_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/speedchangingdevice_tests.cpp

    # What the playback module gives the engines to play
    ${CMAKE_SOURCE_DIR}/src/playback/internal/playbackmapper.cpp
    )

set(MODULE_TEST_LINK
    au4audio
    au3wrap
    au3-project
    au3-realtime-effects
    au3-audio-devices
    xenium
    )

set(MODULE_TEST_DATA_ROOT ${CMAKE_CURRENT_LIST_DIR})

include(SetupGTest)
