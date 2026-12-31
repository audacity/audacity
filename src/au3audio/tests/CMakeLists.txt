#
# Audacity: A Digital Audio Editor
#

set(MODULE_TEST au3audio_tests)

set(MODULE_TEST_SRC
    ${CMAKE_CURRENT_LIST_DIR}/environment.cpp

    ${CMAKE_CURRENT_LIST_DIR}/au3audiodrivercontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/audioengineswitcher_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3audioio_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/capturerouting_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/defaultplaybackpolicy_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/heardframes_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/mixer_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/playbackqueuedepth_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/resample_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/speedchangers_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/speedchangerswitch_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/timequeue_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/fakespeedchanger.h
    ${CMAKE_CURRENT_LIST_DIR}/varispeeddevice_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/mocks/audioenginemock.h

    ${CMAKE_CURRENT_LIST_DIR}/../../au3wrap/tests/tracktemplatefactory.cpp
    )

set(MODULE_TEST_LINK
    audio
    au3audio
    portaudiodevices
    au3wrap
    au3-audio-io
    au3-time-and-pitch
    au3-clip-processing
    au3-mixer
    au3-time-frequency-selection
    au3-track
    au3-wave-track
    portaudio::portaudio
    )

set(MODULE_TEST_DATA_ROOT ${CMAKE_CURRENT_LIST_DIR})

include(SetupGTest)
