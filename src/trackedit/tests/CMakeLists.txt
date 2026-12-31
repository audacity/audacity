#
# Audacity: A Digital Audio Editor
#

set(MODULE_TEST trackedit_tests)

set(MODULE_TEST_SRC
    ${CMAKE_CURRENT_LIST_DIR}/environment.cpp
    ${CMAKE_CURRENT_LIST_DIR}/../../au3wrap/tests/tracktemplatefactory.cpp

    ${CMAKE_CURRENT_LIST_DIR}/mocks/clipboardmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/selectioncontrollermock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/trackeditprojectmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/projecthistorymock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/tracknavigationcontrollermock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/trackeditinteractionmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/clipfadesmock.h

    ${CMAKE_CURRENT_LIST_DIR}/trackeditactionscontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackeditcommandsstate_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackeditoperationcontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/tracknavigationcontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/tracknavigationmodel_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3tracksinteraction_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3clipsinteraction_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3labelsinteractions_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3notesinteraction_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/miditrack_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3selectioncontroller_tests.cpp

    ${CMAKE_CURRENT_LIST_DIR}/changedetection_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/clipfadedrag_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/clipfades_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackeditutils_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3trackeditclipboard_tests.cpp
    )

set(MODULE_TEST_LINK
        trackedit
        spectrogram
        au3wrap
        effects_base
        au3-label-track
        au3-midi-track
        au3-project-file-io
        au3-project-history
        au3-realtime-effects
        au3-time-frequency-selection
        au3-wave-track

        muse::ui
        muse::ui_qml

        Qt::Quick
)

set(MODULE_TEST_DATA_ROOT ${CMAKE_CURRENT_LIST_DIR})

set(MODULE_TEST_INCLUDE
    ${CMAKE_CURRENT_LIST_DIR}/..
    ${PROJECT_SOURCE_DIR}/src/spectrogram
    ${PROJECT_SOURCE_DIR}/src/effects/effects_base
)

include(SetupGTest)
