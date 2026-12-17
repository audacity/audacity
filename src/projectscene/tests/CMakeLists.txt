#
# Audacity: A Digital Audio Editor
#

set(MODULE_TEST projectscene_tests)

set(MODULE_TEST_SRC
    ${CMAKE_CURRENT_LIST_DIR}/environment.cpp
    ${CMAKE_CURRENT_LIST_DIR}/projectviewstate_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/sample_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/snaptimeformatter_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/timeformat_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/tracklabelslayoutmanager_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackitemsselection_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackclipsfadeedit_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackclipsboundaryedit_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackclipsnavigationentry_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackclipsclipitemwanted_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackitemsmovecontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/findguideline_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/playcursorcontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/playpositionactioncontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/marqueeselection_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/selectionbelowtracks_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/shiftclickselection_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/doubleclickselection_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/trackheightcontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/wavedatacache_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/wavescenegraph_tests.cpp

    ${CMAKE_CURRENT_LIST_DIR}/snaptestaccess.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/globalcontextmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/audacity4projectmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/projectsceneconfigurationmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/audiooutputmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/projectviewstatemock.h
)

set(MODULE_TEST_LINK
    projectscene
    trackedit
    playback
    record
    context
    au3wrap
    au3-wave-track-paint

    muse::ui
    muse::uicomponents
    muse::workspace
)

set(MODULE_TEST_INCLUDE ${CMAKE_CURRENT_LIST_DIR}/..)

set(MODULE_TEST_DATA_ROOT ${CMAKE_CURRENT_LIST_DIR})

include(SetupGTest)
