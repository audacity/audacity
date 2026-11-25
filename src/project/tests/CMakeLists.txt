#
# Audacity: A Digital Audio Editor
#

set(MODULE_TEST au_project_tests)

set(MODULE_TEST_SRC
    ${CMAKE_CURRENT_LIST_DIR}/environment.cpp

    ${CMAKE_CURRENT_LIST_DIR}/mocks/audacityprojectmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/projectconfigurationmock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/trackeditprojectcreatormock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/cloudprojectsprovidermock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/dummyeffectinstancefactory.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/recentfilescontrollermock.h
    ${CMAKE_CURRENT_LIST_DIR}/mocks/au3audiocomservicemock.h
    ${CMAKE_CURRENT_LIST_DIR}/audacityproject_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/projectrecovery_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/damagedproject_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/realtimeeffectspersistence_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/cliptempopersistence_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/au3metadata_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/clipfadespersistence_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/clearandpaste_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/playbackfades_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/waveformfades_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/projectactionscontroller_tests.cpp
    ${CMAKE_CURRENT_LIST_DIR}/buspersistence_tests.cpp
)

set(MODULE_TEST_LINK
    project
    au3wrap
    au3-bus-track
    au3-project
    au3-project-file-io
    au3-tags
    au3-realtime-effects
    au3-wave-track-paint
    trackedit
    exporter # ProjectActionsController injects the concrete ExportConfiguration
    muse::actions
    muse::draw
    sqlite # required for SQLITE_CANTOPEN and SQLITE_READONLY macros used in audacityproject_tests.cpp
)

set(MODULE_TEST_DATA_ROOT ${CMAKE_CURRENT_LIST_DIR})

include(SetupGTest)
