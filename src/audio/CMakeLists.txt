#
# Audacity: A Digital Audio Editor
#

declare_module(audio)

set(MODULE_SRC
    ${CMAKE_CURRENT_LIST_DIR}/audioconfigurationtypes.h
    ${CMAKE_CURRENT_LIST_DIR}/driver/iaudiodrivercontroller.h
    ${CMAKE_CURRENT_LIST_DIR}/iaudiostreamsuspender.h
    ${CMAKE_CURRENT_LIST_DIR}/audiomodule.cpp
    ${CMAKE_CURRENT_LIST_DIR}/audiomodule.h
    ${CMAKE_CURRENT_LIST_DIR}/audiotypes.h
    ${CMAKE_CURRENT_LIST_DIR}/iaudioengine.h
    ${CMAKE_CURRENT_LIST_DIR}/iaudiometer.h

    ${CMAKE_CURRENT_LIST_DIR}/internal/audiometer.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/audiometer.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/auqttimer.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/auqttimer.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/itimer.h

    # for muse
    ${CMAKE_CURRENT_LIST_DIR}/internal/audiothreadsecurer.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/audiothreadsecurer.h
)

set(MODULE_LINK
        au3-utility # For LockFreeQueue
)

setup_module()

if (CC_IS_MSVC)
    # C4456: nested loops use the same name "_" for the map keys they don't need
    set_source_files_properties(internal/audiometer.cpp PROPERTIES COMPILE_OPTIONS /wd4456)
endif()
