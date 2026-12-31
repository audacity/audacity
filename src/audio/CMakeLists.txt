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
    ${CMAKE_CURRENT_LIST_DIR}/iaudiobackendregister.h
    ${CMAKE_CURRENT_LIST_DIR}/iaudioengine.h
    ${CMAKE_CURRENT_LIST_DIR}/iaudiometer.h
    ${CMAKE_CURRENT_LIST_DIR}/iaudiometers.h
    ${CMAKE_CURRENT_LIST_DIR}/audiometerfeed.h

    ${CMAKE_CURRENT_LIST_DIR}/internal/audioengineswitcher.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/audioengineswitcher.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/audiometer.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/audiometer.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/audiometerfeed.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/audiometers.h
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
