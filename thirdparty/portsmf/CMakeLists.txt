# Portsmf: Portable Standard MIDI File Library
# MIT license (see license.txt).
# Vendored from Audacity's lib-src/portsmf. Used for Standard MIDI File import/export
# and Allegro tempo maps. Built without GUI dependencies.

set(TARGET portsmf)

set(SOURCES
    ${CMAKE_CURRENT_LIST_DIR}/allegro.cpp
    ${CMAKE_CURRENT_LIST_DIR}/allegrord.cpp
    ${CMAKE_CURRENT_LIST_DIR}/allegroserial.cpp
    ${CMAKE_CURRENT_LIST_DIR}/allegrosmfrd.cpp
    ${CMAKE_CURRENT_LIST_DIR}/allegrosmfwr.cpp
    ${CMAKE_CURRENT_LIST_DIR}/allegrowr.cpp
    ${CMAKE_CURRENT_LIST_DIR}/mfmidi.cpp
    ${CMAKE_CURRENT_LIST_DIR}/strparse.cpp
)

add_library(${TARGET} STATIC ${SOURCES})

target_include_directories(${TARGET} PUBLIC ${CMAKE_CURRENT_LIST_DIR})

set_target_properties(${TARGET} PROPERTIES POSITION_INDEPENDENT_CODE ON)

target_compile_options(${TARGET} PRIVATE "$<$<COMPILE_LANG_AND_ID:CXX,GNU,Clang>:-w>")

if (UNIX)
    target_link_libraries(${TARGET} PRIVATE m)
endif()
