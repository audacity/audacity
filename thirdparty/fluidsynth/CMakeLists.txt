# FluidSynth (SoundFont 2 synthesizer) built from Muse's vendored 2.3.3 sources
# with NO_GLIB / NO_THREADS for lock-free-free, deterministic host-driven audio rendering.
# Used by au3-midi-track for SoundFont instruments and note audition.

set(TARGET au3-fluidsynth)

include(${CMAKE_SOURCE_DIR}/muse/framework/audio/thirdparty/fluidsynth/fluidsynth.cmake)

set(FS_THIRDPARTY ${CMAKE_SOURCE_DIR}/muse/framework/audio/thirdparty/fluidsynth)

add_library(${TARGET} STATIC
    ${FLUIDSYNTH_SRC}
    ${FS_THIRDPARTY}/vorbis_decode.cpp
)

target_include_directories(${TARGET}
    PUBLIC ${FLUIDSYNTH_DIR}/include
    PRIVATE
        ${FLUIDSYNTH_DIR}/src
        ${FLUIDSYNTH_DIR}/src/bindings
        ${FLUIDSYNTH_DIR}/src/drivers
        ${FLUIDSYNTH_DIR}/src/external
        ${FLUIDSYNTH_DIR}/src/midi
        ${FLUIDSYNTH_DIR}/src/rvoice
        ${FLUIDSYNTH_DIR}/src/sfloader
        ${FLUIDSYNTH_DIR}/src/synth
        ${FLUIDSYNTH_DIR}/src/utils
)

target_compile_definitions(${TARGET}
    PUBLIC NO_GLIB NO_THREADS
    PRIVATE EXTERN_VORBIS_SUPPORT
)

set_target_properties(${TARGET} PROPERTIES POSITION_INDEPENDENT_CODE ON)
target_compile_options(${TARGET} PRIVATE "$<$<COMPILE_LANGUAGE:CXX>:-std=c++17>" "$<$<COMPILE_LANG_AND_ID:CXX,GNU,Clang>:-w>" "$<$<COMPILE_LANG_AND_ID:C,GNU,Clang>:-w>")

if (UNIX)
    target_link_libraries(${TARGET} PRIVATE m)
endif()
