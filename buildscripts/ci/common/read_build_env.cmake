# Reads the results of ci_configure.cmake, unless they are passed as options, and sets:
# - BUILD_NUMBER, BUILD_MODE, BUILD_REVISION
# - APP_BUILD_MODE: the value of AU4_BUILD_MODE for this build mode
# - APP_SUFFIX:     distinguishes the build modes in the names of installed files

set(ARTIFACTS_DIR "build.artifacts")

set(BUILD_NUMBER "" CACHE STRING "Build number")
set(BUILD_MODE "" CACHE STRING "Build mode")
set(BUILD_REVISION "" CACHE STRING "Build revision")

if (NOT BUILD_NUMBER)
    file (STRINGS "${ARTIFACTS_DIR}/env/build_number.env" BUILD_NUMBER)
endif()

if (NOT BUILD_MODE)
    file (STRINGS "${ARTIFACTS_DIR}/env/build_mode.env" BUILD_MODE)
endif()

if (NOT BUILD_REVISION)
    file (STRINGS "${ARTIFACTS_DIR}/env/build_revision.env" BUILD_REVISION)
endif()

if (BUILD_MODE STREQUAL "devel")
    set(APP_BUILD_MODE "dev")
    set(APP_SUFFIX "dev")
elseif(BUILD_MODE STREQUAL "nightly")
    set(APP_BUILD_MODE "dev")
    set(APP_SUFFIX "nightly")
elseif(BUILD_MODE STREQUAL "testing")
    set(APP_BUILD_MODE "testing")
    set(APP_SUFFIX "testing")
elseif(BUILD_MODE STREQUAL "stable")
    set(APP_BUILD_MODE "release")
    set(APP_SUFFIX "")
else()
    message(FATAL_ERROR "Not valid build mode: ${BUILD_MODE}")
endif()
