# Common settings of the build scripts.
#
# Options:
# - BUILD_MODE:     devel, nightly, testing or stable (required)
# - BUILD_NUMBER:   (required)
# - BUILD_REVISION: defaults to the revision that is checked out
#
# Also sets:
# - APP_BUILD_MODE: the value of AU4_BUILD_MODE for this build mode
# - APP_SUFFIX:     distinguishes the build modes in the names of installed files
# - DEBUG_INFO_ARGS: CMake arguments for release builds, to omit unneeded debug information

set(BUILD_MODE "" CACHE STRING "Build mode")
set(BUILD_NUMBER "" CACHE STRING "Build number")
set(BUILD_REVISION "" CACHE STRING "Build revision")

if (NOT BUILD_NUMBER)
    message(FATAL_ERROR "not set BUILD_NUMBER")
endif()

if (NOT BUILD_REVISION)
    execute_process(
        COMMAND git rev-parse --short=7 HEAD
        WORKING_DIRECTORY ${CMAKE_CURRENT_LIST_DIR}
        OUTPUT_VARIABLE BUILD_REVISION
        OUTPUT_STRIP_TRAILING_WHITESPACE
    )
    if (NOT BUILD_REVISION)
        message(FATAL_ERROR "not set BUILD_REVISION, and unable to get it from git")
    endif()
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
    message(FATAL_ERROR "BUILD_MODE not set or not valid: '${BUILD_MODE}'")
endif()

set(DEBUG_INFO_ARGS)
if ("$ENV{DO_UPLOAD_SYMBOLS}" STREQUAL "false")
    # Omit debug information to reduce the size of the compiler cache.
    set(DEBUG_INFO_ARGS
        -DCMAKE_MSVC_DEBUG_INFORMATION_FORMAT=
        "-DCMAKE_C_FLAGS_RELWITHDEBINFO=-O2 -DNDEBUG"
        "-DCMAKE_CXX_FLAGS_RELWITHDEBINFO=-O2 -DNDEBUG"
    )
endif()
