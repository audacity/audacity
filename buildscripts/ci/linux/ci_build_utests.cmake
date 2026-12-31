# **********************************************************************
#
#  Audacity: A Digital Audio Editor
#
# **********************************************************************

message(STATUS "Build Linux")

# Options
set(BUILD_ENABLE_CODE_COVERAGE "" CACHE STRING "Build with code coverage")

include(${CMAKE_CURRENT_LIST_DIR}/../common/build_settings.cmake)

set(PRESET "ci-utest")
if (BUILD_ENABLE_CODE_COVERAGE)
    set(PRESET "ci-utest-code-coverage")
endif()

# Build
# --fresh: values cached by a previous configuration must not be left behind
execute_process(
    COMMAND cmake --fresh --preset ${PRESET}
        -DAU4_BUILD_MODE=${APP_BUILD_MODE}
        -DCMAKE_BUILD_NUMBER=${BUILD_NUMBER}
        -DMUSE_APP_REVISION=${BUILD_REVISION}
    COMMAND_ERROR_IS_FATAL ANY
)
execute_process(
    COMMAND cmake --build build.debug
    COMMAND_ERROR_IS_FATAL ANY
)
execute_process(
    COMMAND cmake --install build.debug
    COMMAND_ERROR_IS_FATAL ANY
)
