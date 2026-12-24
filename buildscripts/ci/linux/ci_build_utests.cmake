# **********************************************************************
#
#  Audacity: A Digital Audio Editor
#
# **********************************************************************

message(STATUS "Build Linux")

# Config
set(ROOT_DIR ${CMAKE_CURRENT_LIST_DIR}/../../..)

# Options
set(BUILD_ENABLE_CODE_COVERAGE "" CACHE STRING "Build with code coverage")

include(${CMAKE_CURRENT_LIST_DIR}/../common/read_build_env.cmake)

if (BUILD_ENABLE_CODE_COVERAGE STREQUAL "true")
    set(BUILD_ENABLE_CODE_COVERAGE ON)
    set(BUILD_USE_UNITY OFF)
else()
    set(BUILD_ENABLE_CODE_COVERAGE OFF)
    set(BUILD_USE_UNITY OFF) # enable it after fixing the problem with unity
endif()

# Build 
set(CONFIG
    -DBUILD_TYPE=DEBUG_INSTALL
    -DBUILD_CONFIGURATION=UTEST
    -DBUILD_MODE=${APP_BUILD_MODE}
    -DBUILD_NUMBER=${BUILD_NUMBER}
    -DBUILD_REVISION=${BUILD_REVISION}
    -DBUILD_ENABLE_CODE_COVERAGE=${BUILD_ENABLE_CODE_COVERAGE}
    -DBUILD_USE_UNITY=${BUILD_USE_UNITY}
)

execute_process(
    COMMAND cmake ${CONFIG} -P ${ROOT_DIR}/ci_build.cmake
    RESULT_VARIABLE BUILD_RESULT
)

if (BUILD_RESULT GREATER 0) 
    message(FATAL_ERROR "Failed build")
endif()

