
message(STATUS "Build Linux")

# Config
set(ROOT_DIR ${CMAKE_CURRENT_LIST_DIR}/../../..)

# Options
set(CRASH_REPORT_URL "" CACHE STRING "Crash report url")
set(AUDIOPLUGINS_CRASHREPORT_URL "" CACHE STRING "Crash report url for the audio plugin validation processes")
option(ENABLE_CRASHPAD_CLIENT "Enable crashpad client" ON)

include(${CMAKE_CURRENT_LIST_DIR}/../common/read_build_env.cmake)

# Build
set(CONFIG
    -DBUILD_TYPE=appimage
    -DBUILD_MODE=${APP_BUILD_MODE}
    -DBUILD_NUMBER=${BUILD_NUMBER}
    -DBUILD_REVISION=${BUILD_REVISION}
    -DBUILD_ENABLE_UNIT_TESTS=OFF
    -DINSTALL_SUFFIX=${APP_SUFFIX}
    -DCRASH_REPORT_URL=${CRASH_REPORT_URL}
    -DAUDIOPLUGINS_CRASHREPORT_URL=${AUDIOPLUGINS_CRASHREPORT_URL}
    -DENABLE_CRASHPAD_CLIENT=${ENABLE_CRASHPAD_CLIENT}
)

execute_process(
    COMMAND cmake ${CONFIG} -P ${ROOT_DIR}/ci_build.cmake
    RESULT_VARIABLE BUILD_RESULT
)

if (BUILD_RESULT GREATER 0)
    message(FATAL_ERROR "Failed build")
endif()

