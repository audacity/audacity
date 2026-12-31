
message(STATUS "Build")

# Options
set(CRASH_REPORT_URL "" CACHE STRING "Crash report url")
set(AUDIOPLUGINS_CRASHREPORT_URL "" CACHE STRING "Crash report url for the audio plugin validation processes")

include(${CMAKE_CURRENT_LIST_DIR}/../common/build_settings.cmake)

# Build
set(CMAKE_WRAPPER "${CMAKE_CURRENT_LIST_DIR}/cmake_wrapper.bat")

# --fresh: values cached by a previous configuration must not be left behind
execute_process(
    COMMAND "${CMAKE_WRAPPER}" --fresh --preset ci-windows
        -DAU4_BUILD_MODE=${APP_BUILD_MODE}
        -DCMAKE_BUILD_NUMBER=${BUILD_NUMBER}
        -DMUSE_APP_REVISION=${BUILD_REVISION}
        ${DEBUG_INFO_ARGS}
        "-DMUSE_MODULE_DIAGNOSTICS_CRASHREPORT_URL=${CRASH_REPORT_URL}"
        "-DMUSE_MODULE_AUDIOPLUGINS_CRASHREPORT_URL=${AUDIOPLUGINS_CRASHREPORT_URL}"
    COMMAND_ERROR_IS_FATAL ANY
)
execute_process(
    COMMAND "${CMAKE_WRAPPER}" --build build.release
    COMMAND_ERROR_IS_FATAL ANY
)
execute_process(
    COMMAND "${CMAKE_WRAPPER}" --install build.release
    COMMAND_ERROR_IS_FATAL ANY
)
