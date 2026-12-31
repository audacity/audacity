
message(STATUS "Build Linux")

# Config
set(ROOT_DIR ${CMAKE_CURRENT_LIST_DIR}/../../..)

# Options
set(CRASH_REPORT_URL "" CACHE STRING "Crash report url")
set(AUDIOPLUGINS_CRASHREPORT_URL "" CACHE STRING "Crash report url for the audio plugin validation processes")
option(ENABLE_CRASHPAD_CLIENT "Enable crashpad client" ON)

include(${CMAKE_CURRENT_LIST_DIR}/../common/build_settings.cmake)

# Build
set(BUILD_DIR "build.release")
set(INSTALL_SUFFIX "4portable${APP_SUFFIX}") # e.g. "4portable" or "4portablenightly"

# --fresh: values cached by a previous configuration must not be left behind
execute_process(
    COMMAND cmake --fresh --preset ci-linux-appimage
        -DAU4_BUILD_MODE=${APP_BUILD_MODE}
        -DCMAKE_BUILD_NUMBER=${BUILD_NUMBER}
        -DMUSE_APP_REVISION=${BUILD_REVISION}
        ${DEBUG_INFO_ARGS}
        -DMUSE_APP_INSTALL_SUFFIX=${INSTALL_SUFFIX}
        -DMUSE_MODULE_DIAGNOSTICS_CRASHPAD_CLIENT=${ENABLE_CRASHPAD_CLIENT}
        "-DMUSE_MODULE_DIAGNOSTICS_CRASHREPORT_URL=${CRASH_REPORT_URL}"
        "-DMUSE_MODULE_AUDIOPLUGINS_CRASHREPORT_URL=${AUDIOPLUGINS_CRASHREPORT_URL}"
    COMMAND_ERROR_IS_FATAL ANY
)
execute_process(
    COMMAND cmake --build ${BUILD_DIR}
    COMMAND_ERROR_IS_FATAL ANY
)
execute_process(
    COMMAND cmake --install ${BUILD_DIR} --strip
    COMMAND_ERROR_IS_FATAL ANY
)

# Prepare the AppDir
file (STRINGS "${BUILD_DIR}/PREFIX.txt" INSTALL_DIR)

execute_process (
    COMMAND ln -sf . usr
    WORKING_DIRECTORY ${INSTALL_DIR}
)

# Rewrite install_manifest.txt so that it only lists the desktop
# integration resources, with paths relative to the AppDir root.
# portable-utils uses this manifest for `install` and `remove`, so it
# must not contain absolute build-machine paths (see #10135).
file(STRINGS ${BUILD_DIR}/install_manifest.txt MANIFEST_LINES)
set(PORTABLE_MANIFEST "")
foreach(LINE IN LISTS MANIFEST_LINES)
    if(LINE MATCHES "/(share/(applications|icons|man|metainfo|mime)/.*)$")
        string(APPEND PORTABLE_MANIFEST "${CMAKE_MATCH_1}\n")
    endif()
endforeach()
file(WRITE ${INSTALL_DIR}/install_manifest.txt "${PORTABLE_MANIFEST}")

file(COPY
    ${BUILD_DIR}/org.audacityteam.Audacity${INSTALL_SUFFIX}.desktop
    DESTINATION ${INSTALL_DIR}
)

file(COPY
    ${ROOT_DIR}/buildscripts/packaging/Linux+BSD/aup4.svg
    DESTINATION ${INSTALL_DIR}
)
