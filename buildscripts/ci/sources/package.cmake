
# Package the sources: the tracked files of the repository and its submodules
# with the dependency sources of an offline build, in the layout of the
# audacity-sources-<version>.tar.xz release asset:
#
#   audacity-<version>/              every tracked file, no .git
#   audacity-<version>/offline-deps/ PrepareDepsSources.cmake's cache
#   audacity-<version>/OFFLINE_BUILD.md
#
# Run from the repository root after ci_configure.cmake:
#   cmake -DBUILD_MODE=<mode> -DBUILD_NUMBER=<number> -P buildscripts/ci/sources/package.cmake

set(ARTIFACTS_DIR "build.artifacts")
set(STAGING_DIR "build.sources")

# Options
set(BUILD_NUMBER "" CACHE STRING "Build number")
set(BUILD_MODE "" CACHE STRING "Build mode")

if (NOT BUILD_NUMBER)
    message(FATAL_ERROR "not set BUILD_NUMBER")
endif()

if (NOT BUILD_MODE)
    message(FATAL_ERROR "not set BUILD_MODE")
endif()

get_filename_component(ROOT_DIR "${CMAKE_CURRENT_LIST_DIR}/../../.." ABSOLUTE)
include(${CMAKE_CURRENT_LIST_DIR}/../common/package_name.cmake)
include(${ROOT_DIR}/version.cmake)

set(VERSION "${MUSE_APP_VERSION}")
if (MUSE_APP_VERSION_LABEL)
    string(APPEND VERSION "-${MUSE_APP_VERSION_LABEL}")
endif()

muse_package_name(ARCHIVE_NAME
    APP audacity
    VERSION "${VERSION}"
    EXT tar.xz
    PATTERN "{app}-sources-{version}.{ext}"
    NIGHTLY_PATTERN "{app}-nightly-sources-{version}.{build}.{ext}"
    MODE "${BUILD_MODE}"
    BUILD "${BUILD_NUMBER}"
)
string(REGEX REPLACE "\\.tar\\.xz$" "" TOP_DIR "${ARCHIVE_NAME}")
string(REPLACE "-sources-" "-" TOP_DIR "${TOP_DIR}") # audacity-<version>, audacity-nightly-<version>.<build>
message(STATUS "Packaging the sources as ${ARCHIVE_NAME}, top directory ${TOP_DIR}")

set(SOURCES_DIR "${STAGING_DIR}/${TOP_DIR}")
file(REMOVE_RECURSE "${STAGING_DIR}")
file(MAKE_DIRECTORY "${SOURCES_DIR}")

# The tracked files, submodules included
execute_process(
    COMMAND git ls-files --recurse-submodules
    OUTPUT_FILE "${STAGING_DIR}/files.txt"
    COMMAND_ERROR_IS_FATAL ANY
)
execute_process(
    COMMAND rsync --archive --files-from=${STAGING_DIR}/files.txt . ${SOURCES_DIR}
    COMMAND_ERROR_IS_FATAL ANY
)

# The dependency sources, for a build without network
execute_process(
    COMMAND ${CMAKE_COMMAND}
        -DEXTDEPS_CACHE=${ROOT_DIR}/${SOURCES_DIR}/offline-deps
        -P ${ROOT_DIR}/buildscripts/cmake/PrepareDepsSources.cmake
    COMMAND_ERROR_IS_FATAL ANY
)

# The note of the snapshot
execute_process(
    COMMAND git rev-parse HEAD
    OUTPUT_VARIABLE COMMIT
    OUTPUT_STRIP_TRAILING_WHITESPACE
    COMMAND_ERROR_IS_FATAL ANY
)
string(SUBSTRING "${COMMIT}" 0 12 COMMIT_SHORT)
configure_file("${CMAKE_CURRENT_LIST_DIR}/OFFLINE_BUILD.md.in" "${SOURCES_DIR}/OFFLINE_BUILD.md" @ONLY)

# The archive
message(STATUS "Compressing ${ARCHIVE_NAME}...")
set(ENV{XZ_OPT} "-T0")
execute_process(
    COMMAND tar --create --xz --file ${ROOT_DIR}/${ARTIFACTS_DIR}/${ARCHIVE_NAME} ${TOP_DIR}
    WORKING_DIRECTORY ${STAGING_DIR}
    COMMAND_ERROR_IS_FATAL ANY
)
file(REMOVE_RECURSE "${STAGING_DIR}")

# Package file name, for the later CI steps (checksum, release)
file(WRITE ${ARTIFACTS_DIR}/env/artifact_name.env ${ARCHIVE_NAME})
message(STATUS "Packaged ${ARTIFACTS_DIR}/${ARCHIVE_NAME}")
