
# Composes the file name of a package from a pattern, for the CI package
# scripts (cmake -P). Nothing in here is specific to an app: the app passes its
# name, its version and its patterns, so this file can move to the framework
# as it is.
#
#   muse_package_name(<out-var>
#       APP <name> VERSION <version> PATTERN <pattern>
#       [NIGHTLY_PATTERN <pattern>] [MODE <build mode>]
#       [OS <os>] [ARCH <arch>] [EXT <ext>]
#       [BUILD <build number>] [BRANCH <branch>] [REVISION <revision>])
#
# A pattern is the file name with placeholders:
#   {app} {version} {os} {arch} {ext} {build} {branch} {revision}
# each replaced by the argument of the same name.
# Every placeholder used must have a value. NIGHTLY_PATTERN, when given, is
# used instead of PATTERN for a nightly build, and requires MODE.
#
#   muse_package_name(NAME APP audacity VERSION 4.0.1 OS linux ARCH x86_64 EXT AppImage
#       PATTERN "{app}-{os}-{version}-{arch}.{ext}")
#     -> audacity-linux-4.0.1-x86_64.AppImage
#   muse_package_name(NAME APP MuseScore-Studio VERSION 4.7.5 ARCH x86_64 EXT msi
#       BUILD 260831071 PATTERN "{app}-{version}.{build}-{arch}.{ext}")
#     -> MuseScore-Studio-4.7.5.260831071-x86_64.msi

function(muse_package_name OUT_VAR)
    set(_options)
    set(_one_value APP VERSION PATTERN NIGHTLY_PATTERN MODE OS ARCH EXT BUILD BRANCH REVISION)
    set(_multi_value)
    cmake_parse_arguments(PARSE_ARGV 1 ARG "${_options}" "${_one_value}" "${_multi_value}")

    if (ARG_UNPARSED_ARGUMENTS)
        message(FATAL_ERROR "muse_package_name: unknown arguments: ${ARG_UNPARSED_ARGUMENTS}")
    endif()
    foreach(_required APP VERSION PATTERN)
        if ("${ARG_${_required}}" STREQUAL "")
            message(FATAL_ERROR "muse_package_name: ${_required} not set")
        endif()
    endforeach()

    # The pattern: the nightly one for a nightly build
    set(_pattern "${ARG_PATTERN}")
    if (NOT "${ARG_NIGHTLY_PATTERN}" STREQUAL "")
        if ("${ARG_MODE}" STREQUAL "")
            message(FATAL_ERROR "muse_package_name: MODE not set")
        endif()
        if ("${ARG_MODE}" STREQUAL "nightly")
            set(_pattern "${ARG_NIGHTLY_PATTERN}")
        endif()
    endif()

    # The placeholders: the arguments of the same name
    set(_value_app "${ARG_APP}")
    set(_value_version "${ARG_VERSION}")
    set(_value_os "${ARG_OS}")
    set(_value_arch "${ARG_ARCH}")
    set(_value_ext "${ARG_EXT}")
    set(_value_build "${ARG_BUILD}")
    set(_value_branch "${ARG_BRANCH}")
    set(_value_revision "${ARG_REVISION}")

    set(_name "${_pattern}")
    foreach(_field app version os arch ext build branch revision)
        string(FIND "${_pattern}" "{${_field}}" _pos)
        if (_pos EQUAL -1)
            continue()
        endif()
        if ("${_value_${_field}}" STREQUAL "")
            message(FATAL_ERROR "muse_package_name: no value for {${_field}} in pattern ${_pattern}")
        endif()
        string(REPLACE "{${_field}}" "${_value_${_field}}" _name "${_name}")
    endforeach()

    if (_name MATCHES "[{}]")
        message(FATAL_ERROR "muse_package_name: unknown placeholder in ${_name}")
    endif()

    set(${OUT_VAR} "${_name}" PARENT_SCOPE)
endfunction()
