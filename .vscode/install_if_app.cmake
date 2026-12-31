# Runs the install rules, without building anything, if TARGET is the app.
# Unit tests run from the build directory and need no install.
# Usage: cmake -DTARGET=<executable file name> -DBUILD_DIR=<build directory> -P install_if_app.cmake

string(TOLOWER "${TARGET}" target)
if(target MATCHES "^audacity")
    message(STATUS "'${TARGET}' is identified as the app")
    execute_process(COMMAND "${CMAKE_COMMAND}" --install "${BUILD_DIR}" RESULT_VARIABLE result)
    if(NOT result EQUAL 0)
        message(FATAL_ERROR "Install failed: ${result}")
    endif()
else()
    message(STATUS "'${TARGET}' is not the app: skipping install")
endif()
