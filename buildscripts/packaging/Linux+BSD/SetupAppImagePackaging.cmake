include(GetPlatformInfo)

if(NOT(OS_IS_LIN OR OS_IS_FBSD))
    return()
endif()

set(APPSTREAM_VERSION "${MUSE_APP_VERSION}")
if (MUSE_APP_VERSION_LABEL)
    string(APPEND APPSTREAM_VERSION "-${MUSE_APP_VERSION_LABEL}")
endif()

if (AU4_BUILD_CONFIGURATION STREQUAL "app-portable")
    set(DESKTOP_LAUNCHER_NAME "${MUSE_APP_NAME_VERSION} Portable")
    set(DESKTOP_APPIMAGE_VERSION "X-AppImage-Version=${APPSTREAM_VERSION}")
else()
    set(DESKTOP_LAUNCHER_NAME "${MUSE_APP_NAME_VERSION}")
endif()

# Identify App's main window so that it receives the correct name
# and icon in the OS dock / taskbar. Run `xprop WM_CLASS` and click on
# App's main window to find out what string to use here.
if(MUSE_APP_UNSTABLE)
    set(WINDOW_MANAGER_CLASS "${MUSE_APP_NAME_MACHINE_READABLE}${MUSE_APP_VERSION_MAJOR}Development")
else()
    set(WINDOW_MANAGER_CLASS "${MUSE_APP_NAME_MACHINE_READABLE}${MUSE_APP_VERSION_MAJOR}")
endif()

if (AU4_BUILD_CONFIGURATION STREQUAL "app-portable")
    # Build portable AppImage as per https://github.com/probonopd/AppImageKit
    add_subdirectory(${CMAKE_CURRENT_LIST_DIR}/portable)

    execute_process(COMMAND echo ${CMAKE_INSTALL_PREFIX} OUTPUT_FILE PREFIX.txt)

    # Prepare portable scripts:
    configure_file(${CMAKE_CURRENT_LIST_DIR}/portable/AppRun.in AppRun @ONLY)
    configure_file(${CMAKE_CURRENT_LIST_DIR}/portable/portable-utils.in portable-utils @ONLY)
    install(PROGRAMS ${PROJECT_BINARY_DIR}/AppRun DESTINATION . COMPONENT portable)
    install(PROGRAMS ${PROJECT_BINARY_DIR}/portable-utils
        ${CMAKE_CURRENT_LIST_DIR}/portable/ldd-recursive
        ${CMAKE_CURRENT_LIST_DIR}/portable/rm-empty-dirs DESTINATION bin COMPONENT portable)

    install(FILES ${CMAKE_CURRENT_LIST_DIR}/portable/qt.conf DESTINATION bin COMPONENT portable)

    install(PROGRAMS ${CMAKE_CURRENT_LIST_DIR}/portable/wrappers/xdg-open DESTINATION wrappers COMPONENT portable)
endif()

# Install desktop file (perform variable substitution first)
configure_file(${CMAKE_CURRENT_LIST_DIR}/org.audacityteam.Audacity.desktop.in org.audacityteam.Audacity${MUSE_APP_INSTALL_SUFFIX}.desktop)
install(FILES ${PROJECT_BINARY_DIR}/org.audacityteam.Audacity${MUSE_APP_INSTALL_SUFFIX}.desktop DESTINATION share/applications)

# Install appdata file (perform variable substitution first)
if("${MUSE_APP_INSTALL_SUFFIX}" MATCHES "-")
    message(FATAL_ERROR
        "MUSE_APP_INSTALL_SUFFIX='${MUSE_APP_INSTALL_SUFFIX}'\n"
        "MUSE_APP_INSTALL_SUFFIX must not contain hyphen characters. It will be used "
        "inside the <id> tag in *.appdata.xml and hyphens are discouraged there."
    )
endif()

if (MUSE_APP_IS_PRERELEASE)
    set(APPSTREAM_RELEASE_TYPE "development")
else()
    set(APPSTREAM_RELEASE_TYPE "stable")
endif()
string(TIMESTAMP APPSTREAM_RELEASE_DATE "%Y-%m-%d" UTC)

configure_file(${CMAKE_CURRENT_LIST_DIR}/org.audacityteam.Audacity.appdata.xml.in org.audacityteam.Audacity${MUSE_APP_INSTALL_SUFFIX}.appdata.xml)
install(FILES ${PROJECT_BINARY_DIR}/org.audacityteam.Audacity${MUSE_APP_INSTALL_SUFFIX}.appdata.xml DESTINATION share/metainfo)

# Add .AUP4 to MIME database (informs system that filetypes .AUP4 are Audacity files)
configure_file(${CMAKE_CURRENT_LIST_DIR}/audacity.xml.in audacity${MUSE_APP_INSTALL_SUFFIX}.xml)
install(FILES ${PROJECT_BINARY_DIR}/audacity${MUSE_APP_INSTALL_SUFFIX}.xml DESTINATION share/mime/packages COMPONENT doc)

# Note: Must now run "update-mime-database" to apply changes.
