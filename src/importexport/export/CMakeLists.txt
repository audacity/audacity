#
# Audacity: A Digital Audio Editor
#

declare_module(exporter)

set(MODULE_QRC exporter.qrc)

set(MODULE_SRC
    # public
    ${CMAKE_CURRENT_LIST_DIR}/exportermodule.cpp
    ${CMAKE_CURRENT_LIST_DIR}/exportermodule.h
    ${CMAKE_CURRENT_LIST_DIR}/iexporter.h
    ${CMAKE_CURRENT_LIST_DIR}/iffmpegoptionsaccessor.h
    ${CMAKE_CURRENT_LIST_DIR}/iexportconfiguration.h
    ${CMAKE_CURRENT_LIST_DIR}/exportcommands.h
    ${CMAKE_CURRENT_LIST_DIR}/exportutils.cpp
    ${CMAKE_CURRENT_LIST_DIR}/exportutils.h

    #internals
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3exporter.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3exporter.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3exportparameters.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3exportparameters.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3ffmpegoptionsaccessor.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3ffmpegoptionsaccessor.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3noreencodeexporter.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/au3/au3noreencodeexporter.h

    ${CMAKE_CURRENT_LIST_DIR}/internal/exportconfiguration.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportconfiguration.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportcommandoptions.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportcommandoptions.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportcommandscontroller.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportcommandscontroller.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportcommandsregister.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportcommandsregister.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportstephandlers.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/exportstephandlers.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/noreencodeplan.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/noreencodeplan.h

    ${CMAKE_CURRENT_LIST_DIR}/view/exportpreferencesmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/exportpreferencesmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/view/dynamicexportoptionsmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/dynamicexportoptionsmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/view/customffmpegpreferencesmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/customffmpegpreferencesmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/view/metadatamodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/metadatamodel.h
    ${CMAKE_CURRENT_LIST_DIR}/view/custommappingmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/custommappingmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/view/channelmappingtableviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/channelmappingtableviewmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/view/exportaudiostepmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/exportaudiostepmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/view/exportstepoutput.cpp
    ${CMAKE_CURRENT_LIST_DIR}/view/exportstepoutput.h

    #types
    ${CMAKE_CURRENT_LIST_DIR}/types/exportformatsettings.h
    ${CMAKE_CURRENT_LIST_DIR}/types/exporttypes.h
    ${CMAKE_CURRENT_LIST_DIR}/types/noreencodetypes.h

)

set(MODULE_QML_IMPORT ${CMAKE_CURRENT_LIST_DIR}/qml )

set(MODULE_LINK
        au3wrap
        au3-basic-ui
        au3-ffmpeg-support
        au3-import-export
        au3-import-export-modules
        au3-label-track
        au3-mod-ffmpeg
        au3-mixer
        au3-project-history
        au3-project-rate
        au3-realtime-effects
        au3-strings
        au3-tags
        au3-track
        au3-wave-track
        SndFile::sndfile
        shared
)

set(MODULE_USE_UNITY OFF)

setup_module()

if (AU_BUILD_EXPORT_TESTS)
    add_subdirectory(tests)
endif()
