#[[
CVSD import/export.
]]

set( TARGET au3-mod-cvsd )

set( SOURCES
   ExportCVSD.cpp
   ExportCVSD.h
   ImportCVSD.cpp
   ImportCVSD.h
)

# CVSD.cpp is only a DEFINE_MODULE_ENTRIES stub for the AU3 dynamic-module
# build and is not compiled here, as with mod-wavpack's WavPack.cpp.

set( LIBRARIES
PUBLIC
   au3-import-export
PRIVATE
   au3-files
   au3-math
   au3-mixer
   au3-tags
   au3-track
   au3-wave-track
   wxBase
)

audacity_library( ${TARGET} "${SOURCES}" "${LIBRARIES}"
   "" ""
)
