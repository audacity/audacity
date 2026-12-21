#[[
CVSD import/export.
]]

set( TARGET au3-mod-cvsd )

set( SOURCES
   CVSD.cpp
   CVSD.h
   ExportCVSD.cpp
   ExportCVSD.h
   ImportCVSD.cpp
   ImportCVSD.h
)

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
