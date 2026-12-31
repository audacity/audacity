#
# Audacity: A Digital Audio Editor
#
declare_module(effects_builtin_collection)

set(MODULE_QRC builtin_effects_collection.qrc)

set(MODULE_SRC
    # common
    ${CMAKE_CURRENT_LIST_DIR}/builtineffectscollectionmodule.cpp
    ${CMAKE_CURRENT_LIST_DIR}/builtineffectscollectionmodule.h

    ${CMAKE_CURRENT_LIST_DIR}/internal/builtincollectionloader.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/builtincollectionloader.h
    ${CMAKE_CURRENT_LIST_DIR}/internal/builtinviewlauncher.cpp
    ${CMAKE_CURRENT_LIST_DIR}/internal/builtinviewlauncher.h

    ${CMAKE_CURRENT_LIST_DIR}/common/params.h
    ${CMAKE_CURRENT_LIST_DIR}/common/builtineffectsettingmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/common/builtineffectsettingmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/common/generatoreffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/common/generatoreffect.h
    ${CMAKE_CURRENT_LIST_DIR}/common/generatoreffectmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/common/generatoreffectmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/common/measureunits.h
    ${CMAKE_CURRENT_LIST_DIR}/common/settingaccess.h
    ${CMAKE_CURRENT_LIST_DIR}/common/settingspecmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/common/valuewarper/valuewarper.cpp
    ${CMAKE_CURRENT_LIST_DIR}/common/valuewarper/valuewarper.h
    ${CMAKE_CURRENT_LIST_DIR}/common/valuewarper/valuewarpertypes.h
    ${CMAKE_CURRENT_LIST_DIR}/common/valuewarper/warpingtransformer.cpp
    ${CMAKE_CURRENT_LIST_DIR}/common/valuewarper/warpingtransformer.h

    # built-in effects
    ${CMAKE_CURRENT_LIST_DIR}/amplify/amplifyeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/amplify/amplifyeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/amplify/amplifyviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/amplify/amplifyviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/autoduck/autoduckeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/autoduck/autoduckeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/autoduck/autoduckviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/autoduck/autoduckviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/loudness/normalizeloudnesseffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/loudness/normalizeloudnesseffect.h
    ${CMAKE_CURRENT_LIST_DIR}/loudness/normalizeloudnessviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/loudness/normalizeloudnessviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/clickremoval/clickremovaleffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/clickremoval/clickremovaleffect.h
    ${CMAKE_CURRENT_LIST_DIR}/clickremoval/clickremovalviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/clickremoval/clickremovalviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/dynamics/compressor/compressoreffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/compressor/compressoreffect.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/compressor/compressorviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/compressor/compressorviewmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/compressor/compressorsettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/compressor/compressorsettingspecs.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/limiter/limiterviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/limiter/limiterviewmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/limiter/limitereffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/limiter/limitereffect.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/limiter/limitersettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/limiter/limitersettingspecs.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/dynamicseffectsmacros.h

    ${CMAKE_CURRENT_LIST_DIR}/normalize/normalizeeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/normalize/normalizeeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/normalize/normalizeviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/normalize/normalizeviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/removedcoffset/removedcoffseteffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/removedcoffset/removedcoffseteffect.h

    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/meters/abstractdbmetermodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/meters/abstractdbmetermodel.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/meters/compressiondbmetermodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/meters/compressiondbmetermodel.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/meters/outputdbmetermodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/meters/outputdbmetermodel.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/painters/abstractsequencepainter.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/painters/abstractsequencepainter.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/painters/areasequencepainter.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/painters/areasequencepainter.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/painters/linesequencepainter.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/painters/linesequencepainter.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/abstractdynamicseffectinstancemodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/abstractdynamicseffectinstancemodel.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/dynamicstimeline.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/dynamicstimeline.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/timelinesourcemodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/timelinesourcemodel.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/stopwatch.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/stopwatch.h
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/dynamicsplaystatemodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dynamics/timeline/dynamicsplaystatemodel.h

    ${CMAKE_CURRENT_LIST_DIR}/tonegen/chirpeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/tonegen/chirpeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/tonegen/toneeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/tonegen/toneeffect.h

    ${CMAKE_CURRENT_LIST_DIR}/reverb/reverbeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/reverb/reverbeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/reverb/reverbsettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/reverb/reverbsettingspecs.h

    ${CMAKE_CURRENT_LIST_DIR}/basstreble/basstrebleeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/basstreble/basstrebleeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/basstreble/basstrebleviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/basstreble/basstrebleviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/echo/echoeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/echo/echoeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/echo/echosettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/echo/echosettingspecs.h

    ${CMAKE_CURRENT_LIST_DIR}/phaser/phasereffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/phaser/phasereffect.h
    ${CMAKE_CURRENT_LIST_DIR}/phaser/phasersettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/phaser/phasersettingspecs.h

    ${CMAKE_CURRENT_LIST_DIR}/wahwah/wahwaheffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/wahwah/wahwaheffect.h
    ${CMAKE_CURRENT_LIST_DIR}/wahwah/wahwahsettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/wahwah/wahwahsettingspecs.h

    ${CMAKE_CURRENT_LIST_DIR}/legacycompressor/legacycompressoreffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/legacycompressor/legacycompressoreffect.h
    ${CMAKE_CURRENT_LIST_DIR}/legacycompressor/legacycompressorsettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/legacycompressor/legacycompressorsettingspecs.h
    ${CMAKE_CURRENT_LIST_DIR}/legacycompressor/legacycompressorviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/legacycompressor/legacycompressorviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/distortion/distortioneffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/distortion/distortioneffect.h
    ${CMAKE_CURRENT_LIST_DIR}/distortion/distortionsettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/distortion/distortionsettingspecs.h
    ${CMAKE_CURRENT_LIST_DIR}/distortion/distortionviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/distortion/distortionviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/cpuload/cpuloadeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/cpuload/cpuloadeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/cpuload/cpuloadviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/cpuload/cpuloadviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/paulstretch/paulstretcheffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/paulstretch/paulstretcheffect.h
    ${CMAKE_CURRENT_LIST_DIR}/paulstretch/paulstretchviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/paulstretch/paulstretchviewmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/tonegen/toneviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/tonegen/toneviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/dtmfgen/dtmfgenerator.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dtmfgen/dtmfgenerator.h
    ${CMAKE_CURRENT_LIST_DIR}/dtmfgen/dtmfviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/dtmfgen/dtmfviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/silencegen/silencegenerator.cpp
    ${CMAKE_CURRENT_LIST_DIR}/silencegen/silencegenerator.h
    ${CMAKE_CURRENT_LIST_DIR}/silencegen/silenceviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/slidingstretch/slidingstretcheffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/slidingstretch/slidingstretcheffect.h
    ${CMAKE_CURRENT_LIST_DIR}/slidingstretch/slidingstretchviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/slidingstretch/slidingstretchviewmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/slidingstretch/slidingstretchsettingspecs.cpp
    ${CMAKE_CURRENT_LIST_DIR}/slidingstretch/slidingstretchsettingspecs.h

    ${CMAKE_CURRENT_LIST_DIR}/noisegen/noisegenerator.cpp
    ${CMAKE_CURRENT_LIST_DIR}/noisegen/noisegenerator.h
    ${CMAKE_CURRENT_LIST_DIR}/noisegen/noiseviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/noisegen/noiseviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/noisereduction/noisereductioneffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/noisereduction/noisereductioneffect.h
    ${CMAKE_CURRENT_LIST_DIR}/noisereduction/noisereductionviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/noisereduction/noisereductionviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/fade/fadeeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/fade/fadeeffect.h

    ${CMAKE_CURRENT_LIST_DIR}/equalization_common/equalizationenvelopeutils.cpp
    ${CMAKE_CURRENT_LIST_DIR}/equalization_common/equalizationenvelopeutils.h

    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/equalizationbandsliders.cpp
    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/equalizationbandsliders.h
    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/graphiceq.cpp
    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/graphiceq.h
    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/graphiceqbandsmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/graphiceqbandsmodel.h
    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/graphiceqviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/graphiceq/graphiceqviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/filtercurveeq/filtercurveeq.cpp
    ${CMAKE_CURRENT_LIST_DIR}/filtercurveeq/filtercurveeq.h
    ${CMAKE_CURRENT_LIST_DIR}/filtercurveeq/filtercurvemodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/filtercurveeq/filtercurvemodel.h
    ${CMAKE_CURRENT_LIST_DIR}/filtercurveeq/filtercurveeqviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/filtercurveeq/filtercurveeqviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/invert/inverteffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/invert/inverteffect.h

    ${CMAKE_CURRENT_LIST_DIR}/reverse/reverseeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/reverse/reverseeffect.h

    ${CMAKE_CURRENT_LIST_DIR}/repair/repaireffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/repair/repaireffect.h

    ${CMAKE_CURRENT_LIST_DIR}/truncatesilence/truncatesilenceeffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/truncatesilence/truncatesilenceeffect.h
    ${CMAKE_CURRENT_LIST_DIR}/truncatesilence/truncatesilenceviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/truncatesilence/truncatesilenceviewmodel.h

    ${CMAKE_CURRENT_LIST_DIR}/changepitch/changepitcheffect.cpp
    ${CMAKE_CURRENT_LIST_DIR}/changepitch/changepitcheffect.h
    ${CMAKE_CURRENT_LIST_DIR}/changepitch/changepitchviewmodel.cpp
    ${CMAKE_CURRENT_LIST_DIR}/changepitch/changepitchviewmodel.h
    )

# Note: NOTE_TRACK_API would only be needed with USE_MIDI, which AU4 does not enable.
set(MODULE_LINK
        au3wrap
        au3-basic-ui
        au3-command-parameters
        au3-components
        au3-dynamic-range-processor
        au3-fft
        au3-label-track
        au3-math
        au3-module-manager # via effects_base/internal/au3/au3effectsutils.h
        au3-mixer
        au3-preferences
        au3-strings
        au3-track
        au3-utility
        au3-wave-track
        au3-wave-track-fft
        shared
        Qt::Quick
)
set(MODULE_LINK_PUBLIC au3-effects au3-builtin-effects)

set(MODULE_USE_UNITY OFF)

setup_module()

if (AU_BUILD_EFFECTS_TESTS)
    add_subdirectory(tests)
endif()
