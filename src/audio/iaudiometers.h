/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "framework/global/modularity/imoduleinterface.h"

#include "iaudiometer.h"

namespace au::audio {
//! A context's meters: what the streams started for its project feed
class IAudioMeters : MODULE_CONTEXT_INTERFACE
{
    INTERFACE_ID(IAudioMeters)

public:
    virtual ~IAudioMeters() = default;

    virtual IAudioMeterPtr playbackMeter() const = 0;
    virtual IAudioMeterPtr captureMeter() const = 0;
};
}
