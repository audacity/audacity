/*
 * Audacity: A Digital Audio Editor
 */
#include "au3-time-and-pitch/SpeedChangerFactory.h"

#include "PassthroughSpeedChanger.h"
#include "ResamplingSpeedChanger.h"
#include "TimeStretchingSpeedChanger.h"

#include <cassert>

std::unique_ptr<ISpeedChanger> MakeSpeedChanger(SpeedChangerType type, double sampleRate, size_t numChannels)
{
    switch (type) {
    case SpeedChangerType::Passthrough:
        return std::make_unique<PassthroughSpeedChanger>();
    case SpeedChangerType::Resampling:
        return std::make_unique<ResamplingSpeedChanger>(numChannels);
    case SpeedChangerType::TimeStretching:
        return std::make_unique<TimeStretchingSpeedChanger>(sampleRate, numChannels);
    }
    assert(false);
    return nullptr;
}
