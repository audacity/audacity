/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "ISpeedChanger.h"

#include <cstddef>
#include <functional>
#include <memory>

enum class SpeedChangerType {
    Passthrough,
    Resampling,
    TimeStretching,
};

using SpeedChangerFactory = std::function<std::unique_ptr<ISpeedChanger>(SpeedChangerType, double sampleRate, size_t numChannels)>;

TIME_AND_PITCH_API std::unique_ptr<ISpeedChanger> MakeSpeedChanger(SpeedChangerType type, double sampleRate, size_t numChannels);
