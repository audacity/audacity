/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <cstdint>

namespace au::au4audio {
//! What the device callback has played, for transportTime(): from `time`, `frames` contiguous frames
struct PlayedRange {
    double time = 0.0;
    unsigned long frames = 0;
    //! How many seeks the device callback had seen when it played them
    uint64_t seeks = 0;
};
}
