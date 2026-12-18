/**********************************************************************

Audacity: A Digital Audio Editor

@file SampleRate.h
@brief Inclusive range of supported sample rates

**********************************************************************/

#ifndef __AUDACITY_SAMPLE_RATE__
#define __AUDACITY_SAMPLE_RATE__

#include <limits>

namespace SampleRate {
inline constexpr double Min = 1.0;
inline constexpr double Max = std::numeric_limits<int>::max();
}

#endif
