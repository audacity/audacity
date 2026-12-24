/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <array>

namespace au::trackedit {
//! Parameters for a user-generated procedural tone preset.
struct CustomToneParams
{
    std::array<float, 6> harmonics { 1.0f, 0.4f, 0.2f, 0.1f, 0.05f, 0.02f };
    double attack = 0.01;
    double decay = 2.0;
    double sustain = 0.5;
    double release = 0.05;
    double vibratoRate = 0.0;
    double vibratoDepth = 0.0;
    double detune = 1.0;
    float unison = 0.0f;
};
}
