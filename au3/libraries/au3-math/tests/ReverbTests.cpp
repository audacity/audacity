/* SPDX-License-Identifier: GPL-2.0-or-later */

#include <array>
#include <cmath>

#include "Reverb_libSoX.h"

#include <catch2/catch.hpp>

namespace {
struct Response
{
    double leftEnergy {};
    double rightEnergy {};
    double maxDifference {};
};

class Reverb final
{
public:
    Reverb(double sampleRate, double width)
        : mSampleRate(sampleRate)
    {
        reverb_create(&mState, mSampleRate, 0, 50, 50, 50, 0, width,
                      100, 100, BlockSize, mOutput);
    }

    ~Reverb()
    {
        reverb_delete(&mState);
    }

    Reverb(const Reverb&) = delete;
    Reverb& operator=(const Reverb&) = delete;

    void SetWidth(double width)
    {
        reverb_init(&mState, mSampleRate, 0, 50, 50, 50, 0, width, 100, 100);
    }

    Response MeasureImpulse()
    {
        Response response;
        std::array<float, BlockSize> input {};
        for (int block = 0; block < 128; ++block) {
            input.fill(0);
            if (block == 0) {
                input[0] = 1;
            }
            fifo_write(&mState.input_fifo, input.size(), input.data());
            reverb_process(&mState, input.size());
            for (size_t i = 0; i < input.size(); ++i) {
                response.leftEnergy += mOutput[0][i] * mOutput[0][i];
                response.rightEnergy += mOutput[1][i] * mOutput[1][i];
                response.maxDifference = std::max(response.maxDifference,
                                                 std::abs(double(mOutput[0][i]) - mOutput[1][i]));
            }
        }
        return response;
    }

private:
    static constexpr size_t BlockSize = 256;
    double mSampleRate;
    reverb_t mState {};
    float* mOutput[2] {};
};
}

TEST_CASE("Reverb produces identical wet outputs at zero stereo width", "[reverb]")
{
    Reverb reverb(GENERATE(44100.0, 48000.0), 0);
    const auto response = reverb.MeasureImpulse();
    REQUIRE(response.leftEnergy > 0);
    REQUIRE(response.rightEnergy > 0);
    REQUIRE(response.maxDifference == 0);
}

TEST_CASE("Reverb refreshes both wet outputs after switching to zero width", "[reverb]")
{
    Reverb reverb(GENERATE(44100.0, 48000.0), 100);
    REQUIRE(reverb.MeasureImpulse().rightEnergy > 0);
    reverb.SetWidth(0);
    const auto response = reverb.MeasureImpulse();
    REQUIRE(response.leftEnergy > 0);
    REQUIRE(response.rightEnergy > 0);
    REQUIRE(response.maxDifference == 0);
}

TEST_CASE("Reverb retains distinct wet outputs at nonzero stereo width", "[reverb]")
{
    Reverb reverb(GENERATE(44100.0, 48000.0), 100);
    const auto response = reverb.MeasureImpulse();
    REQUIRE(response.leftEnergy > 0);
    REQUIRE(response.rightEnergy > 0);
    REQUIRE(response.maxDifference > 0);
}
