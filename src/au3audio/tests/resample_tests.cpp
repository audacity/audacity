/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <algorithm>
#include <cmath>
#include <vector>

#include "au3-math/Resample.h"

namespace au::au3audio {
constexpr double IN_RATE = 44100.0;
constexpr double OUT_RATE = 48000.0;
constexpr double FACTOR = OUT_RATE / IN_RATE;
constexpr size_t CHUNK = 1024; // MixerSource::sProcessLen
constexpr float AMPLITUDE = 0.5f;

//! A sine of AMPLITUDE, starting at sample `from` of an endless signal
static std::vector<float> sine(size_t from, size_t length)
{
    std::vector<float> samples(length);
    for (size_t i = 0; i < length; ++i) {
        samples[i] = AMPLITUDE * static_cast<float>(std::sin(2.0 * M_PI * 440.0 * (from + i) / IN_RATE));
    }
    return samples;
}

//! Feeds `input` in chunks of `inChunk`, the last one with lastFlag, then drains until soxr gives nothing more,
//! the way MixerSource does at the end of a sequence. Returns the whole output.
static std::vector<float> resampleToEnd(Resample& resample, const std::vector<float>& input, size_t inChunk,
                                        size_t outChunk)
{
    std::vector<float> output;
    std::vector<float> outBuffer(outChunk);
    size_t pos = 0;
    while (pos < input.size()) {
        const size_t len = std::min(inChunk, input.size() - pos);
        const bool last = pos + len == input.size();
        const auto [idone, odone] = resample.Process(FACTOR, input.data() + pos, len, last, outBuffer.data(), outChunk);
        pos += idone;
        output.insert(output.end(), outBuffer.begin(), outBuffer.begin() + odone);
    }
    while (true) {
        const auto [idone, odone] = resample.Process(FACTOR, nullptr, 0, true, outBuffer.data(), outChunk);
        if (odone == 0) {
            break;
        }
        output.insert(output.end(), outBuffer.begin(), outBuffer.begin() + odone);
    }
    return output;
}

static float peak(const std::vector<float>& samples)
{
    float result = 0.0f;
    for (float s : samples) {
        result = std::max(result, std::abs(s));
    }
    return result;
}

//! Constant rate (no time track) and variable rate (time track), as MixerSource creates them
class ResampleTests : public ::testing::TestWithParam<bool /*constantRate*/>
{
protected:
    Resample makeResample() const
    {
        const bool constantRate = GetParam();
        return constantRate ? Resample(true, FACTOR, FACTOR) : Resample(true, FACTOR / 2, FACTOR * 2);
    }
};

INSTANTIATE_TEST_SUITE_P( , ResampleTests, ::testing::Values(true, false),
                          [](const auto& info) { return info.param ? "ConstantRate" : "VariableRate"; });

/**
 * @brief The usual path is unchanged: feeding a sequence in mixer-sized chunks gives the same
 *        output as feeding it at once
 */
TEST_P(ResampleTests, Process_InChunks_MatchesOneCall)
{
    //! [GIVEN] A sequence of 10 chunks and a half
    const std::vector<float> input = sine(0, 10 * CHUNK + CHUNK / 2);

    //! [WHEN] It is resampled in chunks, and at once
    Resample chunked = makeResample();
    Resample whole = makeResample();
    const std::vector<float> chunkedOut = resampleToEnd(chunked, input, CHUNK, CHUNK);
    const std::vector<float> wholeOut = resampleToEnd(whole, input, input.size(), 4 * input.size());

    //! [THEN] The outputs are the same, and as long as the input at the new rate
    ASSERT_EQ(chunkedOut.size(), wholeOut.size());
    for (size_t i = 0; i < wholeOut.size(); ++i) {
        ASSERT_NEAR(chunkedOut[i], wholeOut[i], 1e-6) << "sample " << i;
    }
    EXPECT_NEAR(static_cast<double>(wholeOut.size()), input.size() * FACTOR, 2.0);
}

/**
 * @brief The last input is fed in parts when the output buffer is too small to take it whole.
 *        The resampler must not restart between those parts
 */
TEST_P(ResampleTests, Process_LastInputTakenInParts_MatchesOneCall)
{
    //! [GIVEN] A sequence fed as one last chunk into a small output buffer
    const std::vector<float> input = sine(0, 4 * CHUNK);
    Resample small = makeResample();
    Resample whole = makeResample();

    //! [WHEN] It is resampled
    const std::vector<float> smallOut = resampleToEnd(small, input, input.size(), CHUNK / 4);
    const std::vector<float> wholeOut = resampleToEnd(whole, input, input.size(), 4 * input.size());

    //! [THEN] The output is the same as with a buffer large enough
    ASSERT_EQ(smallOut.size(), wholeOut.size());
    for (size_t i = 0; i < wholeOut.size(); ++i) {
        ASSERT_NEAR(smallOut[i], wholeOut[i], 1e-6) << "sample " << i;
    }
}

/**
 * @brief Input that follows a flush (the sequence grew after its end was reached) is resampled
 *        as by a new resampler: nothing of the flushed signal leaks into it.
 *        A new resampler is also what MixerSource::Reposition() makes in the same situation.
 *        Fed into the flushed soxr resampler, it crashed in _soxr_deinterleave at constant rate
 *        (AU4-19J1) and came out as near silence at variable rate
 */
TEST_P(ResampleTests, Process_InputAfterFlush_MatchesNewResampler)
{
    //! [GIVEN] A resampler that was given a sequence to its end and drained
    const std::vector<float> first = sine(0, 5 * CHUNK);
    Resample resample = makeResample();
    resampleToEnd(resample, first, CHUNK, CHUNK);

    //! [WHEN] The sequence grows, and the rest of it is fed
    const std::vector<float> more = sine(first.size(), 5 * CHUNK);
    const std::vector<float> moreOut = resampleToEnd(resample, more, CHUNK, CHUNK);

    //! [THEN] The output is what a new resampler gives for the same input
    Resample fresh = makeResample();
    const std::vector<float> freshOut = resampleToEnd(fresh, more, CHUNK, CHUNK);
    ASSERT_EQ(moreOut.size(), freshOut.size());
    for (size_t i = 0; i < freshOut.size(); ++i) {
        ASSERT_EQ(moreOut[i], freshOut[i]) << "sample " << i;
    }
}

/**
 * @brief Around a flush and the input that follows it the output stays within the signal's level:
 *        the restart adds no spike
 */
TEST_P(ResampleTests, Process_InputAfterFlush_NoSpike)
{
    //! [GIVEN] A sine given to its end, then continued after the flush
    const std::vector<float> first = sine(0, 5 * CHUNK);
    const std::vector<float> more = sine(first.size(), 5 * CHUNK);
    Resample resample = makeResample();

    //! [WHEN] Both parts are resampled
    std::vector<float> out = resampleToEnd(resample, first, CHUNK, CHUNK);
    const std::vector<float> moreOut = resampleToEnd(resample, more, CHUNK, CHUNK);
    out.insert(out.end(), moreOut.begin(), moreOut.end());

    //! [THEN] No sample goes noticeably above the sine's amplitude
    EXPECT_LE(peak(out), AMPLITUDE * 1.05f);
}

/**
 * @brief After a flush, drain calls without input return the rest of the signal once, then nothing:
 *        they don't restart the resampler
 */
TEST_P(ResampleTests, Process_DrainAfterFlush_ReturnsNothingMore)
{
    //! [GIVEN] A resampler that was given a sequence to its end and drained
    Resample resample = makeResample();
    resampleToEnd(resample, sine(0, 3 * CHUNK), CHUNK, CHUNK);

    //! [WHEN] The mixer keeps asking for output without input
    std::vector<float> outBuffer(CHUNK);
    size_t produced = 0;
    for (int i = 0; i < 10; ++i) {
        produced += resample.Process(FACTOR, nullptr, 0, true, outBuffer.data(), CHUNK).second;
    }

    //! [THEN] Nothing more comes
    EXPECT_EQ(produced, 0u);
}
}
