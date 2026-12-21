/**********************************************************************

Audacity: A Digital Audio Editor

  CVSD.cpp

https://www.bluetooth.com/wp-content/uploads/Files/Specification/HTML/Core-62/out/en/br-edr-controller/baseband-specification.html#UUID-00be0b31-be51-dfbe-ac3b-d46c5138704b

**********************************************************************/

#include "CVSD.h"

#include <cstdlib>

int16_t cvsd_reconstruct_sample(T_CVSD_MAIN_STRUCT& params, int16_t decision)
{
    int32_t tmp1, tmp2, tmp3;

    params.In_current = decision;

    params.bit_accum = params.In_current + params.prev1 + params.prev2;

    // Syllabic filter: three identical decisions in a row charge the step
    // size, otherwise it decays back towards the minimum.
    tmp1 = (SYLLABIC_CONST * params.dec_step) >> 15;

    if (std::abs(params.bit_accum) == 3)
        params.dec_step = tmp1 + DELTA_MAX;
    else
        params.dec_step = tmp1 + DELTA_MIN;

    //  Primary reconstruction integration
    tmp1 = (INTEG_B1 * params.dec_prev1) >> 15;
    tmp2 = (INTEG_B2 * params.dec_prev2) >> 15;

    tmp3 = (INTEG_G2D * params.dec_step) >> 15;
    tmp3 = tmp3 * params.In_current;

    tmp1 = tmp1 - tmp2 + tmp3;

    //  Saturation process
    if (tmp1 >= 32767)        // up overflow
        params.Out_current = 32767;
    else if (tmp1 <= -32768)  // down overflow
        params.Out_current = -32768;
    else                      // no overflow
        params.Out_current = tmp1;

    //  Shift
    params.prev2 = params.prev1;
    params.prev1 = params.In_current;

    params.dec_prev2 = params.dec_prev1;
    params.dec_prev1 = params.Out_current;

    return params.Out_current;
}

void cvsd_decode(int16_t* pcmSamples, const uint8_t* cvsd_in_pack, size_t len, T_CVSD_MAIN_STRUCT& params)
{
    for (size_t i = 0; i < len; i++)
    {
        int16_t decision = ((cvsd_in_pack[i / 8] >> (7 - i % 8)) & 1) * 2 - 1;
        pcmSamples[i] = cvsd_reconstruct_sample(params, decision);
    }
}

void cvsd_encode(const int16_t* pcmSamples, size_t len, T_CVSD_MAIN_STRUCT& params,
                 CVSD_BITPACKER& packer, std::vector<uint8_t>& cvsd_out)
{
    for (size_t i = 0; i < len; i++)
    {
        // Decide against the same reconstruction the decoder will compute.
        int16_t decision = pcmSamples[i] > params.Out_current ? 1 : -1;

        cvsd_reconstruct_sample(params, decision);

        // Most significant bit first, matching cvsd_decode()'s (byte >> (7 - i % 8)) & 1
        packer.partialByte <<= 1;
        packer.partialByte |= (decision + 1) >> 1; // -1 --> 0; 1 --> 1
        if (++packer.partialBits == 8) {
            cvsd_out.push_back(packer.partialByte);
            packer.partialByte = 0;
            packer.partialBits = 0;
        }
    }
}

void cvsd_encode_flush(CVSD_BITPACKER& packer, std::vector<uint8_t>& cvsd_out)
{
    if (packer.partialBits > 0) {
        packer.partialByte <<= (8 - packer.partialBits);
        cvsd_out.push_back(packer.partialByte);
        packer.partialByte = 0;
        packer.partialBits = 0;
    }
}
