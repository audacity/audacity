#ifndef AUDACITY_CVSD_H
#define AUDACITY_CVSD_H

#include <cstdint>
#include <vector>

// CVSD codec, implemented after the Bluetooth baseband specification:
// https://www.bluetooth.com/wp-content/uploads/Files/Specification/HTML/Core-62/out/en/br-edr-controller/baseband-specification.html#UUID-00be0b31-be51-dfbe-ac3b-d46c5138704b

#define DELTA_MIN           (int32_t)(0.0001 * 32768)
#define DELTA_MAX           (int32_t)(0.0078 * 32768)
#define SYLLABIC_CONST      (int32_t)(0.9845 * 32768)
#define INTEG_B1            (int32_t)(1.2708 * 32768)
#define INTEG_B2            (int32_t)(0.3202 * 32768)
#define INTEG_G2D           (int32_t)(1.5092 * 32768)

typedef struct
{
    int16_t prev1;       // previous decision (-1/+1)
    int16_t prev2;       // decision before prev1
    int16_t In_current;  // current decision (-1/+1)
    int16_t Out_current; // last reconstructed sample
    int32_t bit_accum;   // run-length sum of the last three decisions
    int16_t dec_step;    // adapted step size (magnitude, always positive)
    int16_t dec_prev1;    // previous reconstructed sample
    int16_t dec_prev2;   // reconstruction before dec_prev1
} T_CVSD_MAIN_STRUCT;

// Holds the partially filled byte while packing decision bits (MSB first).
struct CVSD_BITPACKER {
    uint8_t partialByte = 0;
    int partialBits = 0;
};


int16_t cvsd_reconstruct_sample(T_CVSD_MAIN_STRUCT& params, int16_t decision);

void cvsd_decode(int16_t* pcmSamples, const uint8_t* cvsd_in_pack, size_t len, T_CVSD_MAIN_STRUCT& params);

void cvsd_encode(const int16_t* pcmSamples, size_t len, T_CVSD_MAIN_STRUCT& params,
                 CVSD_BITPACKER& packer, std::vector<uint8_t>& cvsd_out);

void cvsd_encode_flush(CVSD_BITPACKER& packer, std::vector<uint8_t>& cvsd_out);

#endif //AUDACITY_CVSD_H
