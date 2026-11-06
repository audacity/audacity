/**********************************************************************

   Audacity: A Digital Audio Editor
   Audacity(R) is copyright (c) 1999-2012 Audacity Team.
   License: GPL v2 or later.  See License.txt.

   Resample.cpp
   Dominic Mazzoni, Rob Sykes, Vaughan Johnson

******************************************************************//**

\class Resample
\brief Interface to libsoxr.

   This class abstracts the interface to different resampling libraries:

      libsoxr, written by Rob Sykes. LGPL.

   Since Audacity always does resampling on mono streams that are
   contiguous in memory, this class doesn't support multiple channels
   or some of the other optional features of some of these resamplers.

*//*******************************************************************/

#include "Resample.h"
#include "au3-preferences/Prefs.h"
#include "au3-strings/Internat.h"
#include "au3-components/ComponentInterface.h"

#include <soxr.h>

Resample::Resample(const bool useBestMethod, const double dMinFactor, const double dMaxFactor)
{
    this->SetMethod(useBestMethod);
    soxr_quality_spec_t q_spec;
    if (dMinFactor == dMaxFactor) {
        mbWantConstRateResampling = true; // constant rate resampling
        q_spec = soxr_quality_spec("\0\1\4\6"[mMethod], 0);
    } else {
        mbWantConstRateResampling = false; // variable rate resampling
        q_spec = soxr_quality_spec(SOXR_HQ, SOXR_VR);
    }
    mHandle.reset(soxr_create(1, dMinFactor, 1, 0, 0, &q_spec, 0));
}

Resample::~Resample()
{
}

//////////
static const std::initializer_list<EnumValueSymbol> methodNames{
    { wxT("LowQuality"), TranslatableString("math", "Low Quality (Fastest)") },
    { wxT("MediumQuality"), TranslatableString("math", "Medium Quality") },
    { wxT("HighQuality"), TranslatableString("math", "High Quality") },
    { wxT("BestQuality"), TranslatableString("math", "Best Quality (Slowest)") }
};

static auto intChoicesMethod = {
    0, 1, 2, 3
};

EnumSetting< int > Resample::FastMethodSetting{
    wxT("/Quality/LibsoxrSampleRateConverterChoice"),
    methodNames,
    3, // Also best quality as modern PCs are probably fast enough.

    // for migrating old preferences:
    intChoicesMethod,
    wxT("/Quality/LibsoxrSampleRateConverter")
};

EnumSetting< int > Resample::BestMethodSetting
{
    wxT("/Quality/LibsoxrHQSampleRateConverterChoice"),
    methodNames,
    3, // Best Quality,

    // for migrating old preferences:
    intChoicesMethod,
    wxT("/Quality/LibsoxrHQSampleRateConverter")
};

//////////
std::pair<size_t, size_t>
Resample::Process(double factor,
                  const float* inBuffer,
                  size_t inBufferLen,
                  bool lastFlag,
                  float* outBuffer,
                  size_t outBufferLen)
{
    // A flushed soxr resampler must not take more input: the constant-rate
    // engine refuses it and returns no input buffer, and soxr then writes the
    // samples through a null pointer. Input can follow a flush when the
    // sequence being mixed grows after its end was reached; start a fresh
    // signal then.
    if (mFlushed && inBufferLen > 0) {
        soxr_clear(mHandle.get());
        mFlushed = false;
    }

    const size_t inLen = inBufferLen;
    size_t idone, odone;
    if (mbWantConstRateResampling) {
        soxr_process(mHandle.get(),
                     inBuffer, (lastFlag ? ~inBufferLen : inBufferLen), &idone,
                     outBuffer,                           outBufferLen, &odone);
    } else {
        soxr_set_io_ratio(mHandle.get(), 1 / factor, 0);

        inBufferLen = lastFlag ? ~inBufferLen : inBufferLen;
        soxr_process(mHandle.get(),
                     inBuffer, inBufferLen, &idone,
                     outBuffer, outBufferLen, &odone);
    }
    // soxr flushes when the last input is taken whole
    if (lastFlag && idone == inLen) {
        mFlushed = true;
    }
    return { idone, odone };
}

void Resample::SetMethod(const bool useBestMethod)
{
    if (useBestMethod) {
        mMethod = BestMethodSetting.ReadEnum();
    } else {
        mMethod = FastMethodSetting.ReadEnum();
    }
}

void Resample::Reset()
{
    soxr_clear(mHandle.get());
}
