/**********************************************************************

  Audacity: A Digital Audio Editor

  LegacyCompressorBase.h

  Dominic Mazzoni

**********************************************************************/
#pragma once

#include "au3-utility/MemoryX.h"
#include "au3-command-parameters/ShuttleAutomation.h"
#include "TwoPassSimpleMono.h"

using Floats = ArrayOf<float>;
using Doubles = ArrayOf<double>;

struct LegacyCompressorSettings
{
    static constexpr double thresholdDbDefault = -12.0;
    static constexpr double noiseFloorDbDefault = -40.0;
    static constexpr double ratioDefault = 2.0;
    static constexpr double attackTimeDefault = 0.2;
    static constexpr double releaseTimeDefault = 1.0;
    static constexpr bool normalizeDefault = true;
    static constexpr bool usePeakDefault = false;

    double thresholdDb { thresholdDbDefault };
    double noiseFloorDb { noiseFloorDbDefault };
    double ratio { ratioDefault };
    double attackTime { attackTimeDefault };
    double releaseTime { releaseTimeDefault };
    bool normalize { normalizeDefault };
    bool usePeak { usePeakDefault };
};

class BUILTIN_EFFECTS_API LegacyCompressorBase : public EffectWithSettings<LegacyCompressorSettings, EffectTwoPassSimpleMono>
{
public:
    static const ComponentInterfaceSymbol Symbol;

    LegacyCompressorBase();
    virtual ~LegacyCompressorBase();

    // ComponentInterface implementation

    ComponentInterfaceSymbol GetSymbol() const override;
    TranslatableString GetDescription() const override;
    ManualPageID ManualPage() const override;

    // EffectDefinitionInterface implementation

    EffectType GetType() const override;

    // Effect implementation

    bool Process(EffectInstance& instance, EffectSettings& settings) override;

protected:
    // EffectTwoPassSimpleMono implementation

    bool InitPass1() override;
    bool InitPass2() override;
    bool NewTrackPass1() override;
    bool ProcessPass2(float* buffer, size_t len) override;
    bool TwoBufferProcessPass1(
        float* buffer1, size_t len1, float* buffer2, size_t len2) override;

private:
    // LegacyCompressorBase implementation

    void FreshenCircle();
    float AvgCircle(float x);
    void Follow(
        float* buffer, float* env, size_t len, float* previous, size_t previous_len);
    float DoCompression(float x, double env);

protected:
    double mRMSSum;
    size_t mCircleSize;
    size_t mCirclePos;
    Doubles mCircle;

    LegacyCompressorSettings mSettings;

    double mAttackFactor;
    double mAttackInverseFactor;
    double mDecayFactor;
    double mThreshold;
    double mCompression;
    double mNoiseFloor;
    int mNoiseCounter;
    double mGain;
    double mLastLevel;
    Floats mFollow1, mFollow2;
    size_t mFollowLen;

    double mMax; // MJS

    const EffectParameterMethods& Parameters() const override;

    static constexpr EffectParameter Threshold {
        &LegacyCompressorSettings::thresholdDb, L"Threshold", LegacyCompressorSettings::thresholdDbDefault, -60.0, -1.0, 1
    };
    static constexpr EffectParameter NoiseFloor {
        &LegacyCompressorSettings::noiseFloorDb,
        L"NoiseFloor",
        LegacyCompressorSettings::noiseFloorDbDefault,
        -80.0,
        -20.0,
        1
    };
    static constexpr EffectParameter Ratio {
        &LegacyCompressorSettings::ratio, L"Ratio", LegacyCompressorSettings::ratioDefault, 1.1, 10.0, 0.1, 1
    };
    static constexpr EffectParameter AttackTime {
        &LegacyCompressorSettings::attackTime, L"AttackTime", LegacyCompressorSettings::attackTimeDefault, 0.1, 5.0, 0.01, 2
    };
    static constexpr EffectParameter ReleaseTime {
        &LegacyCompressorSettings::releaseTime, L"ReleaseTime", LegacyCompressorSettings::releaseTimeDefault, 1.0, 30.0, 0.1, 1
    };
    static constexpr EffectParameter Normalize {
        &LegacyCompressorSettings::normalize, L"Normalize", LegacyCompressorSettings::normalizeDefault, false, true, 1
    };
    static constexpr EffectParameter UsePeak {
        &LegacyCompressorSettings::usePeak, L"UsePeak", LegacyCompressorSettings::usePeakDefault, false, true, 1
    };
};
