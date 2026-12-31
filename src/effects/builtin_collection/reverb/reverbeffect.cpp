#include "reverbeffect.h"

#include <algorithm>

#include "framework/global/types/number.h"
#include "framework/global/log.h"

#include "au3-command-parameters/ShuttleAutomation.h"
#include "au3-math/Reverb_libSoX.h"
#include "au3-strings/TranslatableString.h"

namespace au::effects {
struct Reverb_priv_t
{
    reverb_t reverb;
    float* dry;
    float* wet[2];
};

struct Reverb_priv_ex : Reverb_priv_t
{
    Reverb_priv_ex()
        : Reverb_priv_t{}
    {
    }

    ~Reverb_priv_ex()
    {
        reverb_delete(&reverb);
    }
};
}

using namespace au::effects;

ReverbEffect::ReverbEffect()
    : NumberedFactoryPresets("reverb")
{
    SetLinearEffectFlag(true);
}

ReverbEffect::~ReverbEffect()
{
}

std::shared_ptr<::EffectInstance> ReverbEffect::MakeInstance() const
{
    return std::make_shared<Instance>(*this);
}

const EffectParameterMethods& ReverbEffect::Parameters() const
{
    static CapturedParameters<
        ReverbEffect, RoomSize, PreDelay, Reverberance, HfDamping, ToneLow,
        ToneHigh, WetGain, DryGain, StereoWidth, WetOnly>
    parameters;
    return parameters;
}

static const struct
{
    const ::TranslatableString name;
    ReverbSettings preset;
} FactoryPresets[] = {
    // Preset IDs use these slots. Append new presets without reordering existing ones.
    //                         Room  Pre            Hf       Tone Tone  Wet   Dry
    //                         Stereo Wet
    // Name                    Size, Delay, Reverb, Damping, Low, High, Gain,
    // Gain, Width, Only
    // general purpose
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Acoustic"), { 50, 10, 75, 100, 21, 100, -14, 0, 80, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Ambience"), { 100, 55, 100, 50, 53, 38, 0, -10, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Artificial"), { 81, 99, 23, 62, 16, 19, -4, 0, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Clean"), { 50, 10, 75, 100, 55, 100, -18, 0, 75, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Modern"), { 50, 10, 75, 100, 55, 100, -15, 0, 75, false } },
    // vocals
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Vocal I"), { 70, 20, 40, 99, 100, 50, -12, 0, 70, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Vocal II"), { 50, 0, 50, 99, 50, 100, -1, -1, 70, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Dance Vocal"), { 90, 2, 60, 77, 30, 51, -10, 0, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Modern Vocal"), { 66, 27, 77, 8, 0, 51, -10, 0, 68, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Voice Tail"), { 66, 27, 100, 8, 0, 51, -6, 0, 68, false } },
    // room sizes
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Bathroom"), { 16, 8, 80, 0, 0, 100, -6, 0, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Small Room Bright"), { 30, 10, 50, 50, 50, 100, -1, -1, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Small Room Dark"), { 30, 10, 50, 50, 100, 0, -1, -1, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Medium Room"), { 75, 10, 40, 50, 100, 70, -1, -1, 70, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Large Room"), { 85, 10, 40, 50, 100, 80, 0, -6, 90, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Church Hall"), { 90, 32, 60, 50, 100, 50, 0, -12, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Cathedral"), { 90, 16, 90, 50, 100, 0, 0, -20, 100, false } },
    /*: This is the name of an effect preset */
    { TranslatableString("effects-reverb", "Big Cave"), { 100, 55, 100, 50, 53, 38, 5, -3, 100, false } },
};

//
// ReverbEffect
//

const ComponentInterfaceSymbol ReverbEffect::Symbol { TranslatableString("effects-reverb", "Reverb") };

ComponentInterfaceSymbol ReverbEffect::GetSymbol() const
{
    return Symbol;
}

::TranslatableString ReverbEffect::GetDescription() const
{
    return ::TranslatableString("effects-reverb", "Adds ambience or a “hall effect”");
}

ManualPageID ReverbEffect::ManualPage() const
{
    return L"Reverb";
}

// EffectDefinitionInterface implementation

EffectType ReverbEffect::GetType() const
{
    return EffectTypeProcess;
}

auto ReverbEffect::RealtimeSupport() const -> RealtimeSince
{
    return RealtimeSince::After_3_1;
}

static size_t BLOCK = 16384;

ReverbEffect::Instance::Instance(const PerTrackEffect& effect)
    : PerTrackEffect::Instance{effect}
{
}

bool ReverbEffect::Instance::ProcessInitialize(
    EffectSettings& settings, double sampleRate, ChannelNames chanMap)
{
    // For descructive processing, fix the number of channels, maybe as 1 not 2
    auto& rs = GetSettings(settings);
    mChannels = rs.mStereoWidth ? 2 : 1;

    return InstanceInit(
        settings, sampleRate, mState, chanMap, /* forceStereo = */ false);
}

bool ReverbEffect::Instance::InstanceInit(
    const EffectSettings& settings, double sampleRate, ReverbState& state,
    ChannelNames chanMap, bool forceStereo)
{
    const auto& rs = GetSettings(settings);

    bool isStereo = false;
    state.mNumChans = 1;
    if (
        (chanMap && chanMap[0] != ChannelNameEOL
         && chanMap[1] == ChannelNameFrontRight)
        || forceStereo) {
        isStereo = true;
        state.mNumChans = 2;
    }

    state.mP = std::make_unique<Reverb_priv_ex[]>(state.mNumChans);

    for (unsigned int i = 0; i < state.mNumChans; i++) {
        reverb_create(
            &state.mP[i].reverb, sampleRate, rs.mWetGain, rs.mRoomSize,
            rs.mReverberance, rs.mHfDamping, rs.mPreDelay,
            rs.mStereoWidth * (isStereo ? 1 : 0), rs.mToneLow, rs.mToneHigh, BLOCK,
            state.mP[i].wet);
    }

    return true;
}

bool ReverbEffect::Instance::ProcessFinalize() noexcept
{
    return true;
}

bool ReverbEffect::Instance::RealtimeInitialize(
    EffectSettings& settings, double sampleRate, size_t)
{
    SetBlockSize(512);
    mSlaves.clear();

    mLastAppliedSettings = GetSettings(settings);
    mLastSampleRate = sampleRate;

    return true;
}

bool ReverbEffect::Instance::RealtimeAddProcessor(
    EffectSettings& settings, EffectOutputs*, unsigned numChannels,
    float sampleRate)
{
    ReverbEffect::Instance slave(mProcessor);

    // The notion of ChannelNames is unavailable here,
    // so we'll have to force the stereo init, if this is the case
    //
    InstanceInit(
        settings, sampleRate, slave.mState, /*ChannelNames=*/ nullptr,
        /*forceStereo=*/ (numChannels == 2));

    mSlaves.push_back(std::move(slave));
    return true;
}

bool ReverbEffect::Instance::RealtimeFinalize(EffectSettings& settings) noexcept
{
    UNUSED(settings);
    mSlaves.clear();
    return true;
}

size_t ReverbEffect::Instance::RealtimeProcess(
    size_t group, EffectSettings& settings, const float* const* inbuf,
    float* const* outbuf, size_t numSamples)
{
    const auto& incomingSettings = GetSettings(settings);
    if (!(incomingSettings == mLastAppliedSettings)) {
        const bool onlySimpleOnes
            =OnlySimpleParametersChanged(incomingSettings, mLastAppliedSettings);

        for (auto& slave : mSlaves) {
            for (unsigned int i = 0; i < slave.mState.mNumChans; i++) {
                auto& reverbCore = slave.mState.mP[i].reverb;
                const auto& is = incomingSettings;

                if (onlySimpleOnes) {
                    reverb_set_simple_params(
                        &reverbCore, mLastSampleRate, is.mWetGain, is.mReverberance,
                        is.mHfDamping, is.mToneLow, is.mToneHigh);
                } else {
                    // One of the non-simple parameters changed, so we need to
                    // do a full reinit
                    reverb_init(
                        &reverbCore, mLastSampleRate, is.mWetGain, is.mRoomSize,
                        is.mReverberance, is.mHfDamping, is.mPreDelay,
                        is.mStereoWidth, is.mToneLow, is.mToneHigh);
                }
            }
        }

        mLastAppliedSettings = incomingSettings;
    }

    if (group >= mSlaves.size()) {
        return 0;
    }
    return InstanceProcess(
        settings, mSlaves[group].mState, inbuf, outbuf, numSamples);
}

bool ReverbEffect::Instance::RealtimeSuspend()
{
    for (auto& slave : mSlaves) {
        for (unsigned int i = 0; i < slave.mState.mNumChans; i++) {
            reverb_clear(&(slave.mState.mP[i].reverb));
        }
    }

    return true;
}

unsigned ReverbEffect::Instance::GetAudioOutCount() const
{
    return mChannels;
}

unsigned ReverbEffect::Instance::GetAudioInCount() const
{
    return mChannels;
}

size_t ReverbEffect::Instance::ProcessBlock(
    EffectSettings& settings, const float* const* inBlock,
    float* const* outBlock, size_t blockLen)
{
    return InstanceProcess(settings, mState, inBlock, outBlock, blockLen);
}

size_t ReverbEffect::Instance::InstanceProcess(
    EffectSettings& settings, ReverbState& state, const float* const* inBlock,
    float* const* outBlock, size_t blockLen)
{
    auto& rs = GetSettings(settings);

    const float* ichans[2] = { NULL, NULL };
    float* ochans[2] = { NULL, NULL };

    for (unsigned int c = 0; c < state.mNumChans; c++) {
        ichans[c] = inBlock[c];
        ochans[c] = outBlock[c];
    }

    float const dryMult = rs.mWetOnly ? 0 : dB_to_linear(rs.mDryGain);

    auto remaining = blockLen;

    while (remaining)
    {
        auto len = std::min(remaining, decltype(remaining)(BLOCK));
        for (unsigned int c = 0; c < state.mNumChans; c++) {
            // Write the input samples to the reverb fifo.  Returned value is the
            // address of the fifo buffer which contains a copy of the input
            // samples.
            state.mP[c].dry
                =(float*)fifo_write(&state.mP[c].reverb.input_fifo, len, ichans[c]);
            reverb_process(&state.mP[c].reverb, len);
        }

        if (state.mNumChans == 2) {
            for (decltype(len) i = 0; i < len; i++) {
                for (int w = 0; w < 2; w++) {
                    ochans[w][i]
                        =dryMult * state.mP[w].dry[i]
                          + 0.5 * (state.mP[0].wet[w][i] + state.mP[1].wet[w][i]);
                }
            }
        } else {
            for (decltype(len) i = 0; i < len; i++) {
                ochans[0][i] = dryMult * state.mP[0].dry[i] + state.mP[0].wet[0][i];
            }
        }

        remaining -= len;

        for (unsigned int c = 0; c < state.mNumChans; c++) {
            ichans[c] += len;
            ochans[c] += len;
        }
    }

    return blockLen;
}

RegistryPaths ReverbEffect::GetFactoryPresets() const
{
    RegistryPaths names;

    for (size_t i = 0; i < WXSIZEOF(FactoryPresets); i++) {
        names.push_back(FactoryPresets[i].name.translated().toStdString());
    }

    return names;
}

std::string ReverbEffect::factorySourceName(std::size_t index) const
{
    return index < WXSIZEOF(FactoryPresets) ? FactoryPresets[index].name.msgid().toStdString() : std::string();
}

NumberedFactoryPresets::LegacyMatch ReverbEffect::matchLegacyFactoryPreset(const std::string& name, LegacySpelling spelling) const
{
    const auto value = wxString::FromUTF8(name);
    if (value.empty() || spelling != LegacySpelling::Original) {
        return {};
    }

    const auto names = GetFactoryPresets();
    const auto it = std::find(names.begin(), names.end(), value);
    if (it == names.end()) {
        return {};
    }
    if (std::find(it + 1, names.end(), value) != names.end()) {
        return { .ambiguous = true };
    }
    return { .index = static_cast<int>(std::distance(names.begin(), it)) };
}

OptionalMessage
ReverbEffect::LoadFactoryPreset(int id, EffectSettings& settings) const
{
    if (id < 0 || id >= (int)WXSIZEOF(FactoryPresets)) {
        return {};
    }

    ReverbEffect::GetSettings(settings) = FactoryPresets[id].preset;

    return { nullptr };
}

bool au::effects::operator==(const ReverbSettings& a, const ReverbSettings& b)
{
    // With C++20, all of this can be replaced by =default
    return muse::is_equal(a.mRoomSize, b.mRoomSize)
           && muse::is_equal(a.mPreDelay, b.mPreDelay)
           && muse::is_equal(a.mReverberance, b.mReverberance)
           && muse::is_equal(a.mHfDamping, b.mHfDamping)
           && muse::is_equal(a.mToneLow, b.mToneLow)
           && muse::is_equal(a.mToneHigh, b.mToneHigh)
           && muse::is_equal(a.mWetGain, b.mWetGain)
           && muse::is_equal(a.mDryGain, b.mDryGain)
           && muse::is_equal(a.mStereoWidth, b.mStereoWidth)
           && (a.mWetOnly == b.mWetOnly);
}

bool au::effects::OnlySimpleParametersChanged(
    const ReverbSettings& a, const ReverbSettings& b)
{
    // A "simple" reverb parameter is one that when changed, does not require the
    // reverb allpass/comb filters to be reset. This distinction enables us to
    // code things so that the user can keep hearing the processed sound while
    // they tweak one of the simple parameters.

    const bool oneSimpleParameterChanged =

        !muse::is_equal(a.mReverberance, b.mReverberance)
        || !muse::is_equal(a.mHfDamping, b.mHfDamping)
        || !muse::is_equal(a.mToneLow, b.mToneLow)
        || !muse::is_equal(a.mToneHigh, b.mToneHigh)
        || (a.mWetGain != b.mWetGain);

    const bool allNonSimpleParametersStayedTheSame =

        muse::is_equal(a.mRoomSize, b.mRoomSize)
        && muse::is_equal(a.mPreDelay, b.mPreDelay)
        && muse::is_equal(a.mStereoWidth, b.mStereoWidth);

    return oneSimpleParameterChanged && allNonSimpleParametersStayedTheSame;
}
