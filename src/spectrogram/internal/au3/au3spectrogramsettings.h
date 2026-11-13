/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <memory>

#include "iglobalspectrogramconfiguration.h"
#include "spectrogramtypes.h"
#include "tft/TimeFrequencyCalculator.h"

#include "au3-math/SampleFormat.h"
#include "au3-fft/RealFFTf.h"
#include "au3-track/TrackAttachment.h"

class EnumValueSymbols;
struct FFTParam;
class SpectrumPrefs;
class wxArrayStringEx;
class WaveChannel;
class WaveTrack;

namespace au::spectrogram {
class Au3SpectrogramSettings : public TrackAttachment
{
public:
    static void setGlobalSpectrogramConfiguration(std::weak_ptr<IGlobalSpectrogramConfiguration> globalConfig);

    static const Au3SpectrogramSettings& Get(const WaveTrack&);
    static Au3SpectrogramSettings& Get(WaveTrack&);

    Au3SpectrogramSettings() = default;
    Au3SpectrogramSettings(const Au3SpectrogramSettings& other);
    Au3SpectrogramSettings& operator=(const Au3SpectrogramSettings& other);
    ~Au3SpectrogramSettings();

    void CacheWindows();
    float findBin(float frequency, float binUnit) const;

public:
    bool syncWithGlobalSettings = true;
    double minFreq = 0;
    double maxFreq = 0;
    int range = 0;
    int gain = 0;
    int frequencyGain = 0;
    SpectrogramColorScheme colorScheme = static_cast<SpectrogramColorScheme>(0);
    SpectrogramScale scaleType = static_cast<SpectrogramScale>(0);
    SpectrogramAlgorithm algorithm = static_cast<SpectrogramAlgorithm>(0);

    bool isConstantQ() const { return bandwidthMode() != SpectrogramBandwidthMode::Constant && algorithm == SpectrogramAlgorithm::Frequencies; }
    bool matches(std::optional<SpectrogramAlgorithm> _algorithm, std::optional<SpectrogramWindowType> _windowType, int _windowSize, int _zeroPaddingFactor, std::optional<SpectrogramBandwidthMode> _bandwidthMode, std::optional<SpectrogramQfactor> _qfactor) const {
        if (_bandwidthMode != bandwidthMode()) return false;
        if (algorithm != _algorithm) return false;
        if (isConstantQ())
        {
            return   _qfactor == qfactor();
        }
        else
        {
            return _windowType == WindowType() && _windowSize == WindowSize() && _zeroPaddingFactor == ZeroPaddingFactor();
        }
    }

    SpectrogramWindowType WindowType() const { return m_windowType; }
    void SetWindowType(SpectrogramWindowType type);

    int WindowSize() const { return m_windowSize; }
    void SetWindowSize(int size);

    int ZeroPaddingFactor() const;
    void SetZeroPaddingFactor(int factor);

    SpectrogramBandwidthMode bandwidthMode() const { return m_bandwidthMode; }
    void setBandwidthMode(SpectrogramBandwidthMode mode);

    SpectrogramQfactor qfactor() const { return m_qfactor; }
    void setQfactor(SpectrogramQfactor q);

    size_t GetFFTLength() const;
    size_t NBins() const;
    float calculateQ() const;

    // Variables used for computing the spectrum
    HFFT hFFT;
    Floats window;

    // Two other windows for computing reassigned spectrogram
    Floats tWindow;        // Window times time parameter
    Floats dWindow;        // Derivative of window

    // calculator needed for constant-Q spectrogram
    std::unique_ptr<TFT::ITimeFrequencyCalculator> pTFCalculator;


private:
    enum {
        LogMinWindowSize = 3,
        LogMaxWindowSize = 15,

        NumWindowSizes = LogMaxWindowSize - LogMinWindowSize + 1,
    };

private:
    void DestroyWindows();

    void CopyTo(::Track& track) const override;
    void WriteXMLAttributes(XMLWriter& writer) const override;
    bool HandleXMLAttribute(const std::string_view& attr, const XMLAttributeValueView& valueVuew) override;

private:
    // Changing any of these destroys the windows
    SpectrogramWindowType m_windowType = static_cast<SpectrogramWindowType>(0);
    int m_windowSize = 0;
    int m_zeroPaddingFactor = 0;
    SpectrogramBandwidthMode m_bandwidthMode = SpectrogramBandwidthMode::Constant;
    SpectrogramQfactor m_qfactor = SpectrogramQfactor::Cpb_24;
};
}
