/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <memory>
#include <vector>

#include "audio/idevice.h"

class SpeedChangerSwitch;
class VarispeedDevice;

namespace au::au4audio {
//! A device that only plays, through a VarispeedDevice: its clock runs as fast as the speed set, as master's AudioIO
//! sees it. Its callback is called with at most VarispeedDevice::MaxEngineBlockSize frames at a time, and several times
//! per callback of the device at another speed than 1.
class SpeedChangingDevice final : public audio::IDevice, private audio::IDeviceCallback
{
public:
    //! @param device opened, only to play
    //! @param varispeed and its speed changer outlive this; prepared while started, they are released once stopped
    SpeedChangingDevice(std::unique_ptr<audio::IDevice> device, VarispeedDevice& varispeed, SpeedChangerSwitch& speedChanger);
    ~SpeedChangingDevice() override;

    double sampleRate() const override;
    int blockSize() const override;
    int numInputChannels() const override { return 0; }
    int numOutputChannels() const override;
    double inputLatency() const override { return 0.0; }
    //! From the callback, until what it gives starts to play: the device's, and what the speed changer holds and gave
    //! that didn't play yet. Before it starts, as much as that may be.
    double outputLatency() const override;
    void start(audio::IDeviceCallback& callback) override;
    void stop() override;
    int xrunCount() const override;
    double clockRatio() const override;
    double nextClockRatio() const override;
    double maxClockRatio() const override;

private:
    // IDeviceCallback, of the device
    void process(const float* const* input, int numInputChannels, float* const* output, int numOutputChannels, int frames) override;

    //! What the callback gives the VarispeedDevice
    void fromCallback(float* output, unsigned long frames);

    std::unique_ptr<audio::IDevice> m_device;
    VarispeedDevice& m_varispeed;
    SpeedChangerSwitch& m_speedChanger;
    const int m_numChannels;
    audio::IDeviceCallback* m_callback = nullptr;

    // Device thread
    std::vector<float> m_interleaved;
    std::vector<std::vector<float> > m_callbackOutput;
    std::vector<float*> m_callbackPointers;
};
}
