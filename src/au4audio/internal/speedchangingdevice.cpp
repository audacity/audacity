/*
 * Audacity: A Digital Audio Editor
 */
#include "speedchangingdevice.h"

#include <algorithm>
#include <cmath>

#include "au3-audio-devices/VarispeedDevice.h"
#include "au3-time-and-pitch/SpeedChangers/SpeedChangerSwitch.h"

using namespace au::au4audio;

namespace {
//! The device may call back with more frames than it said it would: those are given to the VarispeedDevice in parts
constexpr int minDeviceFramesAtOnce = 4096;
}

SpeedChangingDevice::SpeedChangingDevice(std::unique_ptr<audio::IDevice> device, VarispeedDevice& varispeed,
                                         SpeedChangerSwitch& speedChanger)
    : m_device{std::move(device)}, m_varispeed{varispeed}, m_speedChanger{speedChanger}, m_numChannels{m_device->numOutputChannels()},
    m_interleaved(static_cast<size_t>(std::max(m_device->blockSize(), minDeviceFramesAtOnce) * m_numChannels)),
    m_callbackOutput(static_cast<size_t>(m_numChannels), std::vector<float>(VarispeedDevice::MaxEngineBlockSize)),
    m_callbackPointers(static_cast<size_t>(m_numChannels))
{
}

SpeedChangingDevice::~SpeedChangingDevice()
{
    stop();
}

double SpeedChangingDevice::sampleRate() const
{
    return m_device->sampleRate();
}

int SpeedChangingDevice::blockSize() const
{
    return static_cast<int>(VarispeedDevice::MaxEngineBlockSize);
}

int SpeedChangingDevice::numOutputChannels() const
{
    return m_numChannels;
}

double SpeedChangingDevice::outputLatency() const
{
    const double rate = m_device->sampleRate();
    if (!m_callback) {
        return m_device->outputLatency() + static_cast<double>(m_speedChanger.MaxPossibleLatency()) / rate;
    }
    // What is held plays at the speed it was given at, which may not be that of now: an approximation
    return m_device->outputLatency() + m_varispeed.NumEngineFramesHeld() / m_varispeed.ClockRatio() / rate;
}

void SpeedChangingDevice::start(audio::IDeviceCallback& callback)
{
    const double rate = m_device->sampleRate();
    const auto numChannels = static_cast<size_t>(m_numChannels);
    m_speedChanger.Prepare(rate, numChannels);
    m_varispeed.Prepare(rate, numChannels);
    m_callback = &callback;
    m_device->start(*this);
}

void SpeedChangingDevice::stop()
{
    if (!m_callback) {
        return;
    }
    m_device->stop();
    m_callback = nullptr;
    m_varispeed.Release();
    m_speedChanger.Release();
}

int SpeedChangingDevice::xrunCount() const
{
    return m_device->xrunCount();
}

double SpeedChangingDevice::clockRatio() const
{
    return m_varispeed.ClockRatio();
}

double SpeedChangingDevice::nextClockRatio() const
{
    return m_varispeed.Speed();
}

double SpeedChangingDevice::maxClockRatio() const
{
    return VarispeedDevice::MaxSpeed;
}

void SpeedChangingDevice::process(const float* const*, int, float* const* output, int numOutputChannels, int frames)
{
    const auto maxFrames = static_cast<int>(m_interleaved.size()) / std::max(1, m_numChannels);
    for (int done = 0; done < frames;) {
        const int count = std::min(frames - done, maxFrames);
        VarispeedDevice::EngineCallback engine = [](void* context, const void*, float* output, unsigned long frames) -> int {
            static_cast<SpeedChangingDevice*>(context)->fromCallback(output, frames);
            return 0;
        };
        m_varispeed.Process(nullptr, m_interleaved.data(), static_cast<unsigned long>(count), engine, this);
        for (int ch = 0; ch < numOutputChannels; ++ch) {
            if (!output[ch]) {
                continue;
            }
            for (int i = 0; i < count; ++i) {
                output[ch][done + i] = ch < m_numChannels ? m_interleaved[static_cast<size_t>(i * m_numChannels + ch)] : 0.f;
            }
        }
        done += count;
    }
}

void SpeedChangingDevice::fromCallback(float* output, unsigned long frames)
{
    for (size_t ch = 0; ch < m_callbackOutput.size(); ++ch) {
        m_callbackPointers[ch] = m_callbackOutput[ch].data();
    }
    m_callback->process(nullptr, 0, m_callbackPointers.data(), m_numChannels, static_cast<int>(frames));
    for (unsigned long i = 0; i < frames; ++i) {
        for (int ch = 0; ch < m_numChannels; ++ch) {
            output[i * m_numChannels + ch] = m_callbackOutput[static_cast<size_t>(ch)][i];
        }
    }
}
