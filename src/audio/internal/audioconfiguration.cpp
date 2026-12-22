/*
 * Audacity: A Digital Audio Editor
 */
#include "audioconfiguration.h"

#include "framework/global/settings.h"

#include "au3-project-rate/QualitySettings.h"

using namespace muse;
using namespace au::audio;

namespace {
const Settings::Key AUDIO_HOST("au3audio", "AudioIO/Host");
const Settings::Key PLAYBACK_DEVICE("au3audio", "AudioIO/PlaybackDevice");
const Settings::Key RECORDING_DEVICE("au3audio", "AudioIO/RecordingDevice");
const Settings::Key INPUT_CHANNELS("au3audio", "AudioIO/RecordChannels");
const Settings::Key AUTOMATIC_LATENCY_COMPENSATION("au3audio", "AudioIO/AutomaticLatencyCompensation");
const Settings::Key LATENCY_DURATION("au3audio", "AudioIO/LatencyDuration");
const Settings::Key SOFTWARE_BUFFER_LENGTH("au3audio", "AudioIO/SoftwareBufferLength");
const Settings::Key LATENCY_COMPENSATION("au3audio", "AudioIO/LatencyCompensation");
const Settings::Key DEFAULT_PROJECT_SAMPLE_RATE("au3audio", "SamplingRate/DefaultProjectSampleRate");
const Settings::Key DEFAULT_PROJECT_SAMPLE_FORMAT("au3audio", "SamplingRate/DefaultProjectSampleFormatChoice");
const Settings::Key ASIO_USE_DEVICE_SAMPLE_RATE("au3audio", "AudioIO/ASIO/UseDeviceSampleRate");

std::string displaySampleFormat(const std::string& internal)
{
    for (const auto& symbol : QualitySettings::SampleFormatSetting.GetSymbols()) {
        if (internal == symbol.Internal()) {
            return symbol.Msgid().translated().toStdString();
        }
    }
    return {};
}

std::string internalSampleFormat(const std::string& display)
{
    for (const auto& symbol : QualitySettings::SampleFormatSetting.GetSymbols()) {
        if (display == symbol.Msgid().translated().toStdString()) {
            return symbol.Internal().ToStdString();
        }
    }
    return {};
}

AudioDeviceSelection selectionFromSetting(const std::string& value)
{
    if (value.empty()) {
        return std::nullopt;
    }
    return value;
}
}

void AudioConfiguration::init()
{
    settings()->setDefaultValue(PLAYBACK_DEVICE, Val(std::string()));
    settings()->setDefaultValue(RECORDING_DEVICE, Val(std::string()));
    settings()->setDefaultValue(INPUT_CHANNELS, Val(1));
    settings()->setDefaultValue(LATENCY_DURATION, Val(100.0));
    settings()->setDefaultValue(SOFTWARE_BUFFER_LENGTH, Val(50.0));
    settings()->setDefaultValue(AUTOMATIC_LATENCY_COMPENSATION, Val(false));
    settings()->setDefaultValue(LATENCY_COMPENSATION, Val(-130.0));
    settings()->setDefaultValue(ASIO_USE_DEVICE_SAMPLE_RATE, Val(true));
    settings()->setDefaultValue(DEFAULT_PROJECT_SAMPLE_FORMAT,
                                Val(QualitySettings::SampleFormatSetting.Default().Internal().ToStdString()));
    m_values = fromSettings();
}

void AudioConfiguration::setDeviceDefaults(const std::string& api, uint64_t optimalSampleRate)
{
    settings()->setDefaultValue(AUDIO_HOST, Val(api));
    m_optimalSampleRate = optimalSampleRate;
}

AudioConfigurationSnapshot AudioConfiguration::snapshot() const
{
    return m_values;
}

AudioConfigurationSnapshot AudioConfiguration::fromSettings() const
{
    AudioConfigurationSnapshot result;
    result.api = settings()->value(AUDIO_HOST).toString();
    result.outputDevice = selectionFromSetting(settings()->value(PLAYBACK_DEVICE).toString());
    result.inputDevice = selectionFromSetting(settings()->value(RECORDING_DEVICE).toString());
    result.inputChannels = settings()->value(INPUT_CHANNELS).toInt();
    result.bufferLength = settings()->value(LATENCY_DURATION).toDouble();
    result.softwareBufferLength = settings()->value(SOFTWARE_BUFFER_LENGTH).toDouble();
    result.automaticLatencyCompensation = settings()->value(AUTOMATIC_LATENCY_COMPENSATION).toBool();
    result.latencyCompensation = settings()->value(LATENCY_COMPENSATION).toDouble();
    const int defaultSampleRate = settings()->value(DEFAULT_PROJECT_SAMPLE_RATE).toInt();
    result.defaultSampleRate = defaultSampleRate > 0 ? defaultSampleRate : m_optimalSampleRate;
    result.defaultSampleFormat = displaySampleFormat(settings()->value(DEFAULT_PROJECT_SAMPLE_FORMAT).toString());
    result.asioUseDeviceSampleRate = settings()->value(ASIO_USE_DEVICE_SAMPLE_RATE).toBool();
    return result;
}

double AudioConfiguration::defaultBufferLength() const
{
    return settings()->defaultValue(LATENCY_DURATION).toDouble();
}

double AudioConfiguration::defaultSoftwareBufferLength() const
{
    return settings()->defaultValue(SOFTWARE_BUFFER_LENGTH).toDouble();
}

void AudioConfiguration::write(const AudioConfigurationSnapshot& value, const AudioConfigurationDelta& delta)
{
    if (delta.contains(AudioConfigurationField::Api)) {
        settings()->setLocalValue(AUDIO_HOST, Val(value.api));
    }
    if (delta.contains(AudioConfigurationField::OutputDevice)) {
        settings()->setLocalValue(PLAYBACK_DEVICE, Val(value.outputDevice.value_or(std::string())));
    }
    if (delta.contains(AudioConfigurationField::InputDevice)) {
        settings()->setLocalValue(RECORDING_DEVICE, Val(value.inputDevice.value_or(std::string())));
    }
    if (delta.contains(AudioConfigurationField::InputChannels)) {
        settings()->setLocalValue(INPUT_CHANNELS, Val(value.inputChannels));
    }
    if (delta.contains(AudioConfigurationField::BufferLength)) {
        settings()->setLocalValue(LATENCY_DURATION, Val(value.bufferLength));
    }
    if (delta.contains(AudioConfigurationField::SoftwareBufferLength)) {
        settings()->setLocalValue(SOFTWARE_BUFFER_LENGTH, Val(value.softwareBufferLength));
    }
    if (delta.contains(AudioConfigurationField::AutomaticLatencyCompensation)) {
        settings()->setLocalValue(AUTOMATIC_LATENCY_COMPENSATION, Val(value.automaticLatencyCompensation));
    }
    if (delta.contains(AudioConfigurationField::LatencyCompensation)) {
        settings()->setLocalValue(LATENCY_COMPENSATION, Val(value.latencyCompensation));
    }
    if (delta.contains(AudioConfigurationField::AsioUseDeviceSampleRate)) {
        settings()->setLocalValue(ASIO_USE_DEVICE_SAMPLE_RATE, Val(value.asioUseDeviceSampleRate));
    }
    if (delta.contains(AudioConfigurationField::DefaultSampleFormat)) {
        const auto internal = internalSampleFormat(value.defaultSampleFormat);
        settings()->setLocalValue(DEFAULT_PROJECT_SAMPLE_FORMAT, Val(internal));
        QualitySettings::SampleFormatSetting.Write(wxString(internal));
    }
    if (delta.contains(AudioConfigurationField::DefaultSampleRate)) {
        settings()->setLocalValue(DEFAULT_PROJECT_SAMPLE_RATE, Val(static_cast<int>(value.defaultSampleRate)));
    }
    m_values = value;
}

void AudioConfiguration::notifyChanged(const AudioConfigurationDelta& delta)
{
    m_configurationChanged.send(delta);
}

std::string AudioConfiguration::api() const
{
    return m_values.api;
}

AudioDeviceSelection AudioConfiguration::outputDevice() const
{
    return m_values.outputDevice;
}

AudioDeviceSelection AudioConfiguration::inputDevice() const
{
    return m_values.inputDevice;
}

int AudioConfiguration::inputChannels() const
{
    return m_values.inputChannels;
}

double AudioConfiguration::bufferLength() const
{
    return m_values.bufferLength;
}

double AudioConfiguration::softwareBufferLength() const
{
    return m_values.softwareBufferLength;
}

bool AudioConfiguration::automaticLatencyCompensation() const
{
    return m_values.automaticLatencyCompensation;
}

double AudioConfiguration::latencyCompensation() const
{
    return m_values.latencyCompensation;
}

uint64_t AudioConfiguration::defaultSampleRate() const
{
    return m_values.defaultSampleRate;
}

std::string AudioConfiguration::defaultSampleFormat() const
{
    return m_values.defaultSampleFormat;
}

bool AudioConfiguration::asioUseDeviceSampleRate() const
{
    return m_values.asioUseDeviceSampleRate;
}

muse::async::Channel<AudioConfigurationDelta> AudioConfiguration::configurationChanged() const
{
    return m_configurationChanged;
}
