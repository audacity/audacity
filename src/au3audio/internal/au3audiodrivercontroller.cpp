/*
* Audacity: A Digital Audio Editor
*/

#include "au3audiodrivercontroller.h"

#include <algorithm>
#include <exception>
#include <limits>
#include <stdexcept>

#include "audio/audioconfigurationtypes.h"
#include "framework/global/containers.h"
#include "framework/global/defer.h"
#include "framework/global/log.h"
#include "framework/global/realfn.h"
#include "framework/global/settings.h"

#include "audio/iaudiostreamsuspender.h"
#include "context/iglobalcontext.h"

#include "au3wrap/au3types.h"
#include "au3wrap/internal/wxtypes_convert.h"

#include "au3-audio-devices/DeviceManager.h"
#include "au3-project-rate/ProjectRate.h"
#include "au3-project-rate/QualitySettings.h"

using namespace muse;
using namespace au::audio;
using namespace au::au3;
using namespace au::au3audio;

namespace {
const muse::Settings::Key RECORDING_SOURCE("au3audio", "AudioIO/RecordingSource");
const muse::Settings::Key RECORDING_SOURCE_INDEX("au3audio", "AudioIO/RecordingSourceIndex");

std::string preferredAudioHost(const std::vector<std::string>& hosts)
{
    if (hosts.empty()) {
        return {};
    }

#if defined(_WIN32)
    constexpr const char* preferred[] = { "Windows WASAPI", "ASIO", "Windows DirectSound", "MME" };
#elif defined(__APPLE__)
    constexpr const char* preferred[] = { "Core Audio" };
#elif defined(__linux__)
    constexpr const char* preferred[] = { "ALSA", "JACK", "OSS" };
#else
    constexpr const char* preferred[] = {};
#endif

    for (const auto candidate : preferred) {
        if (muse::contains(hosts, std::string(candidate))) {
            return candidate;
        }
    }
    return hosts.front();
}

bool restoreSafely(const AudioStreamRestorer& restoreStream) noexcept
{
    if (!restoreStream) {
        return true;
    }
    try {
        return restoreStream();
    } catch (...) {
        return false;
    }
}

bool changesRouting(const AudioConfigurationDelta& delta)
{
    return delta.contains(AudioConfigurationField::Api)
           || delta.contains(AudioConfigurationField::OutputDevice)
           || delta.contains(AudioConfigurationField::InputDevice);
}

std::string systemDefaultOutputDevice(const std::string& api)
{
    const auto& maps = DeviceManager::Instance()->GetOutputDeviceMaps();
    const int hostIndex = DeviceManager::Instance()->GetHostIndex(api);
    return MakeDeviceSourceString(DeviceManager::Instance()->GetDefaultOutputDevice(hostIndex), maps);
}

std::string systemDefaultInputDevice(const std::string& api)
{
    const auto& maps = DeviceManager::Instance()->GetInputDeviceMaps();
    const int hostIndex = DeviceManager::Instance()->GetHostIndex(api);
    return MakeDeviceSourceString(DeviceManager::Instance()->GetDefaultInputDevice(hostIndex), maps);
}

const DeviceSourceMap* findDevice(const std::vector<DeviceSourceMap>& maps,
                                  const std::string& api, const std::string& device)
{
    if (device.empty()) {
        return nullptr;
    }
    const auto it = std::find_if(maps.begin(), maps.end(), [&](const DeviceSourceMap& candidate) {
        return candidate.hostString == api && MakeDeviceSourceString(&candidate, maps) == device;
    });
    return it == maps.end() ? nullptr : &*it;
}

std::string effectiveOutputDevice(const std::string& api, const AudioDeviceSelection& selection)
{
    const auto& maps = DeviceManager::Instance()->GetOutputDeviceMaps();
    if (selection && findDevice(maps, api, selection.value())) {
        return selection.value();
    }
    return systemDefaultOutputDevice(api);
}

std::string effectiveInputDevice(const std::string& api, const AudioDeviceSelection& selection)
{
    const auto& maps = DeviceManager::Instance()->GetInputDeviceMaps();
    if (selection && findDevice(maps, api, selection.value())) {
        return selection.value();
    }
    return systemDefaultInputDevice(api);
}

}

Au3AudioDriverController::Au3AudioDriverController(std::shared_ptr<AudioConfiguration> configuration)
    : m_configuration{std::move(configuration)}
{
}

void Au3AudioDriverController::init()
{
    const auto availableApis = apis();
    m_configuration->setDeviceDefaults(preferredAudioHost(availableApis), DeviceManager::GetOptimalSupportedSampleRate());

    AudioConfigurationSnapshot value = m_configuration->fromSettings();
    AudioConfigurationDelta corrected;

    if (!availableApis.empty() && !muse::contains(availableApis, value.api)) {
        value.api = preferredAudioHost(availableApis);
        corrected.fields |= fieldMask(AudioConfigurationField::Api);
    }

    refreshInputDeviceSettings(value.api, value.inputDevice);
    const auto availableChannels = inputChannelsAvailable(value.api, value.inputDevice);
    value.inputChannels = availableChannels > 0 ? std::clamp(value.inputChannels, 1, availableChannels) : 0;
    m_configuration->write(value, corrected);

    systemAudioDevicesListener()->systemDevicesChanged().onNotify(this, [this]() {
        onSystemDevicesChanged();
    });

    if (audioEngine()) {
        audioEngine()->streamStopped().onNotify(this, [this]() {
            if (m_pendingSystemDevicesChange) {
                m_pendingSystemDevicesChange = false;
                onSystemDevicesChanged();
            }
        });
    }
}

void Au3AudioDriverController::onSystemDevicesChanged()
{
    if (audioEngine() && audioEngine()->isBusy()) {
        m_pendingSystemDevicesChange = true;
        return;
    }

    const auto before = m_configuration->snapshot();
    const std::string prevOutputDevice = effectiveOutputDevice(before.api, before.outputDevice);
    const std::string prevInputDevice = effectiveInputDevice(before.api, before.inputDevice);

    const auto result = rescan();
    if (!result.succeeded()) {
        LOGW() << "device rescan after a system change failed, status: " << static_cast<int>(result.status);
        m_pendingSystemDevicesChange = true;
        return;
    }

    const auto after = m_configuration->snapshot();
    const std::string outputDevice = effectiveOutputDevice(after.api, after.outputDevice);
    const std::string inputDevice = effectiveInputDevice(after.api, after.inputDevice);

    if (outputDevice != prevOutputDevice) {
        m_usedOutputDeviceChanged.send(outputDevice);
    }
    if (inputDevice != prevInputDevice) {
        m_usedInputDeviceChanged.send(inputDevice);
    }
}

std::vector<std::string> Au3AudioDriverController::apis() const
{
    std::vector<std::string> result;
    const auto appendHosts = [&result](const auto& devices) {
        for (const auto& device : devices) {
            const auto host = wxToStdString(device.hostString);
            if (!muse::contains(result, host)) {
                result.push_back(host);
            }
        }
    };
    appendHosts(DeviceManager::Instance()->GetInputDeviceMaps());
    appendHosts(DeviceManager::Instance()->GetOutputDeviceMaps());
    return result;
}

std::vector<std::string> Au3AudioDriverController::outputDevices() const
{
    return outputDevices(m_configuration->api());
}

std::vector<std::string> Au3AudioDriverController::outputDevices(const std::string& api) const
{
    const auto& maps = DeviceManager::Instance()->GetOutputDeviceMaps();
    std::vector<std::string> result;
    for (const auto& device : maps) {
        if (device.hostString == api) {
            result.push_back(MakeDeviceSourceString(&device, maps));
        }
    }
    return result;
}

std::string Au3AudioDriverController::systemDefaultOutputDevice(const std::string& api) const
{
    return ::systemDefaultOutputDevice(api);
}

std::vector<std::string> Au3AudioDriverController::inputDevices() const
{
    return inputDevices(m_configuration->api());
}

std::vector<std::string> Au3AudioDriverController::inputDevices(const std::string& api) const
{
    const auto& maps = DeviceManager::Instance()->GetInputDeviceMaps();
    std::vector<std::string> result;
    for (const auto& device : maps) {
        if (device.hostString == api) {
            result.push_back(MakeDeviceSourceString(&device, maps));
        }
    }
    return result;
}

std::string Au3AudioDriverController::systemDefaultInputDevice(const std::string& api) const
{
    return ::systemDefaultInputDevice(api);
}

int Au3AudioDriverController::inputChannelsAvailable() const
{
    return inputChannelsAvailable(m_configuration->api(), m_configuration->inputDevice());
}

int Au3AudioDriverController::inputChannelsAvailable(const std::string& api, const AudioDeviceSelection& inputDevice) const
{
    const auto& maps = DeviceManager::Instance()->GetInputDeviceMaps();
    const DeviceSourceMap* device = findDevice(maps, api, effectiveInputDevice(api, inputDevice));
    return device ? device->numChannels : 0;
}

std::vector<uint64_t> Au3AudioDriverController::sampleRates() const
{
    std::vector<uint64_t> rates;
    for (int i = 0; i < DeviceManager::NumStandardRates; ++i) {
        rates.push_back(DeviceManager::StandardRates[i]);
    }
    return rates;
}

std::vector<std::string> Au3AudioDriverController::sampleFormats() const
{
    std::vector<std::string> formats;
    for (const auto& format : QualitySettings::SampleFormatSetting.GetSymbols().GetMsgids()) {
        formats.push_back(format.translated().toStdString());
    }
    return formats;
}

std::optional<AudioConfigurationSnapshot> Au3AudioDriverController::normalizedConfiguration(
    const AudioConfigurationSnapshot& current, const AudioConfigurationChange& change) const
{
    AudioConfigurationSnapshot result = current;

    if (change.api) {
        if (!muse::contains(apis(), *change.api)) {
            return std::nullopt;
        }
        result.api = *change.api;
    }

    result.outputDevice = change.outputDevice.value_or(result.outputDevice);
    result.inputDevice = change.inputDevice.value_or(result.inputDevice);

    const int channels = inputChannelsAvailable(result.api, result.inputDevice);
    if (channels > 0) {
        result.inputChannels = std::clamp(change.inputChannels.value_or(result.inputChannels), 1, channels);
    } else {
        result.inputChannels = 0;
    }

    if (change.bufferLength) {
        result.bufferLength = muse::RealIsEqualOrMore(*change.bufferLength, 0.0)
                              ? *change.bufferLength : m_configuration->defaultBufferLength();
    }
    if (change.automaticLatencyCompensation) {
        result.automaticLatencyCompensation = *change.automaticLatencyCompensation;
    }
    if (change.latencyCompensation) {
        result.latencyCompensation = *change.latencyCompensation;
    }
    if (change.defaultSampleRate) {
        // Custom rates are valid, but the legacy setting is an int.
        if (*change.defaultSampleRate == 0
            || *change.defaultSampleRate > static_cast<uint64_t>(std::numeric_limits<int>::max())) {
            return std::nullopt;
        }
        result.defaultSampleRate = *change.defaultSampleRate;
    }
    if (change.defaultSampleFormat) {
        if (!muse::contains(sampleFormats(), *change.defaultSampleFormat)) {
            return std::nullopt;
        }
        result.defaultSampleFormat = *change.defaultSampleFormat;
    }
    if (change.asioUseDeviceSampleRate) {
        result.asioUseDeviceSampleRate = *change.asioUseDeviceSampleRate;
    }
    return result;
}

AudioConfigurationDelta Au3AudioDriverController::makeDelta(const AudioConfigurationSnapshot& before,
                                                            const AudioConfigurationSnapshot& after) const
{
    AudioConfigurationDelta delta;
    const auto add = [&delta](AudioConfigurationField field) { delta.fields |= fieldMask(field); };
    if (before.api != after.api) {
        add(AudioConfigurationField::Api);
    }
    if (before.outputDevice != after.outputDevice) {
        add(AudioConfigurationField::OutputDevice);
    }
    if (before.inputDevice != after.inputDevice) {
        add(AudioConfigurationField::InputDevice);
    }
    if (before.inputChannels != after.inputChannels) {
        add(AudioConfigurationField::InputChannels);
    }
    if (!muse::RealIsEqual(before.bufferLength, after.bufferLength)) {
        add(AudioConfigurationField::BufferLength);
    }
    if (before.automaticLatencyCompensation != after.automaticLatencyCompensation) {
        add(AudioConfigurationField::AutomaticLatencyCompensation);
    }
    if (!muse::RealIsEqual(before.latencyCompensation, after.latencyCompensation)) {
        add(AudioConfigurationField::LatencyCompensation);
    }
    if (before.defaultSampleRate != after.defaultSampleRate) {
        add(AudioConfigurationField::DefaultSampleRate);
    }
    if (before.defaultSampleFormat != after.defaultSampleFormat) {
        add(AudioConfigurationField::DefaultSampleFormat);
    }
    if (before.asioUseDeviceSampleRate != after.asioUseDeviceSampleRate) {
        add(AudioConfigurationField::AsioUseDeviceSampleRate);
    }
    return delta;
}

bool Au3AudioDriverController::streamNeedsSuspension(
    const AudioConfigurationDelta& delta, uint64_t defaultSampleRate,
    const muse::modularity::ContextPtr& requester,
    const std::optional<AudioStreamDescriptor>& stream) const
{
    if (!stream) {
        return false;
    }

    // Routing and the ASIO flag invalidate the process-wide PortAudio state, so
    // any stream must reopen. A buffer-length change would only take effect on
    // the next stream; reopening even another window's stream is a deliberate
    // policy so the new value is audible immediately.
    const bool routing = changesRouting(delta);
    const bool reopenAll = routing || delta.contains(AudioConfigurationField::BufferLength)
                           || delta.contains(AudioConfigurationField::AsioUseDeviceSampleRate);
    if (reopenAll) {
        return true;
    }

    // Requester-scoped changes must not interrupt another context's stream.
    if (contextForProject(stream->ownerProject) != requester) {
        return false;
    }

    const bool sampleRateChanged
        = delta.contains(AudioConfigurationField::DefaultSampleRate)
          && !muse::RealIsEqual(stream->sampleRate, static_cast<double>(defaultSampleRate));
    switch (stream->kind) {
    case AudioStreamKind::Playback:
        return false;
    case AudioStreamKind::Monitoring:
        return delta.contains(AudioConfigurationField::InputChannels)
               || sampleRateChanged;
    case AudioStreamKind::Recording:
        return delta.contains(AudioConfigurationField::InputChannels)
               || delta.contains(AudioConfigurationField::AutomaticLatencyCompensation)
               || delta.contains(AudioConfigurationField::LatencyCompensation)
               || sampleRateChanged;
    }
    return false;
}

muse::modularity::ContextPtr Au3AudioDriverController::contextForProject(const AudacityProject* project) const
{
    if (!project || !application()) {
        return {};
    }
    for (const auto& context : application()->contexts()) {
        const auto globalContext = muse::modularity::ioc(context)->resolve<au::context::IGlobalContext>("au3audio");
        const auto candidate = globalContext ? globalContext->currentProject() : nullptr;
        if (candidate && reinterpret_cast<AudacityProject*>(candidate->au3ProjectPtr()) == project) {
            return context;
        }
    }
    return {};
}

AudacityProject* Au3AudioDriverController::projectForContext(
    const muse::modularity::ContextPtr& context) const
{
    if (!context) {
        return nullptr;
    }
    const auto globalContext
        = muse::modularity::ioc(context)->resolve<au::context::IGlobalContext>(
              "au3audio");
    const auto project
        = globalContext ? globalContext->currentProject() : nullptr;
    return project ? reinterpret_cast<AudacityProject*>(project->au3ProjectPtr())
           : nullptr;
}

AudioStreamRestorer Au3AudioDriverController::suspend(const AudioStreamDescriptor& stream) const
{
    const auto ownerContext = contextForProject(stream.ownerProject);
    if (!ownerContext) {
        return {};
    }
    const auto suspender = muse::modularity::ioc(ownerContext)->resolve<IAudioStreamSuspender>("au3audio");
    return suspender ? suspender->suspendForAudioConfiguration(stream.kind) : nullptr;
}

AudioStreamRestorer Au3AudioDriverController::suspendOrForceStop(const AudioStreamDescriptor& stream) const
{
    if (auto restoreStream = suspend(stream)) {
        return restoreStream;
    }
    // No context resolves the stream's owner (e.g. its window is closing), so
    // no transport can suspend and later restore it. Force-stop the stream at
    // the engine level instead: an orphaned stream must not make the audio
    // settings unchangeable. There is no transport state to restore afterwards.
    if (!audioEngine()) {
        return {};
    }
    audioEngine()->stopTransport();
    if (audioEngine()->currentStream()) {
        return {};
    }
    return [] { return true; };
}

void Au3AudioDriverController::writeConfiguration(const AudioConfigurationSnapshot& value,
                                                  const AudioConfigurationDelta& delta,
                                                  const muse::modularity::ContextPtr& requester)
{
    m_configuration->write(value, delta);
    if (delta.contains(AudioConfigurationField::DefaultSampleRate)) {
        // Deliberate: beyond being the default for new projects, the new rate
        // retargets the requester's open project (and only that one — other
        // windows keep the rate they were opened with).
        if (auto project = projectForContext(requester)) {
            ::ProjectRate::Get(*project).SetRate(value.defaultSampleRate);
        }
    }
    if (delta.contains(AudioConfigurationField::InputDevice) || delta.contains(AudioConfigurationField::Api)) {
        refreshInputDeviceSettings(value.api, value.inputDevice);
    }
}

bool Au3AudioDriverController::rollbackAndRestore(const AudioConfigurationSnapshot& before,
                                                  const AudioConfigurationSnapshot& attempted,
                                                  const muse::modularity::ContextPtr& requester,
                                                  std::optional<double> requesterProjectRate,
                                                  bool refreshDeviceState,
                                                  bool writeStarted,
                                                  const AudioStreamRestorer& restoreStream) noexcept
{
    bool rollbackSucceeded = true;
    if (writeStarted) {
        try {
            writeConfiguration(before, makeDelta(attempted, before), {});
            if (refreshDeviceState && audioEngine()) {
                audioEngine()->handleDeviceChange();
            }
        } catch (...) {
            rollbackSucceeded = false;
        }
    }

    if (requesterProjectRate) {
        try {
            if (auto project = projectForContext(requester)) {
                ::ProjectRate::Get(*project).SetRate(*requesterProjectRate);
            }
        } catch (...) {
            rollbackSucceeded = false;
        }
    }

    if (!rollbackSucceeded) {
        // Do not resume after a partial rollback.
        return false;
    }
    return restoreSafely(restoreStream);
}

void Au3AudioDriverController::publish(const AudioConfigurationDelta& delta,
                                       bool deviceListChanged) noexcept
{
    // Notification failures cannot roll back committed configuration.
    if (!delta.empty()) {
        try {
            m_configuration->notifyChanged(delta);
        } catch (...) {
        }
    }
    if (deviceListChanged) {
        try {
            m_audioDeviceListChanged.notify();
        } catch (...) {
        }
    }
}

ApplyResult Au3AudioDriverController::apply(const muse::modularity::ContextPtr& requester,
                                            const AudioConfigurationChange& change)
{
    if (m_applying) {
        return { ApplyStatus::Busy };
    }

    const auto before = m_configuration->snapshot();
    const auto normalized = normalizedConfiguration(before, change);
    if (!normalized) {
        return { ApplyStatus::InvalidConfiguration };
    }
    const auto& after = *normalized;
    const auto delta = makeDelta(before, after);
    if (delta.empty()) {
        return { ApplyStatus::NoChange };
    }

    m_applying = true;
    DEFER {
        m_applying = false;
    };

    std::optional<AudioStreamDescriptor> stream;
    const bool deviceChange = changesRouting(delta);
    std::optional<double> requesterProjectRate;
    AudioStreamRestorer restoreStream;
    bool writeStarted = false;
    try {
        stream = audioEngine() ? audioEngine()->currentStream() : std::nullopt;
        if (delta.contains(AudioConfigurationField::DefaultSampleRate)) {
            if (const auto project = projectForContext(requester)) {
                requesterProjectRate = ::ProjectRate::Get(*project).GetRate();
            }
        }
        if (streamNeedsSuspension(delta, after.defaultSampleRate, requester, stream)) {
            restoreStream = suspendOrForceStop(*stream);
            if (!restoreStream) {
                return { ApplyStatus::OwnerUnavailable };
            }
        }

        writeStarted = true;
        writeConfiguration(after, delta, requester);
        if (deviceChange && audioEngine()) {
            audioEngine()->handleDeviceChange();
        }
    } catch (const std::exception& exception) {
        const bool restored = rollbackAndRestore(before, after, requester,
                                                 requesterProjectRate, deviceChange, writeStarted,
                                                 restoreStream);
        LOGE() << "Failed to apply audio configuration: " << exception.what();
        return { ApplyStatus::InternalError, !restored };
    } catch (...) {
        const bool restored = rollbackAndRestore(before, after, requester, requesterProjectRate,
                                                 deviceChange, writeStarted,
                                                 restoreStream);
        LOGE() << "Failed to apply audio configuration";
        return { ApplyStatus::InternalError, !restored };
    }

    const bool restored = restoreSafely(restoreStream);
    publish(delta);
    return { ApplyStatus::Applied, !restored };
}

ApplyResult Au3AudioDriverController::rescan()
{
    if (m_applying) {
        return { ApplyStatus::Busy };
    }

    m_applying = true;
    DEFER {
        m_applying = false;
    };

    std::optional<AudioStreamDescriptor> stream;
    AudioStreamRestorer restoreStream;
    const auto before = m_configuration->snapshot();
    auto attempted = before;
    bool writeStarted = false;
    try {
        stream = audioEngine() ? audioEngine()->currentStream() : std::nullopt;
        if (stream) {
            restoreStream = suspendOrForceStop(*stream);
            if (!restoreStream) {
                return { ApplyStatus::OwnerUnavailable };
            }
        }

        DeviceManager::Instance()->Rescan();

        AudioConfigurationChange availableConfiguration;
        const auto availableApis = apis();
        if (!muse::contains(availableApis, before.api)) {
            availableConfiguration.api = preferredAudioHost(availableApis);
        }
        const auto normalized = normalizedConfiguration(before, availableConfiguration);
        if (!normalized) {
            const bool restored = restoreSafely(restoreStream);
            publish(AudioConfigurationDelta {}, true);
            return { ApplyStatus::NoUsableAudioApi, !restored };
        }
        attempted = *normalized;
        const auto delta = makeDelta(before, *normalized);
        writeStarted = true;
        writeConfiguration(*normalized, delta, {});
        if (audioEngine()) {
            // Rescan restarts PortAudio even if the selected names are unchanged.
            audioEngine()->handleDeviceChange();
        }
        const bool restored = restoreSafely(restoreStream);
        publish(delta, true);
        return { ApplyStatus::Applied, !restored };
    } catch (const std::exception& exception) {
        const bool restored = rollbackAndRestore(before, attempted, {}, {}, true,
                                                 writeStarted, restoreStream);
        LOGE() << "Failed to rescan audio devices: " << exception.what();
        return { ApplyStatus::InternalError, !restored };
    } catch (...) {
        const bool restored = rollbackAndRestore(before, attempted, {}, {}, true,
                                                 writeStarted, restoreStream);
        LOGE() << "Failed to rescan audio devices";
        return { ApplyStatus::InternalError, !restored };
    }
}

ApplyResult Au3AudioDriverController::reload(const muse::modularity::ContextPtr& requester)
{
    const auto fromSettings = m_configuration->fromSettings();
    AudioConfigurationChange change;
    change.api = fromSettings.api;
    change.outputDevice = fromSettings.outputDevice;
    change.inputDevice = fromSettings.inputDevice;
    change.inputChannels = fromSettings.inputChannels;
    change.bufferLength = fromSettings.bufferLength;
    change.automaticLatencyCompensation = fromSettings.automaticLatencyCompensation;
    change.latencyCompensation = fromSettings.latencyCompensation;
    change.defaultSampleRate = fromSettings.defaultSampleRate;
    change.defaultSampleFormat = fromSettings.defaultSampleFormat;
    change.asioUseDeviceSampleRate = fromSettings.asioUseDeviceSampleRate;
    const auto result = apply(requester, change);
    if (!result.succeeded() && result.status != ApplyStatus::Busy) {
        // Restore persisted settings when the live configuration rejects them.
        try {
            const auto current = m_configuration->snapshot();
            writeConfiguration(current, makeDelta(m_configuration->fromSettings(), current), {});
        } catch (...) {
        }
    }
    return result;
}

ApplyResult Au3AudioDriverController::openAsioDriverSettings(const AudioRoutingChange& routing)
{
    if (m_applying) {
        return { ApplyStatus::Busy };
    }
    AudioConfigurationChange change;
    change.api = routing.api;
    change.outputDevice = routing.outputDevice;
    change.inputDevice = routing.inputDevice;
    const auto before = m_configuration->snapshot();
    const auto normalized = normalizedConfiguration(before, change);
    if (!normalized) {
        return { ApplyStatus::InvalidRouting };
    }
    const auto& after = *normalized;
    const auto routingDelta = makeDelta(before, after);

    int paIndex = DeviceManager::Instance()->GetOutputDevicePaIndex(after.api, effectiveOutputDevice(after.api, after.outputDevice));
    if (paIndex < 0) {
        paIndex = DeviceManager::Instance()->GetInputDevicePaIndex(after.api, effectiveInputDevice(after.api, after.inputDevice));
    }
    if (paIndex < 0) {
        return { ApplyStatus::NoAsioDevice };
    }

    m_applying = true;
    DEFER {
        m_applying = false;
    };

    std::optional<AudioStreamDescriptor> stream;
    AudioStreamRestorer restoreStream;
    bool writeStarted = false;
    auto attempted = after;
    AudioConfigurationDelta totalDelta = routingDelta;
    bool deviceStateChanged = changesRouting(routingDelta);
    try {
        stream = audioEngine() ? audioEngine()->currentStream() : std::nullopt;
        // The ASIO panel requires a closed driver even without a routing change.
        if (stream) {
            restoreStream = suspendOrForceStop(*stream);
            if (!restoreStream) {
                return { ApplyStatus::OwnerUnavailable };
            }
        }

        writeStarted = true;
        writeConfiguration(after, routingDelta, {});
        if (!routingDelta.empty() && audioEngine()) {
            audioEngine()->handleDeviceChange();
        }

        DeviceManager::ShowAsioControlPanel(paIndex);
        refreshInputDeviceSettings(after.api, after.inputDevice);

        const auto afterPanel = normalizedConfiguration(after, {});
        if (!afterPanel) {
            throw std::runtime_error(
                      "The ASIO control panel left no usable audio configuration");
        }
        attempted = *afterPanel;
        const auto capabilityDelta = makeDelta(after, attempted);
        if (!capabilityDelta.empty()) {
            const bool capabilityRoutingChanged = changesRouting(capabilityDelta);
            deviceStateChanged = deviceStateChanged || capabilityRoutingChanged;
            writeConfiguration(attempted, capabilityDelta, {});
            if (capabilityRoutingChanged && audioEngine()) {
                audioEngine()->handleDeviceChange();
            }
        }
        totalDelta = makeDelta(before, attempted);
    } catch (const std::exception& exception) {
        const bool restored = rollbackAndRestore(before, attempted, {}, {},
                                                 deviceStateChanged, writeStarted, restoreStream);
        LOGE() << "Failed to open ASIO settings: " << exception.what();
        return { ApplyStatus::InternalError, !restored };
    } catch (...) {
        const bool restored = rollbackAndRestore(before, attempted, {}, {},
                                                 deviceStateChanged, writeStarted, restoreStream);
        LOGE() << "Failed to open ASIO settings";
        return { ApplyStatus::InternalError, !restored };
    }

    const bool restored = restoreSafely(restoreStream);
    publish(totalDelta, true);
    return { ApplyStatus::Applied, !restored };
}

muse::async::Notification Au3AudioDriverController::audioDeviceListChanged() const
{
    return m_audioDeviceListChanged;
}

muse::async::Channel<std::string> Au3AudioDriverController::usedOutputDeviceChanged() const
{
    return m_usedOutputDeviceChanged;
}

muse::async::Channel<std::string> Au3AudioDriverController::usedInputDeviceChanged() const
{
    return m_usedInputDeviceChanged;
}

void Au3AudioDriverController::refreshInputDeviceSettings(const std::string& api,
                                                          const AudioDeviceSelection& inputDevice)
{
    const auto& maps = DeviceManager::Instance()->GetInputDeviceMaps();
    const DeviceSourceMap* device = findDevice(maps, api, effectiveInputDevice(api, inputDevice));
    if (!device) {
        return;
    }

    DeviceManager::Instance()->UpdateAsioDeviceCaps(device->deviceIndex);
    settings()->setLocalValue(RECORDING_SOURCE_INDEX, muse::Val(device->sourceIndex));
    settings()->setLocalValue(RECORDING_SOURCE,
                              muse::Val(device->totalSources >= 1 ? wxToStdString(device->sourceString) : std::string()));
}
