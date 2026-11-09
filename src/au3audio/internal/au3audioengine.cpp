#include "au3audioengine.h"

#include <cassert>
#include <cmath>

#include "framework/global/log.h"
#include "framework/global/realfn.h"

#include "au3-audio-io/AudioIO.h"
#include "au3-audio-io/ProjectAudioIO.h"
#include "au3-time-frequency-selection/ViewInfo.h"

#include "au3wrap/au3types.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/internal/wxtypes_convert.h"

#include "au3audiometer.h"
#include "defaultplaybackpolicy.h"
#include "au3wrap/au3audioiolistener.h"

using namespace au::au3audio;

std::shared_ptr<au::au3::Au3AudioIOListener> s_audioIOListener;

namespace {
/**
 * @brief That of the engine, for the callback of the device to find.
 */
VarispeedDevice* s_varispeedDevice = nullptr;

/**
 * @brief That of the engine too.
 */
HeardFrames* s_heardFrames = nullptr;

/**
 * @brief AudioIO doesn't get the callbacks of the device, but those of a device whose clock may run faster.
 */
int varispeedDeviceCallback(const void* input, void* output, unsigned long numFrames,
                            const PaStreamCallbackTimeInfo* timeInfo, PaStreamCallbackFlags statusFlags, void* userData)
{
    assert(s_varispeedDevice && s_heardFrames);

    struct Context {
        const PaStreamCallbackTimeInfo* timeInfo;
        PaStreamCallbackFlags statusFlags;
        void* userData;
    } context { timeInfo, statusFlags, userData };

    VarispeedDevice::EngineCallback engine = [](void* p, const void* input, float* output, unsigned long numFrames) -> int {
        const auto& context = *static_cast<Context*>(p);
        return AudioIO::Get()->AudioCallback(static_cast<constSamplePtr>(input), output, numFrames, context.timeInfo, context.statusFlags,
                                             context.userData);
    };

    // AudioIO counts what it really gave, which may be less than it was asked for
    auto& audioIO = *AudioIO::Get();
    const long long numFramesBefore = audioIO.NumFramesThroughCallback();
    const int result = s_varispeedDevice->Process(input, static_cast<float*>(output), numFrames, std::move(engine), &context);
    const long long numFramesFromEngine = audioIO.NumFramesThroughCallback() - numFramesBefore;
    const auto whenTheyStartPlaying = std::chrono::steady_clock::now()
                                      + std::chrono::milliseconds(audioIO.GetHardwarePlaybackLatencyMs());
    s_heardFrames->report(numFramesFromEngine, s_varispeedDevice->NumEngineFramesHeld(), numFrames, whenTheyStartPlaying);
    return result;
}
}

static ProjectAudioIO::DefaultOptions::Scope s_defaultOptionsScope { &Au3AudioEngine::defaultTransportOptions };

AudioIOStartTransportOptions Au3AudioEngine::defaultTransportOptions(AudacityProject& project, const bool newDefault)
{
    auto options = ProjectAudioIO::DefaultOptionsFactory(project, newDefault);
    options.listener = s_audioIOListener;

    const auto& playRegion = ViewInfo::Get(project).playRegion;
    const bool loopEnabled = playRegion.Active();
    options.loopEnabled = loopEnabled;

    if (newDefault) {
        const double playableEndTime = au::au3::DomAccessor::playableEndTime(project);
        const double loopEndTime = playRegion.GetEnd();
        options.policyFactory = [&project, playableEndTime, loopEndTime](
            const AudioIOStartTransportOptions& options) -> std::unique_ptr<PlaybackPolicy>
        {
            return std::make_unique<DefaultPlaybackPolicy>(project, playableEndTime, loopEndTime,
                                                           options.loopEnabled);
        };

        double startTime = playRegion.GetStart();
        options.pStartTime.emplace(muse::RealIsEqualOrMore(startTime, 0.0) ? startTime : 0.0);
    }

    return options;
}

void Au3AudioEngine::init()
{
    s_audioIOListener = std::make_shared<au::au3::Au3AudioIOListener>();
    AudioIO::Init();
    s_varispeedDevice = &m_varispeedDevice;
    s_heardFrames = &m_heardFrames;

    m_streamStatusSubscription = AudioIO::Get()->Subscribe([this](const AudioIOEvent& event) {
        if (!event.on && event.type != AudioIOEvent::PAUSE) {
            m_streamStopped.notify();
        }
    });
}

void Au3AudioEngine::deinit()
{
    m_streamStatusSubscription.Reset();
    AudioIO::Deinit();
    s_varispeedDevice = nullptr;
    s_heardFrames = nullptr;
}

void Au3AudioEngine::setUpVarispeedDevice(AudioIOStartTransportOptions& options, bool streamOnlyPlays)
{
    options.onStreamOpening = [this, streamOnlyPlays](const double sampleRate, const unsigned numPlaybackChannels, unsigned) {
        if (numPlaybackChannels > 0) {
            m_speedChanger->Prepare(sampleRate, numPlaybackChannels);
        } else {
            m_speedChanger->Release();
        }
        m_varispeedDevice.Prepare(sampleRate, numPlaybackChannels);
        m_heardFrames.reset(sampleRate);
    };
    options.deviceCallback = &varispeedDeviceCallback;
    // A stream that records plays at speed 1
    if (streamOnlyPlays) {
        options.maxDeviceClockRatio = VarispeedDevice::MaxSpeed;
        // The speed that was set, not the clock ratio, which only follows at the next callback: the engine is to
        // have enough ready by then
        options.deviceClockRatio = [this] { return m_varispeedDevice.Speed(); };
    }
}

bool Au3AudioEngine::isBusy() const
{
    return AudioIO::Get()->IsBusy();
}

bool Au3AudioEngine::isCapturing() const
{
    return AudioIO::Get()->IsCapturing();
}

bool Au3AudioEngine::isStreamActive(AudacityProject& project) const
{
    const int token = ProjectAudioIO::Get(project).GetAudioIOToken();
    return AudioIO::Get()->IsStreamActive(token);
}

double Au3AudioEngine::transportTime() const
{
    return AudioIO::Get()->GetTransportTime();
}

bool Au3AudioEngine::isSeekPending() const
{
    return AudioIO::Get()->IsSeekPending();
}

bool Au3AudioEngine::transportUsesDefaultPolicy() const
{
    return m_transportUsesDefaultPolicy;
}

bool Au3AudioEngine::isMonitoring() const
{
    return AudioIO::Get()->IsMonitoring();
}

std::optional<au::audio::AudioStreamDescriptor> Au3AudioEngine::currentStream() const
{
    const auto audioIO = AudioIO::Get();
    if (!audioIO->IsBusy() && !audioIO->IsStreamActive() && !audioIO->IsMonitoring()) {
        return std::nullopt;
    }

    const auto owner = audioIO->GetOwningProject();

    au::audio::AudioStreamKind kind = au::audio::AudioStreamKind::Playback;
    if (audioIO->IsMonitoring()) {
        kind = au::audio::AudioStreamKind::Monitoring;
    } else if (audioIO->GetNumCaptureChannels() > 0) {
        // Recording lead-in has capture channels before IsCapturing() becomes true.
        kind = au::audio::AudioStreamKind::Recording;
    }

    return au::audio::AudioStreamDescriptor {
        kind,
        owner.get(),
        audioIO->GetPlaybackSampleRate(),
    };
}

int Au3AudioEngine::startTransport(const TransportSequences& sequences, const double startTime, const double endTime,
                                   const double mixerEndTime,
                                   AudacityProject& project, const StartTransportOptions& options)
{
    AudioIOStartTransportOptions au3Options = ProjectAudioIO::GetDefaultOptions(project, options.isDefaultPolicy);
    au3Options.inputMonitoring = recordConfiguration()->isInputMonitoringOn();
    au3Options.soundActivatedRecording = options.soundActivatedRecording;
    au3Options.soundActivationLevelDb = options.soundActivationLevelDb;
    au3Options.rate = options.sampleRate;
    au3Options.leadInTime = options.leadInTime;
    if (options.crossfadeData) {
        au3Options.pCrossfadeData = options.crossfadeData;
    }
    if (options.streamStartTime.has_value()) {
        au3Options.pStartTime = *options.streamStartTime;
    }

    setUpVarispeedDevice(au3Options, sequences.captureSequences.empty() /*streamOnlyPlays=*/);

    auto& audioIO = *AudioIO::Get();
    const int token = audioIO.StartTransport(sequences, startTime, endTime, mixerEndTime, au3Options);
    if (token > 0) {
        m_transportUsesDefaultPolicy = options.isDefaultPolicy;
        ProjectAudioIO::Get(project).SetAudioIOToken(token);
        LOGI() << "PortAudio latency report (ms): outputLatency=" << audioIO.GetHardwarePlaybackLatencyMs() <<
            ", inputLatency=" << audioIO.GetHardwareCaptureLatencyMs();
        updateDeviceLatency();
    }
    return token;
}

void Au3AudioEngine::stopTransport()
{
    m_transportUsesDefaultPolicy = false;
    AudioIO::Get()->StopTransport();
    AudioIO::Get()->StopMonitoring();
    AudioIO::Get()->WaitWhileBusy();
}

std::shared_ptr<RealtimeEffectState> Au3AudioEngine::addRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                                            const std::string& effectId)
{
    return AudioIO::Get()->AddState(project, group, au::au3::wxFromStdString(effectId));
}

void Au3AudioEngine::removeRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                               const std::shared_ptr<RealtimeEffectState>& state)
{
    AudioIO::Get()->RemoveState(project, group, state);
}

std::shared_ptr<RealtimeEffectState> Au3AudioEngine::replaceRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                                                size_t effectListIndex, const std::string& newEffectId)
{
    return AudioIO::Get()->ReplaceState(project, group, effectListIndex, au::au3::wxFromStdString(newEffectId));
}

void Au3AudioEngine::pauseTransport(const bool pause)
{
    AudioIO::Get()->SetPaused(pause);
}

void Au3AudioEngine::seek(double time)
{
    AudioIO::Get()->SeekTo(time);
}

void Au3AudioEngine::setPlaybackMeter(AudacityProject& project, const audio::IAudioMeterPtr& meter)
{
    ProjectAudioIO::Get(project).SetPlaybackMeter(meter ? std::make_shared<Au3AudioMeter>(meter) : nullptr);
}

void Au3AudioEngine::setCaptureMeter(AudacityProject& project, const audio::IAudioMeterPtr& meter)
{
    ProjectAudioIO::Get(project).SetCaptureMeter(meter ? std::make_shared<Au3AudioMeter>(meter) : nullptr);
}

void Au3AudioEngine::stopMeters(AudacityProject& project)
{
    const auto& projectAudioIO = ProjectAudioIO::Get(project);
    if (const auto& playbackMeter = projectAudioIO.GetPlaybackMeter()) {
        playbackMeter->stop();
    }
    if (const auto& captureMeter = projectAudioIO.GetCaptureMeter()) {
        captureMeter->stop();
    }
}

void Au3AudioEngine::startMonitoring(AudacityProject& project)
{
    AudioIOStartTransportOptions options = ProjectAudioIO::GetDefaultOptions(project);
    options.inputMonitoring = recordConfiguration()->isInputMonitoringOn();
    setUpVarispeedDevice(options, false /*streamOnlyPlays=*/);
    AudioIO::Get()->StartMonitoring(options);
    if (AudioIO::Get()->IsMonitoring()) {
        updateDeviceLatency();
    }
}

void Au3AudioEngine::updateDeviceLatency()
{
    const auto& audioIO = *AudioIO::Get();
    audio::DeviceLatency latency;
    if (audioIO.GetNumCaptureChannels() > 0) {
        latency.input = audioIO.GetHardwareCaptureLatencyMs() / 1000.0;
    }
    if (audioIO.GetNumPlaybackChannels() > 0) {
        latency.output = audioIO.GetHardwarePlaybackLatencyMs() / 1000.0;
    }
    if (latency != m_deviceLatency) {
        m_deviceLatency = latency;
        m_deviceLatencyChanged.notify();
    }
}

void Au3AudioEngine::stopMonitoring()
{
    AudioIO::Get()->StopMonitoring();
}

void Au3AudioEngine::setMonitoredTracks(const std::vector<au::audio::MonitoredTrack>& tracks)
{
    std::vector<AudioIO::MonitoredTrack> monitoredTracks;
    monitoredTracks.reserve(tracks.size());
    for (const auto& [trackId, channels] : tracks) {
        monitoredTracks.push_back({ .trackId = trackId, .channels = channels });
    }
    AudioIO::Get()->SetMonitoredTracks(monitoredTracks);
}

void Au3AudioEngine::setInputVolume(const float newInputVolume)
{
    int inputSource;
    float inputVolume;
    float playbackVolume;
    AudioIO::Get()->GetMixer(&inputSource, &inputVolume, &playbackVolume);
    AudioIO::Get()->SetMixer(inputSource, newInputVolume, playbackVolume);
}

float Au3AudioEngine::getInputVolume() const
{
    int inputSource;
    float inputVolume;
    float playbackVolume;
    AudioIO::Get()->GetMixer(&inputSource, &inputVolume, &playbackVolume);
    return inputVolume;
}

void Au3AudioEngine::setPlaybackVolume(const float newPlaybackVolume)
{
    int inputSource;
    float inputVolume;
    float playbackVolume;
    AudioIO::Get()->GetMixer(&inputSource, &inputVolume, &playbackVolume);
    AudioIO::Get()->SetMixer(inputSource, inputVolume, newPlaybackVolume);
}

void Au3AudioEngine::setPlaybackSpeed(const double speed)
{
    m_varispeedDevice.SetSpeed(speed);
}

void Au3AudioEngine::setPlaybackPreservePitch(const bool preserve)
{
    m_speedChanger->SetPreservePitch(preserve);
}

float Au3AudioEngine::getPlaybackVolume() const
{
    int inputSource;
    float inputVolume;
    float playbackVolume;
    AudioIO::Get()->GetMixer(&inputSource, &inputVolume, &playbackVolume);
    return playbackVolume;
}

bool Au3AudioEngine::canStopTransport(AudacityProject& project) const
{
    return !AudioIO::Get()->IsStreamActive()
           || AudioIO::Get()->IsMonitoring()
           || AudioIO::Get()->GetOwningProject().get() == &project;
}

void Au3AudioEngine::handleDeviceChange()
{
    AudioIO::Get()->HandleDeviceChange();
}

muse::String Au3AudioEngine::lastErrorString() const
{
    return au::au3::wxToString(AudioIO::Get()->LastPaErrorString());
}

std::vector<std::pair<double, double> > Au3AudioEngine::lostCaptureIntervals() const
{
    return AudioIO::Get()->LostCaptureIntervals();
}

double Au3AudioEngine::getPlaybackSampleRate() const
{
    // AudioIO plays at speed 1 to a device whose clock runs faster: only here does it show
    return AudioIO::Get()->GetPlaybackSampleRate() * m_varispeedDevice.ClockRatio();
}

void Au3AudioEngine::updateTimePosition(const unsigned long newlyConsumedSamples)
{
    AudioIO::Get()->UpdateTimePosition(newlyConsumedSamples);
}

std::optional<au::audio::AudioCallbackInfo> Au3AudioEngine::consumeNextCallbackInfo()
{
    return m_heardFrames.next();
}

muse::async::Notification Au3AudioEngine::recordingUpdateRequested() const
{
    return s_audioIOListener->recordingUpdateRequested();
}

muse::async::Notification Au3AudioEngine::recordingNewBlocks() const
{
    return s_audioIOListener->recordingNewBlocks();
}

muse::async::Notification Au3AudioEngine::recordingCommitRequested() const
{
    return s_audioIOListener->recordingCommitRequested();
}

muse::async::Notification Au3AudioEngine::recordingFinished() const
{
    return s_audioIOListener->recordingFinished();
}

muse::async::Notification Au3AudioEngine::streamStopped() const
{
    return m_streamStopped;
}

std::optional<au::audio::DeviceLatency> Au3AudioEngine::deviceLatency() const
{
    return m_deviceLatency;
}

muse::async::Notification Au3AudioEngine::deviceLatencyChanged() const
{
    return m_deviceLatencyChanged;
}
