/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "framework/global/modularity/ioc.h"

#include "audio/iaudioengine.h"
#include "heardframes.h"
#include "record/irecordconfiguration.h"

#include "au3-audio-devices/VarispeedDevice.h"
#include "au3-time-and-pitch/SpeedChangers/SpeedChangerSwitch.h"
#include "au3-utility/Observer.h"

#include <memory>

struct AudioIOStartTransportOptions;

namespace au::au3audio {
class Au3AudioMeter;

class Au3AudioEngine final : public au::audio::IAudioEngine
{
public:
    //! NOTE: initAudioIO() must have been called
    Au3AudioEngine();
    ~Au3AudioEngine() override;

    muse::GlobalInject<au::record::IRecordConfiguration> recordConfiguration;

    static void initAudioIO();
    static void deinitAudioIO();

    //! The AudioIO transport options of a project (the ProjectAudioIO::DefaultOptions hook).
    static AudioIOStartTransportOptions defaultTransportOptions(AudacityProject& project, bool newDefault);

    bool isBusy() const override;
    bool isCapturing() const override;
    bool isStreamActive(AudacityProject& project) const override;
    double transportTime() const override;
    bool isMonitoring() const override;
    std::optional<audio::AudioStreamDescriptor> currentStream() const override;

    int startTransport(const TransportSequences& sequences, double startTime, double endTime, double mixerEndTime, AudacityProject& project,
                       const StartTransportOptions& options) override;

    void stopTransport() override;
    void pauseTransport(bool pause) override;

    std::shared_ptr<RealtimeEffectState> addRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                                const std::string& effectId) override;
    void removeRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                   const std::shared_ptr<RealtimeEffectState>& state) override;
    std::shared_ptr<RealtimeEffectState> replaceRealtimeEffectState(AudacityProject& project, ChannelGroup* group, size_t effectListIndex,
                                                                    const std::string& newEffectId) override;

    void startMonitoring(AudacityProject& project, const audio::IAudioMeterPtr& captureMeter) override;
    void stopMonitoring() override;
    void setMonitoredTracks(const std::vector<audio::MonitoredTrack>& tracks) override;
    //! AudioIO monitors the input as it comes
    void setMonitoredTrack(std::optional<int64_t>) override {}

    void setInputVolume(float newInputVolume) override;
    float getInputVolume() const override;
    void setPlaybackVolume(float newPlaybackVolume) override;
    float getPlaybackVolume() const override;

    void setPlaybackSpeed(double speed) override;
    void setPlaybackPreservePitch(bool preserve) override;

    bool canStopTransport(AudacityProject& project) const override;

    void handleDeviceChange() override;
    muse::String lastErrorString() const override;
    std::vector<std::pair<double, double> > lostCaptureIntervals() const override;
    double getPlaybackSampleRate() const override;
    void updateTimePosition(unsigned long newlyConsumedSamples) override;
    std::optional<au::audio::AudioCallbackInfo> consumeNextCallbackInfo() override;

    muse::async::Notification recordingUpdateRequested() const override;
    muse::async::Notification recordingNewBlocks() const override;
    muse::async::Notification recordingCommitRequested() const override;
    muse::async::Notification recordingFinished() const override;
    muse::async::Notification streamStopped() const override;
    std::optional<audio::DeviceLatency> deviceLatency() const override;
    muse::async::Notification deviceLatencyChanged() const override;

private:
    void setUpVarispeedDevice(AudioIOStartTransportOptions& options, bool streamOnlyPlays);
    void updateDeviceLatency();

    Observer::Subscription m_streamStatusSubscription;
    muse::async::Notification m_streamStopped;
    /**
     * @brief Preserves the pitch or not. Keeps which.
     */
    const std::shared_ptr<SpeedChangerSwitch> m_speedChanger = std::make_shared<SpeedChangerSwitch>(&MakeSpeedChanger);
    VarispeedDevice m_varispeedDevice { m_speedChanger };
    /**
     * @brief How much of what AudioIO gave the varispeed device let hear, for the playback position.
     */
    HeardFrames m_heardFrames;
    //! As AudioIO took it from PortAudio, at the stream's start
    std::optional<audio::DeviceLatency> m_deviceLatency;
    muse::async::Notification m_deviceLatencyChanged;
    //! AudioIO only holds on to the meters it feeds weakly
    std::shared_ptr<Au3AudioMeter> m_playbackMeterSender;
    std::shared_ptr<Au3AudioMeter> m_captureMeterSender;
};
}
