/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <chrono>
#include <cstdint>
#include <memory>
#include <optional>
#include <utility>
#include <vector>

#include "framework/global/async/channel.h"
#include "framework/global/async/notification.h"
#include "framework/global/modularity/imoduleinterface.h"
#include "framework/global/types/string.h"

#include "au3wrap/au3types.h"
#include "audioconfigurationtypes.h"
#include "audiotypes.h"
#include "iaudiometer.h"

struct TransportSequences;
class ChannelGroup;
class RealtimeEffectState;
namespace au::audio {
struct AudioCallbackInfo {
    std::chrono::steady_clock::time_point dacTime;
    int numSamples = 0;
    //! Accounts for playback speed
    std::chrono::nanoseconds duration { 0 };
};

//! As the device reports them, in seconds
struct DeviceLatency {
    //! None if the device was opened without inputs, or without outputs
    std::optional<double> input;
    std::optional<double> output;

    bool operator==(const DeviceLatency&) const = default;
};

class IAudioEngine : MODULE_GLOBAL_INTERFACE
{
    INTERFACE_ID(IAudioEngine);
public:
    virtual ~IAudioEngine() = default;

    virtual bool isBusy() const = 0;
    virtual bool isCapturing() const = 0;
    virtual bool isMonitoring() const = 0;
    // Includes transitional busy/inactive stream states.
    virtual std::optional<AudioStreamDescriptor> currentStream() const = 0;
    //! Whether the audio stream started by the given project is still running.
    //! Reports false as soon as the stream has played out its last buffer (or was stopped),
    //! even before stopTransport() has been called — whereas currentStream() also covers the
    //! busy window that lasts until stopTransport() releases the stream.
    virtual bool isStreamActive(AudacityProject& project) const = 0;
    //! Playback time of the active stream.
    virtual double transportTime() const = 0;
    //! Whether a seek() is requested that the stream has not applied yet (transportTime() still runs on from before it)
    virtual bool isSeekPending() const = 0;
    virtual bool transportUsesDefaultPolicy() const = 0;

    struct StartTransportOptions {
        bool isDefaultPolicy = true;
        double sampleRate = 0.0;
        double leadInTime = 0.0;
        std::vector<std::vector<float> >* crossfadeData = nullptr;
        //! Does not change the play region.
        std::optional<double> streamStartTime;
        bool soundActivatedRecording = false;
        double soundActivationLevelDb = DEFAULT_SOUND_ACTIVATION_LEVEL_DB;
    };

    //! Returns a positive stream token on success, 0 otherwise.
    //! On success the token is recorded as the project's audio IO token.
    virtual int startTransport(const TransportSequences& sequences, double startTime, double endTime, double mixerEndTime, // Time at which mixer stops producing, maybe > endTime
                               AudacityProject& project, const StartTransportOptions& options) = 0;
    virtual void stopTransport() = 0;
    virtual void pauseTransport(bool pause) = 0;
    virtual void seek(double time) = 0;

    // Realtime effect stack of the live stream
    virtual std::shared_ptr<RealtimeEffectState> addRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                                        const std::string& effectId) = 0;
    virtual void removeRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                           const std::shared_ptr<RealtimeEffectState>& state) = 0;
    virtual std::shared_ptr<RealtimeEffectState> replaceRealtimeEffectState(AudacityProject& project, ChannelGroup* group,
                                                                            size_t effectListIndex, const std::string& newEffectId) = 0;

    //! The meters fed by streams started for this project.
    virtual void setPlaybackMeter(AudacityProject& project, const IAudioMeterPtr& meter) = 0;
    virtual void setCaptureMeter(AudacityProject& project, const IAudioMeterPtr& meter) = 0;
    //! Clears the meter queues of the project's meters.
    virtual void stopMeters(AudacityProject& project) = 0;

    virtual void startMonitoring(AudacityProject& project) = 0;
    virtual void stopMonitoring() = 0;
    //! The tracks whose meters show the input while monitoring, in the order they would be recorded into
    virtual void setMonitoredTracks(const std::vector<MonitoredTrack>& tracks) = 0;
    //! The track whose realtime effects the monitored input goes through, then the master's, if the engine can do that;
    //! the master's only if none. Engines that can't monitor through the effects monitor the input as it comes.
    virtual void setMonitoredTrack(std::optional<int64_t> track) = 0;

    virtual void setInputVolume(float newInputVolume) = 0;
    virtual float getInputVolume() const = 0;
    virtual void setPlaybackVolume(float newPlaybackVolume) = 0;
    virtual float getPlaybackVolume() const = 0;

    //! A stream that records plays back at speed 1, whatever is set here.
    virtual void setPlaybackSpeed(double speed) = 0;
    virtual void setPlaybackPreservePitch(bool preserve) = 0;

    virtual bool canStopTransport(AudacityProject& project) const = 0;

    virtual void handleDeviceChange() = 0;

    virtual muse::String lastErrorString() const = 0;
    virtual std::vector<std::pair<double, double> > lostCaptureIntervals() const = 0;
    virtual double getPlaybackSampleRate() const = 0;
    virtual void updateTimePosition(unsigned long newlyConsumedSamples) = 0;
    virtual std::optional<AudioCallbackInfo> consumeNextCallbackInfo() = 0;

    virtual muse::async::Notification recordingUpdateRequested() const = 0;
    virtual muse::async::Notification recordingNewBlocks() const = 0;
    virtual muse::async::Notification recordingCommitRequested() const = 0;
    virtual muse::async::Notification recordingFinished() const = 0;
    virtual muse::async::Notification streamStopped() const = 0;

    //! Of the device opened last, if any
    virtual std::optional<DeviceLatency> deviceLatency() const = 0;
    virtual muse::async::Notification deviceLatencyChanged() const = 0;
};
}
