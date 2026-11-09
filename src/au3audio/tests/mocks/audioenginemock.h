/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <gmock/gmock.h>

#include "audio/iaudioengine.h"

namespace au::audio {
class AudioEngineMock : public IAudioEngine
{
public:
    MOCK_METHOD(bool, isBusy, (), (const, override));
    MOCK_METHOD(bool, isCapturing, (), (const, override));
    MOCK_METHOD(bool, isMonitoring, (), (const, override));
    MOCK_METHOD(std::optional<AudioStreamDescriptor>, currentStream, (), (const, override));
    MOCK_METHOD(bool, isStreamActive, (AudacityProject &), (const, override));
    MOCK_METHOD(double, transportTime, (), (const, override));
    MOCK_METHOD(bool, isSeekPending, (), (const, override));
    MOCK_METHOD(bool, transportUsesDefaultPolicy, (), (const, override));

    MOCK_METHOD(int, startTransport, (const TransportSequences& sequences, double startTime, double endTime, double mixerEndTime,
                                      AudacityProject & project, const StartTransportOptions& options), (override));
    MOCK_METHOD(void, stopTransport, (), (override));
    MOCK_METHOD(void, pauseTransport, (bool pause), (override));
    MOCK_METHOD(void, seek, (double time), (override));

    MOCK_METHOD(std::shared_ptr<RealtimeEffectState>, addRealtimeEffectState,
                (AudacityProject&, ChannelGroup*, const std::string&), (override));
    MOCK_METHOD(void, removeRealtimeEffectState,
                (AudacityProject&, ChannelGroup*, const std::shared_ptr<RealtimeEffectState>&), (override));
    MOCK_METHOD(std::shared_ptr<RealtimeEffectState>, replaceRealtimeEffectState,
                (AudacityProject&, ChannelGroup*, size_t, const std::string&), (override));

    MOCK_METHOD(void, startMonitoring, (AudacityProject & project), (override));
    MOCK_METHOD(void, stopMonitoring, (), (override));
    MOCK_METHOD(void, setMonitoredTracks, (const std::vector<MonitoredTrack>& tracks), (override));
    MOCK_METHOD(void, setMonitoredTrack, (std::optional<int64_t>), (override));
    MOCK_METHOD(void, setPlaybackMeter, (AudacityProject&, const IAudioMeterPtr&), (override));
    MOCK_METHOD(void, setCaptureMeter, (AudacityProject&, const IAudioMeterPtr&), (override));
    MOCK_METHOD(void, stopMeters, (AudacityProject &), (override));
    MOCK_METHOD(void, setInputVolume, (float newInputVolume), (override));
    MOCK_METHOD(float, getInputVolume, (), (const, override));
    MOCK_METHOD(void, setPlaybackVolume, (float newPlaybackVolume), (override));
    MOCK_METHOD(float, getPlaybackVolume, (), (const, override));
    MOCK_METHOD(void, setPlaybackSpeed, (double speed), (override));
    MOCK_METHOD(void, setPlaybackPreservePitch, (bool preserve), (override));

    MOCK_METHOD(bool, canStopTransport, (AudacityProject & project), (const, override));

    MOCK_METHOD(void, handleDeviceChange, (), (override));

    MOCK_METHOD(muse::String, lastErrorString, (), (const, override));
    MOCK_METHOD((std::vector<std::pair<double, double> >), lostCaptureIntervals, (), (const, override));
    MOCK_METHOD(double, getPlaybackSampleRate, (), (const, override));
    MOCK_METHOD(void, updateTimePosition, (unsigned long newlyConsumedSamples), (override));
    MOCK_METHOD(std::optional<AudioCallbackInfo>, consumeNextCallbackInfo, (), (override));

    MOCK_METHOD(muse::async::Notification, recordingUpdateRequested, (), (const, override));
    MOCK_METHOD(muse::async::Notification, recordingNewBlocks, (), (const, override));
    MOCK_METHOD(muse::async::Notification, recordingCommitRequested, (), (const, override));
    MOCK_METHOD(muse::async::Notification, recordingFinished, (), (const, override));
    MOCK_METHOD(muse::async::Notification, streamStopped, (), (const, override));
    MOCK_METHOD(std::optional<DeviceLatency>, deviceLatency, (), (const, override));
    MOCK_METHOD(muse::async::Notification, deviceLatencyChanged, (), (const, override));
};
}
