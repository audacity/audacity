/*
* Audacity: A Digital Audio Editor
*/
#include "iocallback.h"

#include <algorithm>
#include <cmath>

#include "framework/global/log.h"

#include "au3-project/Project.h"


using namespace au::au4audio;

IoCallback::IoCallback(AudacityProject& project, int token, std::unique_ptr<audio::IDevice> device,
                       std::shared_ptr<audio::IPlaybackMapper> playbackMapper, LockFreeQueue<audio::AudioCallbackInfo>& callbackInfos,
                       LockFreeQueue<PlayedRange>& playedRanges, const std::atomic<float>& playbackVolume)
    : project{project}, token{token}, m_sampleRate{device->sampleRate()},
    m_wProject{project.shared_from_this()}, m_blockSize{device->blockSize()},
    m_callbackInfos{callbackInfos}, m_playedRanges{playedRanges}, m_playbackVolume{playbackVolume}, m_device{std::move(device)},
    m_mapper{std::make_shared<PlayheadMapper>(std::move(playbackMapper))}
{
}

IoCallback::~IoCallback()
{
    stop();
}

void IoCallback::build(const TransportSequences&)
{
    const auto maxFrames = static_cast<size_t>(m_blockSize);
    m_built = true;

    for (int ch = 0; ch < numChannels; ++ch) {
        m_buffer[ch].assign(maxFrames, 0.f);
        m_bufferPointers[ch] = m_buffer[ch].data();
    }
}

void IoCallback::prepareToPlay()
{
    m_mapper->start(m_sampleRate);
}

void IoCallback::applyPendingSeek()
{
    if (!m_mapper->applyPendingSeek()) {
        return;
    }
    m_seekTime.store(position(), std::memory_order_relaxed);
    m_seeks.store(++m_seeksSeen, std::memory_order_release);
}

void IoCallback::start()
{
    m_device->start(*this);
}

void IoCallback::stop()
{
    if (m_device) {
        m_device->stop();
        m_device.reset();
    }
    m_built = false;
}

RealtimeEffects::InitializationScope* IoCallback::effectsInitialization()
{
    // No effects yet
    return nullptr;
}

bool IoCallback::isFinished() const
{
    return m_finished && std::chrono::steady_clock::now() >= m_endHeard.load();
}

void IoCallback::process(const float* const*, int, float* const* outputChannelData, int numOutputChannels, int numSamples)
{
    for (int ch = 0; ch < numOutputChannels; ++ch) {
        if (outputChannelData[ch]) {
            std::fill_n(outputChannelData[ch], numSamples, 0.f);
        }
    }
    if (m_finished || !m_built || m_paused) {
        return;
    }
    applyPendingSeek();

    const auto dacTime = std::chrono::steady_clock::now()
                         + std::chrono::duration_cast<std::chrono::steady_clock::duration>(
        std::chrono::duration<double>(m_device->outputLatency()));
    int done = 0;
    int unplayed = 0;
    while (done < numSamples && !m_finished) {
        const int frames = std::min(numSamples - done, m_blockSize);
        unplayed += renderChunk(outputChannelData, numOutputChannels, done, frames);
        done += frames;
    }
    if (m_finished) {
        // After what the device buffered
        m_endHeard = dacTime + std::chrono::duration_cast<std::chrono::steady_clock::duration>(
            std::chrono::duration<double>(numSamples / m_sampleRate));
    }
    // As AudioIO, only what played advances the transport
    if (numSamples > unplayed) {
        const auto played = numSamples - unplayed;
        m_callbackInfos.Put({ dacTime, played, std::chrono::duration_cast<std::chrono::nanoseconds>(
                                  std::chrono::duration<double>(played / m_sampleRate)) });
    }
}

size_t IoCallback::render(float* const* stereo, int64_t, size_t frames)
{
    // Nothing renders yet: silence
    for (int ch = 0; ch < numChannels; ++ch) {
        std::fill_n(stereo[ch], frames, 0.f);
    }
    return frames;
}

int IoCallback::renderChunk(float* const* output, int numOutputChannels, int offset, int requested)
{
    const auto index = m_mapper->deviceIndex();
    const auto frames = static_cast<int>(render(m_bufferPointers, index, static_cast<size_t>(requested)));

    // What plays now, until the mapper says playback ends
    bool finished = false;
    for (int64_t done = 0; done < frames;) {
        const auto period = m_mapper->period(index + done, frames - done);
        if (period.length == 0) {
            for (auto& buffer : m_buffer) {
                std::fill(buffer.begin() + done, buffer.begin() + frames, 0.f);
            }
            finished = true;
            break;
        }
        reportPlayed(period.sample, period.length);
        done += period.length;
    }

    const float* stereo[numChannels] { m_bufferPointers[0], m_bufferPointers[1] };
    writeOutput(stereo, output, numOutputChannels, offset, frames);
    m_mapper->advance(frames);
    if (finished) {
        m_finished = true;
    }
    return requested - frames;
}

void IoCallback::writeOutput(const float* const* stereo, float* const* output, int numOutputChannels, int offset, int frames) const
{
    const float volume = m_playbackVolume.load(std::memory_order_relaxed);
    for (int ch = 0; ch < numOutputChannels; ++ch) {
        if (!output[ch]) {
            continue;
        }
        for (int i = 0; i < frames; ++i) {
            const float sample = numOutputChannels == 1
                                 ? 0.5f * (stereo[0][i] + stereo[1][i])
                                 : ch < numChannels ? stereo[ch][i] : 0.f;
            output[ch][offset + i] = sample * volume;
        }
    }
}

void IoCallback::reportPlayed(int64_t start, int64_t frames)
{
    m_playedRanges.Put({ toTime(start), static_cast<unsigned long>(frames), m_seeksSeen });
}
