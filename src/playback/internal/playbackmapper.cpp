/*
* Audacity: A Digital Audio Editor
*/
#include "playbackmapper.h"

#include <algorithm>
#include <cmath>
#include <limits>

using namespace au::playback;
using namespace au::audio;

void PlaybackMapper::setSelection(std::optional<Selection> selection)
{
    m_set.selection = selection;
    post(Input::Selection);
}

void PlaybackMapper::setLoop(std::optional<Loop> loop)
{
    m_set.loop = loop;
    post(Input::Loop);
}

void PlaybackMapper::setPlayableEnd(double time)
{
    m_set.playableEndTime = time;
    post(Input::PlayableEnd);
}

void PlaybackMapper::seek(double time)
{
    m_set.seekTime = time;
    post(Input::Seek);
}

bool PlaybackMapper::isSeekPending() const
{
    return m_set.changes[Input::Seek] != m_appliedSeekRequests.load(std::memory_order_acquire);
}

bool PlaybackMapper::endsAtTheSelectionEnd() const
{
    return m_published.load().endsAtTheSelectionEnd;
}

void PlaybackMapper::post(size_t input)
{
    ++m_set.changes[input];
    m_posted.store(m_set);
}

bool PlaybackMapper::hasPendingSeek() const
{
    return m_posted.load().changes[Input::Seek] != m_appliedSeekRequests.load(std::memory_order_relaxed);
}

void PlaybackMapper::applyPendingSeek()
{
    const auto changed = takeInputs().set(Input::Seek);
    resync(toSamples(m_inputs.seekTime), changed);
    m_appliedSeekRequests.store(m_inputs.changes[Input::Seek], std::memory_order_release);
}

ProjectPeriod PlaybackMapper::deviceToProjectPeriod(DevicePeriod period) const
{
    return deviceToProjectPeriod(period, m_published.load());
}

uint64_t PlaybackMapper::version() const
{
    return m_published.load().version;
}

void PlaybackMapper::setSampleRate(double rate)
{
    m_sampleRate = rate;
    m_deviceSample = 0;
    const auto changed = takeInputs().reset(Input::Seek);
    // Playback hasn't started yet
    resync(0, changed);
}

void PlaybackMapper::advanceDeviceClock(int64_t samples)
{
    m_deviceSample += samples;
    // A seek waits for applyPendingSeek
    const auto changed = takeInputs().reset(Input::Seek);
    if (changed.any()) {
        resync(playheadSample(), changed);
    }
}

int64_t PlaybackMapper::toSamples(double time) const
{
    return std::llround(time * m_sampleRate);
}

int64_t PlaybackMapper::playheadSample() const
{
    return deviceToProjectPeriod({ m_deviceSample, 1 }, m_mapping).sample;
}

PlaybackMapper::ChangedInputs PlaybackMapper::takeInputs()
{
    const Inputs posted = m_posted.load();
    ChangedInputs changed;
    for (size_t i = 0; i < changed.size(); ++i) {
        changed[i] = posted.changes[i] != m_inputs.changes[i];
    }
    m_inputs = posted;
    return changed;
}

void PlaybackMapper::resync(int64_t playheadSample, const ChangedInputs& changed)
{
    const bool wasLooping = m_mapping.looping;
    Mapping mapping;
    mapping.endSample = toSamples(m_inputs.playableEndTime);

    // When playing a selection, it takes precedence over the loop. At least that's the current UX spec, may change.
    if (m_inputs.selection) {
        const auto selectionEnd = toSamples(m_inputs.selection->endTime);
        // Only a seek lets the playhead escape the selection: then it plays on as without it, until a seek or a change
        // of the selection brings it back in.
        if (playheadSample <= selectionEnd && (changed[Input::Seek] || changed[Input::Selection])) {
            m_seekedPastTheSelection = false;
        } else if (changed[Input::Seek]) {
            m_seekedPastTheSelection = true;
        }
        if (!m_seekedPastTheSelection) {
            mapping.endSample = selectionEnd;
            mapping.endsAtTheSelectionEnd = true;
        }
    }
    if (m_inputs.loop && (!m_inputs.selection || m_seekedPastTheSelection)) {
        const auto loopStartSample = toSamples(m_inputs.loop->startTime);
        const auto loopEndSample = toSamples(m_inputs.loop->endTime);
        //! Behavior already in AU3
        constexpr double loopCaptureAllowance = 0.5;
        const auto allowance = changed[Input::Loop] && wasLooping ? toSamples(loopCaptureAllowance) : 0;
        if (loopStartSample < loopEndSample && playheadSample <= loopEndSample + allowance) {
            mapping.looping = true;
            mapping.loopStartSample = loopStartSample;
            mapping.loopEndSample = loopEndSample;
            if (playheadSample >= loopEndSample) {
                playheadSample = loopStartSample;
            }
        }
    }
    mapping.deviceToPlayheadOffsetSample = playheadSample - m_deviceSample;
    mapping.version = m_mapping.version + 1;
    m_mapping = mapping;
    m_published.store(mapping);
}

ProjectPeriod PlaybackMapper::deviceToProjectPeriod(const DevicePeriod& devicePeriod, const Mapping& mapping)
{
    const int64_t length = devicePeriod.length < 0 ? std::numeric_limits<int64_t>::max() : devicePeriod.length;
    const auto linearStart = devicePeriod.sample + mapping.deviceToPlayheadOffsetSample;
    constexpr auto endsPlayback = true;
    if (mapping.looping) {
        if (linearStart < mapping.loopStartSample) {
            return { linearStart, std::min(length, mapping.loopEndSample - linearStart), !endsPlayback };
        }
        const auto position = mapping.loopStartSample + (linearStart - mapping.loopStartSample)
                              % (mapping.loopEndSample - mapping.loopStartSample);
        return { position, std::min(length, mapping.loopEndSample - position), !endsPlayback };
    }
    if (linearStart >= mapping.endSample) {
        return { mapping.endSample, 0, endsPlayback };
    }
    const auto remaining = mapping.endSample - linearStart;
    return { linearStart, std::min(length, remaining), remaining <= length };
}
