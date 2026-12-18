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
    ++m_set.selectionChanges;
    post();
}

void PlaybackMapper::setLoop(std::optional<Loop> loop)
{
    m_set.loop = loop;
    ++m_set.loopChanges;
    post();
}

void PlaybackMapper::setPlayableEnd(double time)
{
    m_set.playableEndTime = time;
    post();
}

void PlaybackMapper::post()
{
    ++m_set.changes;
    m_posted.store(m_set);
}

void PlaybackMapper::seek(double time)
{
    takeInputs();
    resync(toSamples(time), ResyncReason::Seek);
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
    takeInputs();
    // Playback hasn't started yet
    resync(0, ResyncReason::Other);
}

void PlaybackMapper::advanceDeviceClock(int64_t samples)
{
    m_deviceSample += samples;
    if (const auto reason = takeInputs()) {
        resync(playheadSample(), *reason);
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

std::optional<PlaybackMapper::ResyncReason> PlaybackMapper::takeInputs()
{
    const Inputs posted = m_posted.load();
    if (posted.changes == m_inputs.changes) {
        return std::nullopt;
    }
    const bool loopChanged = posted.loopChanges != m_inputs.loopChanges;
    m_inputs = posted;
    return loopChanged ? ResyncReason::LoopAdjustment : ResyncReason::Other;
}

void PlaybackMapper::resync(int64_t playheadSample, ResyncReason reason)
{
    const bool wasLooping = m_mapping.looping;
    Mapping mapping;
    mapping.endSample = toSamples(m_inputs.playableEndTime);

    const bool selectionChanged = m_inputs.selectionChanges != m_resyncedSelectionChanges;
    m_resyncedSelectionChanges = m_inputs.selectionChanges;

    // When playing a selection, it takes precedence over the loop. At least that's the current UX spec, may change.
    if (m_inputs.selection) {
        const auto selectionEnd = toSamples(m_inputs.selection->endTime);
        // Only a seek lets the playhead escape the selection: then it plays on as without it, until a seek or a change
        // of the selection brings it back in.
        if (playheadSample <= selectionEnd && (reason == ResyncReason::Seek || selectionChanged)) {
            m_seekedPastTheSelection = false;
        } else if (reason == ResyncReason::Seek) {
            m_seekedPastTheSelection = true;
        }
        if (!m_seekedPastTheSelection) {
            mapping.endSample = selectionEnd;
        }
    }
    if (m_inputs.loop && (!m_inputs.selection || m_seekedPastTheSelection)) {
        const auto loopStartSample = toSamples(m_inputs.loop->startTime);
        const auto loopEndSample = toSamples(m_inputs.loop->endTime);
        //! Behavior already in AU3
        constexpr double loopCaptureAllowance = 0.5;
        const auto allowance = reason == ResyncReason::LoopAdjustment && wasLooping ? toSamples(loopCaptureAllowance) : 0;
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
