/*
* Audacity: A Digital Audio Editor
*/
#include "playheadmapper.h"

#include <algorithm>

using namespace au::au4audio;

PlayheadMapper::PlayheadMapper(std::shared_ptr<audio::IPlaybackMapper> mapper)
    : m_mapper{std::move(mapper)}
{
}

void PlayheadMapper::start(double sampleRate)
{
    m_deviceIndex.store(0, std::memory_order_release);
    m_mapper->setSampleRate(sampleRate);
    applyPendingSeek();
}

bool PlayheadMapper::applyPendingSeek()
{
    if (!m_mapper->hasPendingSeek()) {
        return false;
    }
    m_mapper->applyPendingSeek();
    return true;
}

void PlayheadMapper::advance(int64_t frames)
{
    m_deviceIndex.store(m_deviceIndex.load(std::memory_order_relaxed) + frames, std::memory_order_release);
    m_mapper->advanceDeviceClock(frames);
}

int64_t PlayheadMapper::position() const
{
    return period(deviceIndex(), 1).sample;
}

au::audio::ProjectPeriod PlayheadMapper::period(int64_t index, int64_t length) const
{
    return m_mapper->deviceToProjectPeriod({ index, length });
}

IPlayheadMapper::Segment PlayheadMapper::Map(sampleCount index, size_t maxLen) const
{
    const auto length = std::max<int64_t>(static_cast<int64_t>(maxLen), 1);
    while (true) {
        const auto version = m_mapper->version();
        const auto mapped = period(index.as_long_long(), length);
        if (mapped.length > 0) {
            return { mapped.sample, static_cast<size_t>(mapped.length) };
        }
        // Past the end, so not looping: every index plays linearly, from where the first does
        const auto first = period(0, 1);
        if (m_mapper->version() != version) {
            // Read across a change of the mapping
            continue;
        }
        const auto position = first.length > 0 ? first.sample + index.as_long_long() : mapped.sample;
        return { position, static_cast<size_t>(length) };
    }
}
