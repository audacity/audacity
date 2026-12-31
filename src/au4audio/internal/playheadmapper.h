/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <atomic>
#include <cstdint>
#include <memory>

#include "au3-clip-processing/sequence-graph/IPlayheadMapper.h"
#include "audio/iplaybackmapper.h"

namespace au::au4audio {
//! What the graph's nodes read where the device is, as the playback mapper says
/*!
 * The device is at an index, which the device thread advances, as it advances the playback mapper's device clock. The
 * playback mapper says what of the timeline an index plays, and where playback ends.
 *
 * Positions and indices are in samples.
 */
class PlayheadMapper final : public IPlayheadMapper
{
public:
    explicit PlayheadMapper(std::shared_ptr<audio::IPlaybackMapper> mapper);

    //! Before the device starts, at `sampleRate`: plays from where the playback mapper was seeked to, if it was
    void start(double sampleRate);

    //! Device thread: applies the seek requested last, if any. Returns whether it did: what was read ahead is wrong then.
    bool applyPendingSeek();
    //! Device thread: the device played `frames` more
    void advance(int64_t frames);
    //! Changes with every change of what any index plays
    uint64_t version() const { return m_mapper->version(); }

    //! Where the device is
    int64_t deviceIndex() const { return m_deviceIndex.load(std::memory_order_acquire); }
    //! Where in the timeline the device is
    int64_t position() const;

    //! What the device plays from `index` on, for at most `length` frames: shorter where playback ends, or is discontinuous
    audio::ProjectPeriod period(int64_t index, int64_t length) const;

    // IPlayheadMapper; any thread. Past where playback ends, on as if it didn't, as AudioIO's mixers do: that the device
    // stops there doesn't change what is read ahead, and the end may move.
    Segment Map(sampleCount index, size_t maxLen) const override;

private:
    const std::shared_ptr<audio::IPlaybackMapper> m_mapper;
    std::atomic<int64_t> m_deviceIndex { 0 };
};
}
