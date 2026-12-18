/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <cstdint>
#include <optional>

#include "audio/iplaybackmapper.h"

// xenium names a policy `slots`, which Qt defines as a macro
#pragma push_macro("slots")
#undef slots
#include <xenium/seqlock.hpp>

namespace au::playback {
//! Two slots, so that a reader never waits for the writer
template<typename T>
using NonBlockingSeqlock = xenium::seqlock<T, xenium::policy::slots<2> >;
}
#pragma pop_macro("slots")

namespace au::playback {
struct Selection {
    double startTime = 0.0;
    double endTime = 0.0;
};

struct Loop {
    double startTime = 0.0;
    double endTime = 0.0;
};

// Outside PlaybackMapper, so that its seqlocks can check them
namespace detail {
//! What the main thread sets
struct PlaybackMapperInputs {
    std::optional<Selection> selection;
    std::optional<Loop> loop;
    double playableEndTime = 0.0;
    uint64_t changes = 0;
    uint64_t loopChanges = 0;
    uint64_t selectionChanges = 0;
};

struct PlaybackMapping {
    //! In samples
    int64_t deviceToPlayheadOffsetSample = 0;
    bool looping = false;
    int64_t loopStartSample = 0;
    int64_t loopEndSample = 0;
    //! Where playback stops, if not looping
    int64_t endSample = 0;
    //! Counts the writes
    uint64_t version = 0;
};

// xenium copies whole words
static_assert(sizeof(PlaybackMapperInputs) % sizeof(std::uintptr_t) == 0);
static_assert(sizeof(PlaybackMapping) % sizeof(std::uintptr_t) == 0);
}

/**
 * @brief Determines playback behavior wrt loop, play-selection command, project playback end, and dynamic changes of those.
 *
 * @details Public class methods are meant for the main thread, reacting to user commands. Private overrides are for the
 * worker side (audio-processing or audio-device thread), who will be given the `IPlaybackMapper` interface.
 */
class PlaybackMapper final : public audio::IPlaybackMapper
{
public:
    void setSelection(std::optional<Selection> selection);
    void setLoop(std::optional<Loop> loop);
    void setPlayableEnd(double time);

private:
    // For the engines, through IPlaybackMapper only
    audio::ProjectPeriod deviceToProjectPeriod(audio::DevicePeriod period) const override;
    uint64_t version() const override;
    void setSampleRate(double rate) override;
    void advanceDeviceClock(int64_t samples) override;
    void seek(double time) override;

    using Inputs = detail::PlaybackMapperInputs;
    using Mapping = detail::PlaybackMapping;

    enum class ResyncReason {
        Seek,
        LoopAdjustment,
        Other
    };

    int64_t toSamples(double time) const;
    int64_t playheadSample() const;
    void post();
    //! Whether the main thread changed something, and what
    std::optional<ResyncReason> takeInputs();
    void resync(int64_t projectRefSample, ResyncReason);
    static audio::ProjectPeriod deviceToProjectPeriod(const audio::DevicePeriod&, const Mapping&);

    // Main thread
    Inputs m_set;
    NonBlockingSeqlock<Inputs> m_posted { Inputs {} };

    // Engine thread
    double m_sampleRate = 0.0;
    Inputs m_inputs;
    bool m_seekedPastTheSelection = false;
    uint64_t m_resyncedSelectionChanges = 0;
    Mapping m_mapping;
    int64_t m_deviceSample = 0;

    // Written by the engine thread, read by any
    NonBlockingSeqlock<Mapping> m_published { Mapping {} };
};
}
