/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <cstdint>
#include <memory>

#include "au3-clip-processing/sequence-graph/ISequenceProcessingNode.h"

class IPlayheadMapper;

namespace au::au4audio {
//! Its input, silent past where its track stops
/*!
 * Before the track's effects, so that their tails ring out, as AudioIO's mixers do. As AudioIO: while recording, the
 * tracks stop playing where the recording ends; a track recorded into with a lead-in stops where the recording starts.
 * In place, in stereo.
 */
class EndOfTrackNode final : public ISequenceProcessingNode
{
public:
    //! @param mapper where the playhead reads, by stream index
    //! @param stop where the track stops, in the timeline, in samples
    EndOfTrackNode(std::shared_ptr<ISequenceProcessingNode> input, std::shared_ptr<const IPlayheadMapper> mapper, int64_t stop);

    void GetSamples(float* const* buffers, sampleCount start, size_t len) override;

private:
    const std::shared_ptr<ISequenceProcessingNode> m_input;
    const std::shared_ptr<const IPlayheadMapper> m_mapper;
    const int64_t m_stop;
};
}
