/*
* Audacity: A Digital Audio Editor
*/
#include "track.h"

#include "au3-clip-processing/sequence-graph/LockFreeQueueNode.h"
#include "au3-clip-processing/sequence-graph/PlayheadMappingNode.h"
#include "au3-clip-processing/sequence-graph/ResamplingNode.h"
#include "au3-mixer/AudioIOSequences.h"

#include "blockcontext.h"
#include "effectsnode.h"
#include "endoftracknode.h"
#include "gainpannode.h"
#include "ieffectscontext.h"
#include "mutesolonode.h"
#include "sequentialmixnode.h"
#include "stereo.h"

using namespace au::au4audio;

namespace {
//! Reads a sequence, which reads the graph processing its clips (see PlayableSequenceFactory): forward only
class SequenceReadingNode final : public ISequenceProcessingNode
{
public:
    explicit SequenceReadingNode(std::shared_ptr<const PlayableSequence> sequence)
        : m_sequence{std::move(sequence)} {}

    void GetSamples(float* const* buffers, sampleCount start, size_t len) override
    {
        m_sequence->GetFloats(0, m_sequence->NChannels(), buffers, start, len);
    }

private:
    const std::shared_ptr<const PlayableSequence> m_sequence;
};
}

Track au::au4audio::buildTrack(std::shared_ptr<const PlayableSequence> sequence, const TrackSettings& settings, std::optional<int64_t> stop)
{
    const auto numSequenceChannels = sequence->NChannels();
    std::shared_ptr<ISequenceProcessingNode> node = std::make_shared<SequenceReadingNode>(sequence);
    if (sequence->GetRate() != settings.sampleRate) {
        node = std::make_shared<ResamplingNode>(std::move(node), numSequenceChannels, sequence->GetRate(), settings.sampleRate);
    }
    node = std::make_shared<PlayheadMappingNode>(std::move(node), settings.mapper, numSequenceChannels);
    if (stop) {
        node = std::make_shared<EndOfTrackNode>(std::move(node), settings.mapper, *stop);
    }
    // Without a group, it has no effects; a null group would be the master's
    if (const auto group = sequence->FindChannelGroup()) {
        node = std::make_shared<EffectsNode>(std::move(node), numSequenceChannels, group, *settings.effects, settings.maxFrames);
    }
    std::shared_ptr<LockFreeQueueNode> queue;
    if (const auto& readAhead = settings.readAhead) {
        // Mute/solo and volume/pan are after the queue, where the device is: their changes are heard at once
        if (settings.chainContext) {
            node = std::make_shared<BlockContextNode>(std::move(node), *settings.chainContext);
        }
        // Stereo, as the effects render: they may write the second channel of a mono track. The device waits for the
        // workers: after a seek, they resume where the device is.
        constexpr size_t resyncLead = 0;
        queue = std::make_shared<LockFreeQueueNode>(std::move(node), numChannels, readAhead->chunkSize, readAhead->numChunks,
                                                    resyncLead);
        node = queue;
    }
    node = std::make_shared<MuteSoloNode>(std::move(node), sequence, *settings.muteSolo);
    node = std::make_shared<GainPanNode>(std::move(node), sequence);
    // The master's effects read the tracks ahead by their latency
    const int64_t queueLead = queue ? settings.masterLatency : 0;
    return { std::move(node), std::move(queue), queueLead };
}
