/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "au3-audio-io/PlaybackSchedule.h"

namespace au::au3audio {
namespace {
constexpr double sampleRate = 48000.0;
constexpr double grainSeconds = TimeQueueGrainSize / sampleRate;

void produce(PlaybackSchedule& schedule, size_t numFrames)
{
    schedule.mTimeQueue.Producer(schedule, PlaybackSlice { numFrames, numFrames, numFrames });
}
}

class TimeQueueTests : public testing::Test
{
protected:
    void SetUp() override
    {
        m_schedule.mT0 = 0.0;
        m_schedule.mT1 = 1e9;
        m_schedule.mEnvelope = nullptr;
        m_schedule.GetPolicy().Initialize(m_schedule, sampleRate);
    }

    PlaybackSchedule m_schedule;
};

TEST_F(TimeQueueTests, TheTimeOfWhatIsConsumedIsThatOfWhatWasProduced)
{
    //! GIVEN a queue with room for all that is produced
    m_schedule.mTimeQueue.Init(100);
    m_schedule.mTimeQueue.Prime(0.0);

    //! WHEN 20 grains are produced, then consumed
    produce(m_schedule, 20 * TimeQueueGrainSize);
    double time = 0.0;
    for (int i = 0; i < 20; ++i) {
        time = m_schedule.mTimeQueue.Consumer(TimeQueueGrainSize, sampleRate);
    }

    //! THEN the time is that of 20 grains
    EXPECT_NEAR(time, 20 * grainSeconds, 1e-9);
}

TEST_F(TimeQueueTests, NoTimeIsLostWhereTheQueueHasToGrowPartwayThroughWhatIsProducedAtOnce)
{
    //! GIVEN a queue with room for 10 grains
    m_schedule.mTimeQueue.Init(10);
    m_schedule.mTimeQueue.Prime(0.0);

    //! WHEN more is produced before any is consumed, a few grains at a time, as the worker thread does
    constexpr int numBatches = 10;
    constexpr int numGrainsPerBatch = 3;
    for (int i = 0; i < numBatches; ++i) {
        produce(m_schedule, numGrainsPerBatch * TimeQueueGrainSize);
    }
    //! WHEN some of it is consumed: not all, or the last time produced is all there is to tell
    constexpr int numGrainsConsumed = 20;
    double time = 0.0;
    for (int i = 0; i < numGrainsConsumed; ++i) {
        time = m_schedule.mTimeQueue.Consumer(TimeQueueGrainSize, sampleRate);
    }

    //! THEN the time is that of as many grains
    EXPECT_NEAR(time, numGrainsConsumed * grainSeconds, 1e-9);
}

TEST_F(TimeQueueTests, NoTimeIsLostWhereTheQueueHasToGrowAfterSomeWasConsumed)
{
    //! GIVEN a queue with room for 10 grains, of which some were produced and consumed already
    m_schedule.mTimeQueue.Init(10);
    m_schedule.mTimeQueue.Prime(0.0);
    constexpr int numGrainsBefore = 5;
    produce(m_schedule, numGrainsBefore * TimeQueueGrainSize);
    for (int i = 0; i < numGrainsBefore; ++i) {
        m_schedule.mTimeQueue.Consumer(TimeQueueGrainSize, sampleRate);
    }

    //! WHEN more is produced than there is room for, before any more is consumed. A grain at a time: growing
    //! partway through what is produced at once is another matter.
    constexpr int numGrainsAfter = 18;
    for (int i = 0; i < numGrainsAfter; ++i) {
        produce(m_schedule, TimeQueueGrainSize);
    }

    //! THEN each grain that is consumed tells the time of as many grains
    for (int i = 1; i <= 12; ++i) {
        const double time = m_schedule.mTimeQueue.Consumer(TimeQueueGrainSize, sampleRate);
        ASSERT_NEAR(time, (numGrainsBefore + i) * grainSeconds, 1e-9) << "grain " << i;
    }
}

TEST_F(TimeQueueTests, CatchingUpDoesNotReplayConsumedGrains)
{
    //! GIVEN two grains in a queue that does not need to grow
    auto& queue = m_schedule.mTimeQueue;
    queue.Init(4);
    queue.Prime(0.0);
    produce(m_schedule, 2 * TimeQueueGrainSize);

    //! WHEN the consumer asks for three grains, only two are available
    ASSERT_NEAR(queue.Consumer(3 * TimeQueueGrainSize, sampleRate), 2 * grainSeconds, 1e-9);

    //! THEN the next grain advances the time from the end of the second
    produce(m_schedule, TimeQueueGrainSize);
    EXPECT_NEAR(queue.Consumer(TimeQueueGrainSize, sampleRate), 3 * grainSeconds, 1e-9);
}

TEST_F(TimeQueueTests, CatchingUpPreservesTheOffsetWithinAnIncompleteGrain)
{
    //! GIVEN half a grain already produced and consumed
    auto& queue = m_schedule.mTimeQueue;
    queue.Init(4);
    queue.Prime(0.0);
    constexpr size_t halfGrain = TimeQueueGrainSize / 2;
    produce(m_schedule, halfGrain);
    queue.Consumer(halfGrain, sampleRate);

    //! WHEN the consumer asks for the other half too early
    ASSERT_NEAR(queue.Consumer(halfGrain, sampleRate), 0.0, 1e-9);

    //! THEN consuming the other half once available completes the grain
    produce(m_schedule, halfGrain);
    EXPECT_NEAR(queue.Consumer(halfGrain, sampleRate), grainSeconds, 1e-9);
}
}
