/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>

#include "au3wrap/internal/au3project.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/au3types.h"

#include "au3-screen-geometry/ZoomInfo.h"
#include "au3-wave-track-paint/waveform/WaveDataCache.h"

namespace au::projectscene {
class ProjectScene_WaveDataCacheTests : public ::testing::Test
{
public:
    void SetUp() override
    {
        const muse::io::path_t path = muse::String::fromUtf8(projectscene_tests_DATA_ROOT) + "/data/test.aup4";
        ASSERT_TRUE(m_project->load(path, false));

        au3::Au3Project& project = *reinterpret_cast<au3::Au3Project*>(m_project->au3ProjectPtr());
        const au3::Au3WaveTrack* track = au3::DomAccessor::findWaveTrackByIndex(project, 0);
        ASSERT_NE(track, nullptr);
        m_clip = au3::DomAccessor::findWaveClip(project, track->GetId(), size_t { 0 });
        ASSERT_NE(m_clip, nullptr);
    }

    void TearDown() override
    {
        m_clip.reset();
        m_project->close();
    }

    const std::shared_ptr<au3::Au3ProjectAccessor> m_project = std::make_shared<au3::Au3ProjectAccessor>(muse::modularity::globalCtx());
    std::shared_ptr<au3::Au3WaveClip> m_clip;
};

TEST_F(ProjectScene_WaveDataCacheTests, RangeLookupEndsAtTheLastSample)
{
    WaveDataCache cache(*m_clip, 0);
    const double samplesCount = m_clip->GetSequenceSamplesCount().as_double() / static_cast<double>(m_clip->NChannels());
    const double endTime = samplesCount / cache.GetScaledSampleRate();
    constexpr size_t tileWidth = GraphicsDataCacheBase::CacheElementWidth;

    //! [GIVEN] The audio ends just before the edge of a cache tile, or in the second half of a column
    for (const double endColumn : { tileWidth - 0.25, 100.75 }) {
        const double zoom = endColumn / endTime;

        //! [WHEN] The lookup range ends at the end of the audio, or a tile after it
        for (const double lookupEnd : { endTime, endTime + tileWidth / zoom }) {
            const auto range = cache.PerformLookup(ZoomInfo(0.0, zoom), 0.0, lookupEnd);

            //! [THEN] It gives the tile with the audio, and each column it asks for has samples
            EXPECT_FALSE(range.empty()) << endColumn;
            for (auto it = range.begin(); it != range.end(); ++it) {
                EXPECT_GE((*it).AvailableColumns, tileWidth - it.GetRightOffset()) << endColumn;
            }
        }
    }
}
}
