/*
 * Audacity: A Digital Audio Editor
 */
#include <gmock/gmock.h>
#include <gtest/gtest.h>

#include <QTemporaryDir>

#include <memory>
#include <string>
#include <vector>

#include <sndfile.h>

#include "framework/global/progress.h"

#include "au3-wave-track/WaveTrack.h"

#include "au3wrap/au3types.h"
#include "au3wrap/internal/au3project.h"
#include "au3wrap/tests/tracktemplatefactory.h"
#include "importexport/export/exportutils.h"
#include "importexport/export/internal/au3/au3exporter.h"
#include "importexport/export/internal/exportconfiguration.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "project/tests/testtools.h"

using namespace ::testing;

namespace au::importexport {
namespace {
constexpr int SAMPLE_RATE = 44100;
constexpr double DURATION = 0.5;
constexpr float TOLERANCE = 0.001f;
}

class ExportChannelMappingTests : public ::testing::Test
{
public:
    void SetUp() override
    {
        ASSERT_TRUE(m_dir.isValid());

        m_configuration = std::make_shared<ExportConfiguration>();
        m_configuration->init();
        muse::modularity::globalIoc()->registerExport<IExportConfiguration>("utests", m_configuration);

        m_projectAccessor = std::make_shared<au3::Au3ProjectAccessor>(muse::modularity::globalCtx());

        const std::string source
            = (muse::String::fromUtf8(exporter_tests_DATA_ROOT) + "/../../../trackedit/tests/data/empty.aup4").toStdString();
        const std::string projectPath = m_dir.filePath("mapping.aup4").toStdString();
        ASSERT_TRUE(testtools::copyFile(source, projectPath));

        constexpr auto discardAutosave = false;
        ASSERT_TRUE(m_projectAccessor->load(muse::io::path_t(projectPath), discardAutosave));

        m_project = std::make_shared<NiceMock<project::AudacityProjectMock> >();
        ON_CALL(*m_project, au3ProjectPtr()).WillByDefault(Return(m_projectAccessor->au3ProjectPtr()));
    }

    void TearDown() override
    {
        au3::Au3TrackList::Get(project()).Clear();
        m_projectAccessor->clearSavedState();
        m_projectAccessor->close();
        m_projectAccessor.reset();

        muse::modularity::globalIoc()->unregister<IExportConfiguration>("utests");
    }

protected:
    au3::Au3Project& project() const
    {
        return *reinterpret_cast<au3::Au3Project*>(m_projectAccessor->au3ProjectPtr());
    }

    std::shared_ptr<::WaveTrack> addMonoTrack(float level)
    {
        au3::TrackTemplateFactory factory(project(), SAMPLE_RATE);
        const auto constantLevel = [level](double duration, double sampleRate) {
            return std::vector<float>(static_cast<size_t>(duration * sampleRate), level);
        };
        auto track = factory.createTrackFromTemplate("track", { { 0.0, { { DURATION, constantLevel } } } });
        factory.addTrackToProject(track);
        return track;
    }

    //! Exports with the given mapping, one row per input channel, and returns the level of each channel of the file
    std::vector<float> exportedLevels(int channels, const std::vector<std::vector<bool> >& mapping)
    {
        const std::string path = m_dir.filePath("mapping.wav").toStdString();

        const IExporter::Options options {
            { IExporter::OptionKey::Format, muse::Val(DEFAULT_EXPORT_FORMAT) },
            { IExporter::OptionKey::ProcessType, muse::Val(ExportProcessType::FULL_PROJECT_AUDIO) },
            { IExporter::OptionKey::ExportSampleRate, muse::Val(SAMPLE_RATE) },
            { IExporter::OptionKey::ExportChannelsType, muse::Val(static_cast<int>(ExportChannelsPref::ExportChannels::CUSTOM)) },
            { IExporter::OptionKey::ExportChannels, muse::Val(channels) },
            { IExporter::OptionKey::ExportCustomChannelMapping, utils::matrixToVal(mapping) },
        };

        Au3Exporter exporter(muse::modularity::globalCtx());
        const muse::Ret ret = exporter.exportData(path, options, std::make_shared<muse::Progress>(), m_project);
        EXPECT_TRUE(ret) << ret.toString();

        SF_INFO info {};
        SNDFILE* file = sf_open(path.c_str(), SFM_READ, &info);
        if (!file) {
            ADD_FAILURE() << "cannot open the exported file";
            return {};
        }
        std::vector<float> frame(info.channels);
        sf_seek(file, info.frames / 2, SEEK_SET);
        EXPECT_EQ(sf_readf_float(file, frame.data(), 1), 1);
        sf_close(file);
        return frame;
    }

    QTemporaryDir m_dir;
    std::shared_ptr<ExportConfiguration> m_configuration;
    std::shared_ptr<au3::Au3ProjectAccessor> m_projectAccessor;
    std::shared_ptr<NiceMock<project::AudacityProjectMock> > m_project;
};

TEST_F(ExportChannelMappingTests, FollowsTheMappingWithMoreOutputsThanInputs)
{
    //! [GIVEN] Two mono tracks
    addMonoTrack(0.25f);
    addMonoTrack(0.5f);

    //! [WHEN] Exporting to 4 channels, the first track to channel 1 and the second one to channels 3 and 4
    const std::vector<float> levels = exportedLevels(4, {
            { true, false, false, false },
            { false, false, true, true },
        });

    //! [THEN] Each channel only has the track mapped to it
    EXPECT_THAT(levels, Pointwise(FloatNear(TOLERANCE), { 0.25f, 0.0f, 0.5f, 0.5f }));
}

TEST_F(ExportChannelMappingTests, KeepsTheMappingOfAudibleTracksWhenAnotherIsMuted)
{
    //! [GIVEN] Three mono tracks, the first one muted
    addMonoTrack(0.125f)->SetMute(true);
    addMonoTrack(0.25f);
    addMonoTrack(0.5f);

    //! [WHEN] Exporting to 3 channels, each track to its own channel
    const std::vector<float> levels = exportedLevels(3, {
            { true, false, false },
            { false, true, false },
            { false, false, true },
        });

    //! [THEN] The channel of the muted track is silent and the others keep their track
    EXPECT_THAT(levels, Pointwise(FloatNear(TOLERANCE), { 0.0f, 0.25f, 0.5f }));
}
}
