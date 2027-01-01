/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include <QTemporaryDir>

#include <filesystem>
#include <fstream>
#include <functional>
#include <iterator>
#include <memory>
#include <string>

#include "framework/global/progress.h"

#include "au3-import-export/ExportPlugin.h"
#include "au3-import-export/ExportPluginRegistry.h"

#include "au3wrap/internal/au3project.h"
#include "au3wrap/internal/wxtypes_convert.h"
#include "au3wrap/tests/tracktemplatefactory.h"
#include "importexport/export/internal/au3/au3exporter.h"
#include "importexport/export/internal/exportconfiguration.h"
#include "project/tests/mocks/audacityprojectmock.h"
#include "project/tests/testtools.h"

namespace fs = std::filesystem;

namespace au::importexport {
namespace {
constexpr int SAMPLE_RATE = 44100;

const std::string FAKE_FORMAT = "Fake files";
const std::string OLD_CONTENTS = "from an earlier export";
const std::string NEW_CONTENTS = "from this export";

//! What the fake exporter does after it has opened the file
struct FakeExport {
    std::string name;
    bool correctionFile = false;
    std::function<bool()> initialize = [] { return true; };
    std::function<ExportResult()> process = [] { return ExportResult::Success; };
};

FakeExport s_fakeExport;

//! Like the real ones, truncates the file in Initialize and may keep it open until destroyed
class FakeExportProcessor final : public ExportProcessor
{
    std::ofstream m_file;
    std::ofstream m_correctionFile;
public:
    bool Initialize(AudacityProject&, const Parameters&, const wxFileNameWrapper& filename, double, double, bool, double, unsigned,
                    MixerOptions::Downmix*, const Tags*) override
    {
        m_file.open(au3::wxToStdString(filename.GetFullPath()), std::ios::binary);
        if (!m_file) {
            throw ExportException(wxT("Cannot open the file"));
        }
        m_file << NEW_CONTENTS << std::flush;
        if (s_fakeExport.correctionFile) {
            m_correctionFile.open(au3::wxToStdString(filename.GetFullPath() + wxT("c")), std::ios::binary);
        }
        return s_fakeExport.initialize();
    }

    ExportResult Process(ExportProcessorDelegate&) override { return s_fakeExport.process(); }
};

class FakeExportPlugin final : public ExportPlugin
{
public:
    int GetFormatCount() const override { return 1; }
    FormatInfo GetFormatInfo(int) const override
    {
        return { wxT("Fake"), TranslatableString::untranslatable(FAKE_FORMAT.c_str()), { wxT("fake") }, 2, false };
    }

    std::unique_ptr<ExportOptionsEditor> CreateOptionsEditor(int, ExportOptionsEditor::Listener*) const override { return nullptr; }
    std::unique_ptr<ExportProcessor> CreateProcessor(int) const override { return std::make_unique<FakeExportProcessor>(); }
};

const ExportPluginRegistry::RegisteredPlugin s_fakePlugin { "Fake", [] { return std::make_unique<FakeExportPlugin>(); } };

std::string readFile(const fs::path& path)
{
    std::ifstream file(path, std::ios::binary);
    return { std::istreambuf_iterator<char>(file), std::istreambuf_iterator<char>() };
}
}

class ExportOverwriteTests : public ::testing::TestWithParam<FakeExport>
{
public:
    void SetUp() override
    {
        m_configuration->init();
        muse::modularity::globalIoc()->registerExport<IExportConfiguration>("utests", m_configuration);

        const std::string source = std::string(exporter_tests_DATA_ROOT) + "/../../../trackedit/tests/data/empty.aup4";
        const std::string projectPath = m_dir.filePath("overwrite.aup4").toStdString();
        ASSERT_TRUE(testtools::copyFile(source, projectPath));
        constexpr auto discardAutosave = false;
        ASSERT_TRUE(m_projectAccessor->load(muse::io::path_t(projectPath), discardAutosave));
        ON_CALL(*m_project, au3ProjectPtr()).WillByDefault(::testing::Return(m_projectAccessor->au3ProjectPtr()));

        au3::TrackTemplateFactory factory(au3Project(), SAMPLE_RATE);
        factory.addTrackFromTemplate("track", { { 0.0, { { 0.5, au3::TrackTemplateFactory::createNoise } } } });

        //! [GIVEN] A file from an earlier export
        ASSERT_TRUE(fs::create_directory(m_folder));
        std::ofstream(m_file, std::ios::binary) << OLD_CONTENTS;
    }

    void TearDown() override
    {
        s_fakeExport = {};
        au3::Au3TrackList::Get(au3Project()).Clear();
        m_projectAccessor->clearSavedState();
        m_projectAccessor->close();
        muse::modularity::globalIoc()->unregister<IExportConfiguration>("utests");
    }

protected:
    au3::Au3Project& au3Project() const
    {
        return *reinterpret_cast<au3::Au3Project*>(m_projectAccessor->au3ProjectPtr());
    }

    muse::Ret exportOverFile()
    {
        const IExporter::Options options {
            { IExporter::OptionKey::Format, muse::Val(FAKE_FORMAT) },
            { IExporter::OptionKey::ProcessType, muse::Val(ExportProcessType::FULL_PROJECT_AUDIO) },
            { IExporter::OptionKey::ExportSampleRate, muse::Val(SAMPLE_RATE) },
            { IExporter::OptionKey::ExportChannelsType, muse::Val(static_cast<int>(ExportChannelsPref::ExportChannels::STEREO)) },
            { IExporter::OptionKey::Parameters, muse::Val(muse::ValList {}) },
        };
        Au3Exporter exporter(muse::modularity::globalCtx());
        return exporter.exportData(m_file.string(), options, std::make_shared<muse::Progress>(), m_project);
    }

    auto filesInFolder() const { return std::distance(fs::directory_iterator(m_folder), fs::directory_iterator {}); }

    const QTemporaryDir m_dir;
    const fs::path m_folder = fs::path(m_dir.path().toStdString()) / "exports";
    const fs::path m_file = m_folder / "song.fake";
    std::shared_ptr<ExportConfiguration> m_configuration = std::make_shared<ExportConfiguration>();
    std::shared_ptr<au3::Au3ProjectAccessor> m_projectAccessor = std::make_shared<au3::Au3ProjectAccessor>(muse::modularity::globalCtx());
    std::shared_ptr<project::AudacityProjectMock> m_project = std::make_shared<::testing::NiceMock<project::AudacityProjectMock> >();
};

TEST_F(ExportOverwriteTests, ReplacesTheFileOnceTheExportHasSucceeded)
{
    //! [GIVEN] Other users can't read the file
    fs::permissions(m_file, fs::perms::others_all, fs::perm_options::remove);
    const fs::perms permissions = fs::status(m_file).permissions();

    //! [WHEN] Exporting over it
    std::string contentsDuringExport;
    s_fakeExport.process = [&] {
        contentsDuringExport = readFile(m_file);
        return ExportResult::Success;
    };
    const muse::Ret ret = exportOverFile();

    //! [THEN] It is intact until the export has finished, then has the new contents and the same permissions
    EXPECT_TRUE(ret) << ret.toString();
    EXPECT_EQ(contentsDuringExport, OLD_CONTENTS);
    EXPECT_EQ(readFile(m_file), NEW_CONTENTS);
    EXPECT_EQ(fs::status(m_file).permissions(), permissions);
    EXPECT_EQ(filesInFolder(), 1);
}

TEST_P(ExportOverwriteTests, KeepsTheFile)
{
    //! [WHEN] An export over the file is cancelled or fails
    s_fakeExport = GetParam();
    const muse::Ret ret = exportOverFile();

    //! [THEN] It is intact, and nothing else is left in the folder
    EXPECT_FALSE(ret);
    EXPECT_EQ(readFile(m_file), OLD_CONTENTS);
    EXPECT_EQ(filesInFolder(), 1);
}

INSTANTIATE_TEST_SUITE_P(Endings, ExportOverwriteTests, ::testing::Values(
                             FakeExport { .name = "Cancelled", .process = [] { return ExportResult::Cancelled; } },
                             //! WavPack may write a correction file as well, with a "c" at the end of the name
                             FakeExport { .name = "CancelledWithCorrectionFile", .correctionFile = true,
                                          .process = [] { return ExportResult::Cancelled; } },
                             FakeExport { .name = "Error", .process = [] { return ExportResult::Error; } },
                             FakeExport { .name = "NotInitialized", .initialize = [] { return false; } },
                             //! For example, a WAV file that would be larger than 4 GB
                             FakeExport { .name = "TooLarge", .initialize = []() -> bool { throw ExportErrorException(wxT("TEST:1")); } },
                             FakeExport { .name = "DiskFull", .process = []() -> ExportResult { throw ExportDiskFullError({}); } }),
                         [](const auto& info) { return info.param.name; });

TEST_F(ExportOverwriteTests, DoesNotReplaceAReadOnlyFile)
{
    //! [GIVEN] The file is read-only
    ASSERT_TRUE(testtools::removeWritePermission(m_file.string()));

    //! [WHEN] Exporting over it
    const muse::Ret ret = exportOverFile();

    //! [THEN] The export fails, and the file is intact
    EXPECT_FALSE(ret);
    EXPECT_EQ(readFile(m_file), OLD_CONTENTS);
}
}
