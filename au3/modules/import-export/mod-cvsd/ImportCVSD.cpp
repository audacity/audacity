#include "ImportCVSD.h"

#include <cstdlib>

#include <wx/log.h>
#include <wx/ffile.h>

#include "au3-import-export/ImportPlugin.h"
#include "au3-import-export/Import.h"
#include "au3-import-export/ImportProgressListener.h"
#include "CVSD.h"
#include "au3-import-export/ImportUtils.h"
#include "au3-math/SampleFormat.h"
#include "au3-tags/Tags.h"
#include "au3-wave-track/WaveTrack.h"

class CVSDImportFileHandle final : public ImportFileHandleEx
{
public:
    CVSDImportFileHandle(const FilePath& filename);
    ~CVSDImportFileHandle();

    TranslatableString GetFileDescription() override;
    double GetDuration() const override;
    int GetRequiredTrackCount() const override;
    ByteCount GetFileUncompressedBytes() override;
    void Import(
        ImportProgressListener& progressListener, WaveTrackFactory* trackFactory, TrackHolders& outTracks, Tags* tags,
        std::optional<LibFileFormats::AcidizerTags>& outAcidTags) override;
    wxInt32 GetStreamCount() override;
    const TranslatableStrings& GetStreamInfo() override;
    void SetStreamUsage(wxInt32 StreamID, bool Use) override;

private:
    TranslatableStrings mStreamInfo;
    int mNumChannels;
    uint32_t mSampleRate;
    int mBitsPerSample;
    int mBytesPerSample;
    int64_t mNumSamples;
    // Fixed-point decoder state. Zero-initialised once per file and carried across
    // Import()'s block reads, so the integrator does not restart at every block boundary.
    T_CVSD_MAIN_STRUCT mDecoderParams {};
    sampleFormat mFormat;
    std::unique_ptr<wxFFile> wxCVSDFile;
};

#define DESC XO("CVSD files")

static const auto exts = {
  wxT("cvsd"), wxT("cvsdm")
};

CVSDImportPlugin::CVSDImportPlugin()
    :  ImportPlugin(FileExtensions(exts.begin(), exts.end()))
{
}

TranslatableString CVSDImportPlugin::GetPluginFormatDescription()
{
    return DESC;
}

wxString CVSDImportPlugin::GetPluginStringID()
{
    // Todo: we are not using any library
    return wxT("cvsd");
}

std::unique_ptr<ImportFileHandle> CVSDImportPlugin::Open(const FilePath& Filename, AudacityProject*) {
    char errMessage[100]; // To hold possible error message

    auto handle = std::make_unique<CVSDImportFileHandle>(Filename);

    return std::move(handle);
}

CVSDImportFileHandle::CVSDImportFileHandle(const FilePath& filename) :
    ImportFileHandleEx(filename), mBytesPerSample(0),
    wxCVSDFile(std::make_unique<wxFFile>(filename, wxT("rb")))
{
    wxCVSDFile->SeekEnd(0);
    // Todo check if it's indeed int64_t
    int64_t fileSizeBytes = wxCVSDFile->Tell();
    wxLogDebug(wxT("File size: %lld"), fileSizeBytes);
    wxCVSDFile->Seek(0); // Reset to start of file

    // 1->1 mapping, CVSD
    mNumSamples = fileSizeBytes * 8;
    mBitsPerSample = 1;
    mFormat = int16Sample;
    mSampleRate = 64000;
    // CVSD is always mono
    mNumChannels = 1;
}

CVSDImportFileHandle::~CVSDImportFileHandle()
{
    if (wxCVSDFile && wxCVSDFile->IsOpened())
        wxCVSDFile->Close();
}

TranslatableString CVSDImportFileHandle::GetFileDescription() {
    return DESC;
}

double CVSDImportFileHandle::GetDuration() const {
    if (mSampleRate <= 0 || mNumSamples <= 0) {
        return 0.0;
    }
    double const duration = static_cast<double>(mNumSamples) / mSampleRate;

    return duration;
}

int CVSDImportFileHandle::GetRequiredTrackCount() const
{
    return ImportUtils::RequiredTrackCountFromChannels(mNumChannels);
}

ImportFileHandle::ByteCount CVSDImportFileHandle::GetFileUncompressedBytes()
{
    return wxCVSDFile->Length();
}

void CVSDImportFileHandle::Import(
        ImportProgressListener& progressListener, WaveTrackFactory* trackFactory, TrackHolders& outTracks, Tags* tags,
        std::optional<LibFileFormats::AcidizerTags>& outAcidTags)
{
    BeginImport();

    outTracks.clear();

    auto tracks = trackFactory->Create(mNumChannels, mFormat, mSampleRate);
    const size_t SAMPLES_TO_READ = (tracks->GetMaxBlockSize());
    int64_t totalSamplesRead = 0;
    {
        const size_t bytesToRead = (mNumChannels * SAMPLES_TO_READ)/8;
        ArrayOf<uint8_t> cvsdBuffer { bytesToRead };
        ArrayOf<int16_t> int16Buffer { bytesToRead*8 };

        while (!IsCancelled() && !IsStopped())
        {
            const size_t bytesRead = wxCVSDFile->Read(cvsdBuffer.get(), bytesToRead);
            if (bytesRead == 0) {
                break;
            }

            const size_t samplesRead = bytesRead * 8;
            cvsd_decode(int16Buffer.get(), cvsdBuffer.get(), samplesRead, mDecoderParams);

            ImportUtils::ForEachChannel(*tracks, [&](auto& channel)
            {
                channel.AppendBuffer(
                        reinterpret_cast<constSamplePtr>(int16Buffer.get()),
                        mFormat,
                        samplesRead,
                        mNumChannels,
                        mFormat
                        );
            });

            totalSamplesRead += samplesRead;
        }
    }

    if (IsCancelled()) {
        progressListener.OnImportResult(ImportProgressListener::ImportResult::Cancelled);
        return;
    }

    if (totalSamplesRead < mNumSamples && !IsStopped()) {
        progressListener.OnImportResult(ImportProgressListener::ImportResult::Error);
        return;
    }

    std::vector<std::shared_ptr<WaveTrack>> outTrack;
    outTrack.push_back(tracks);
    ImportUtils::FinalizeImport(outTracks, outTrack);

    progressListener.OnImportResult(IsStopped()
                                    ? ImportProgressListener::ImportResult::Stopped
                                    : ImportProgressListener::ImportResult::Success);
}

wxInt32 CVSDImportFileHandle::GetStreamCount()
{
    return 1;
}

const TranslatableStrings& CVSDImportFileHandle::GetStreamInfo()
{
    static TranslatableStrings empty;
    return empty;
}

void CVSDImportFileHandle::SetStreamUsage(wxInt32 WXUNUSED(StreamID), bool WXUNUSED(Use))
{
}
