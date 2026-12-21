#include "ExportCVSD.h"

#include <cstdlib>

#include "CVSD.h"
#include "au3-import-export/ExportPluginHelpers.h"
#include "au3-files/FileIO.h"
#include "au3-mixer/Mix.h"
#include "au3-tags/Tags.h"

class ExportOptionCVSDEditor final : public ExportOptionsEditor
{
public:
    ExportOptionCVSDEditor() = default;

    std::string GetName() const override;
    int GetOptionsCount() const override;
    bool GetOption(int, ExportOption& option) const override;
    bool GetValue(ExportOptionID, ExportValue& value) const override;
    bool SetValue(ExportOptionID, const ExportValue& value) override;

    SampleRateList GetSampleRateList() const override;

    void Load(const audacity::BasicSettings& config) override;
    void Store(audacity::BasicSettings& config) const override;

private:
    int mQualityUnscaled = 0;
};

class ExportCVSDProcessor final : public ExportProcessor
{
private:
    T_CVSD_MAIN_STRUCT mEncoderParams {};
    CVSD_BITPACKER mBitPacker {};
    struct {
        std::unique_ptr<FileIO> mfile;
        std::unique_ptr<Mixer> mMixer;
        TranslatableString status;
        double t0;
        double t1;
        size_t max_block_len;
        unsigned channels;
    } context;
public:
    ExportCVSDProcessor() = default;

    ~ExportCVSDProcessor() = default;

    bool Initialize(AudacityProject& project,
     const Parameters& parameters,
     const wxFileNameWrapper& filename,
     double t0, double t1, bool selectedOnly,
     double sampleRate, unsigned channels,
     MixerOptions::Downmix* mixerSpec,
     const Tags* tags) override;

    ExportResult Process(ExportProcessorDelegate& delegate) override;
};

int ExportCVSD::GetFormatCount() const
{
    return 1;
};

FormatInfo ExportCVSD::GetFormatInfo(int) const
{
    return {
        wxT("CVSD"), XO("CVSD Files"), { wxT("cvsd") }, 1, true
    };
};

// Todo: change this
enum : int {
    CLOptionIDCommand = 0,
    CLOptionIDShowOutput
};

const std::vector<ExportOption> CLOptions {
        { CLOptionIDCommand, {}, std::string() },
        { CLOptionIDShowOutput, {}, false }
};

std::string ExportOptionCVSDEditor::GetName() const
{
    return "CVSD";
}

int ExportOptionCVSDEditor::GetOptionsCount() const
{
    return 0;
}

bool ExportOptionCVSDEditor::GetOption(int, ExportOption& option) const
{
    return false;
}

bool ExportOptionCVSDEditor::GetValue(ExportOptionID, ExportValue& value) const
{
    value = mQualityUnscaled;
    return true;
}

bool ExportOptionCVSDEditor::SetValue(ExportOptionID, const ExportValue& value)
{
    if (auto num = std::get_if<int>(&value)) {
        mQualityUnscaled = *num;
        return true;
    }
    return false;
}

ExportOptionCVSDEditor::SampleRateList ExportOptionCVSDEditor::GetSampleRateList() const
{
    return {64000};
}

void ExportOptionCVSDEditor::Load(const audacity::BasicSettings& config)
{
}

void ExportOptionCVSDEditor::Store(audacity::BasicSettings& config) const
{
}


std::unique_ptr<ExportProcessor> ExportCVSD::CreateProcessor(int format) const
{
    return std::make_unique<ExportCVSDProcessor>();
}

bool ExportCVSDProcessor::Initialize(AudacityProject& project,
     const Parameters& parameters,
     const wxFileNameWrapper& filename,
     double t0, double t1, bool selectedOnly,
     double sampleRate, unsigned channels,
     MixerOptions::Downmix* mixerSpec,
     const Tags* tags)
{
    // set the context
    context.status = TranslatableString("import-export", "Exporting the selected audio as CVSD");
    context.mfile = std::make_unique<FileIO>(filename, FileIO::Output);
    context.t0 = t0;
    context.t1 = t1;
    context.channels = 1;
    // sampling rate 64kHz
    context.max_block_len = 64000*1;

    if (!context.mfile->IsOpened()) {
        return false;
    }

    // get the current_config
    const size_t maxBlockLen = context.max_block_len;
    unsigned cvsdNumOfChannels = context.channels;

    // using floatSample because CVSD, math is easier with floats (-1.0 to 1.0)
    context.mMixer = ExportPluginHelpers::CreateMixer(
        project, selectedOnly, t0, t1,
        cvsdNumOfChannels,
        maxBlockLen, true, sampleRate,
        floatSample, mixerSpec);

    return (context.mMixer != nullptr);
};

ExportResult ExportCVSDProcessor::Process(ExportProcessorDelegate& delegate)
{
    delegate.SetStatusString(context.status);
    auto exportResult = ExportResult::Success;
    {
        while (exportResult == ExportResult::Success) {
            // get the number of samples
            auto pcmNumSamples = context.mMixer->Process();
            if (pcmNumSamples == 0 ) {
                context.status = TranslatableString("import-export", "Exporting is done");
                delegate.SetStatusString(context.status);
                break;
            }

            float* pcmBuffer = (float*)context.mMixer->GetBuffer();
            std::vector<int16_t> LinearPCMBuffer = {};

            // convert the sample buffer to Linear 16 bit PCM
            for (int i=0; i<pcmNumSamples; i++)
            {
                const float sample = pcmBuffer[i];
                int16_t linearSample = static_cast<int16_t>(std::clamp(sample * 32768.0f, -32768.0f, 32767.0f));
                LinearPCMBuffer.push_back(linearSample);
            }

            std::vector<uint8_t> EncodeData;
            EncodeData.reserve(pcmNumSamples / 8 + 1);
            cvsd_encode(LinearPCMBuffer.data(), pcmNumSamples, mEncoderParams, mBitPacker, EncodeData);
            if (!EncodeData.empty()) {
                context.mfile->Write(EncodeData.data(), EncodeData.size());
            }

            exportResult = ExportPluginHelpers::UpdateProgress(
                delegate, *context.mMixer, context.t0, context.t1);
        }

        // Emit the trailing partial byte, if the total sample count was not a multiple of 8
        std::vector<uint8_t> FinalByte;
        cvsd_encode_flush(mBitPacker, FinalByte);
        if (!FinalByte.empty()) {
            context.mfile->Write(FinalByte.data(), FinalByte.size());
        }
    }

    if (!context.mfile->Close()) {
        throw ExportErrorException("CVSD: File couldn't be closed");
    }

    return exportResult;
};

std::unique_ptr<ExportOptionsEditor> ExportCVSD::CreateOptionsEditor(int formatIndex, ExportOptionsEditor::Listener* listener) const
{
    return std::make_unique<ExportOptionCVSDEditor>();
}
