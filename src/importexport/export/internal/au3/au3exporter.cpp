/*
* Audacity: A Digital Audio Editor
*/

#include "au3exporter.h"
#include "au3exportparameters.h"

#include <algorithm>
#include <filesystem>
#include <optional>
#include <system_error>
#include <utility>

#include <QFile>
#include <QFileInfo>

#include <wx/file.h>

#include "framework/global/async/asyncable.h"

#include "au3-files/FileException.h"
#include "au3-import-export/ExportPluginHelpers.h"
#include "au3-import-export/ExportPluginRegistry.h"
#include "au3-import-export/ExportUtils.h"
#include "au3-mixer/MixerOptions.h"
#include "au3-project-rate/ProjectRate.h"
#include "au3-tags/Tags.h"
#include "au3-track/Track.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-strings/TranslatableString.h"

#include "RegisterExportPlugins.h"
#include "mod-ffmpeg/FFmpegDefines.h"

#include "au3wrap/au3types.h"
#include "au3wrap/internal/progressdialog.h"
#include "au3wrap/internal/wxtypes_convert.h"
#include "importexport/export/exportutils.h"
#include "trackedit/itrackeditproject.h"

#include "translation.h"

using namespace au::au3;
using namespace au::importexport;

namespace {
ExportPlugin* formatPlugin(const std::string& format)
{
    for (auto [plugin, formatIndex] : ExportPluginRegistry::Get()) {
        if (plugin->GetFormatInfo(formatIndex).description.msgid().toStdString() == format) {
            return plugin;
        }
    }

    return nullptr;
}

double exportedTracksSampleRate(const TrackList& trackList, bool selectedOnly)
{
    double rate = 0.0;
    for (const WaveTrack* track : ExportUtils::FindExportWaveTracks(trackList, selectedOnly)) {
        rate = std::max(rate, track->GetRate());
    }
    return rate;
}

std::vector<bool> prepareChannelMask(TrackList& trackList, bool selectedOnly)
{
    const auto tracks = trackList.Any<WaveTrack>();
    const bool anySolo = !(tracks + &WaveTrack::GetSolo).empty();
    std::vector<bool> channelMask(
        tracks.sum([](const auto track) { return track->NChannels(); }),
        false);
    unsigned trackIndex = 0;
    for (const auto track : tracks) {
        const bool audible = anySolo ? track->GetSolo() : !track->GetMute();
        const bool exported = audible && (!selectedOnly || track->GetSelected());
        for (unsigned i = 0; i < track->NChannels(); ++i) {
            channelMask[trackIndex++] = exported;
        }
    }

    return channelMask;
}

class ExclusiveTrackSelection
{
public:
    ExclusiveTrackSelection(TrackList& tracks, const Track* selectedTrack)
    {
        for (Track* track : tracks) {
            m_previous.emplace_back(track, track->GetSelected());
            track->SetSelected(track == selectedTrack);
        }
    }

    ~ExclusiveTrackSelection()
    {
        for (const auto& [track, selected] : m_previous) {
            track->SetSelected(selected);
        }
    }

private:
    std::vector<std::pair<Track*, bool> > m_previous;
};

//! Creates a file to export to if the target exists, because the old file has to stay until the new one is complete.
//! Returns nothing if the export has to write straight to the target
std::optional<wxFileName> createTemporaryFile(const wxFileName& target, double maxSize)
{
    // Replacing a read-only file, a link, or a WavPack file with a correction file (.wvc) is not the same as writing to it
    const QFileInfo oldInfo(wxToString(target.GetFullPath()).toQString());
    if (!target.FileExists() || !target.IsFileWritable() || oldInfo.isSymLink() || ::wxFileExists(target.GetFullPath() + wxT("c"))) {
        return std::nullopt;
    }

    // There may be room for the new file only in place of the old one
    std::error_code error;
    const auto space = std::filesystem::space(oldInfo.filesystemPath(), error);
    if (error || space.available < maxSize) {
        return std::nullopt;
    }

    // Keep the extension, FFmpeg takes it into account
    wxFileName temporary = target;
    for (int i = 0; temporary.FileExists() || ::wxFileExists(temporary.GetFullPath() + wxT("c")); ++i) {
        temporary.SetName(target.GetName() + wxString::Format(wxT(".tmp%d"), i));
    }

    // Others may not be allowed to read the old file, so they can't read this one either
    constexpr bool overwrite = false;
    if (!wxFile().Create(temporary.GetFullPath(), overwrite, wxS_IRUSR | wxS_IWUSR)) {
        return std::nullopt;
    }

    // Replacing the old file must not change its owner
    const QFileInfo newInfo(wxToString(temporary.GetFullPath()).toQString());
    if (oldInfo.ownerId() != newInfo.ownerId() || oldInfo.groupId() != newInfo.groupId()) {
        ::wxRemoveFile(temporary.GetFullPath());
        return std::nullopt;
    }

    return temporary;
}

//! Puts the new file in place of the old one
void replaceFile(const wxFileName& temporary, const wxFileName& target)
{
    const QFileInfo oldInfo(wxToString(target.GetFullPath()).toQString());
    const QFileInfo newInfo(wxToString(temporary.GetFullPath()).toQString());
    if (oldInfo.exists()) {
        QFile::setPermissions(newInfo.filePath(), oldInfo.permissions());
    }

    // Windows doesn't rename over a file that another program has open. Then wxRenameFile copies the contents
    std::error_code error;
    std::filesystem::rename(newInfo.filesystemFilePath(), oldInfo.filesystemFilePath(), error);
    if (error && !::wxRenameFile(temporary.GetFullPath(), target.GetFullPath())) {
        //: %1 is the original file path, %2 is the file name it was being renamed to
        const auto message = ::TranslatableString("files", "Audacity successfully wrote a file in %1 but failed to rename it as %2.")
                             .arg(temporary.GetFullPath(), target.GetFullName());
        throw ExportException(message.Translation());
    }

    // WavPack may have written a correction file
    if (::wxFileExists(temporary.GetFullPath() + wxT("c"))) {
        replaceFile(temporary.GetFullPath() + wxT("c"), target.GetFullPath() + wxT("c"));
    }
}
}

class ProgressDelegate : public ExportProcessorDelegate, public muse::async::Asyncable
{
    muse::ProgressPtr m_progress;
    std::atomic<bool> m_cancelled { false };
public:
    ProgressDelegate(muse::ProgressPtr progress)
        : m_progress(progress)
    {
        m_progress->canceled().onNotify(this, [this] { m_cancelled = true; });
    }

    bool IsCancelled() const override { return m_cancelled; }
    bool IsStopped()   const override { return false; }
    void SetStatusString(const ::TranslatableString&) override {}
    void OnProgress(double) override {}
};

class DialogExportProgressDelegate : public ExportProcessorDelegate
{
    const muse::modularity::ContextPtr mContext;
    std::atomic<bool> mCancelled { false };
    std::atomic<bool> mStopped { false };
    std::atomic<double> mProgress {};

    TranslatableString mStatus;

    std::unique_ptr<au::au3::ProgressDialog> mProgressDialog;
public:
    explicit DialogExportProgressDelegate(const muse::modularity::ContextPtr& context)
        : mContext(context) {}

    bool IsCancelled() const override
    {
        return mCancelled;
    }

    bool IsStopped() const override
    {
        return mStopped;
    }

    void SetStatusString(const ::TranslatableString& str) override
    {
        mStatus = str;
    }

    void OnProgress(double progress) override
    {
        mProgress = progress;
    }

    void UpdateUI()
    {
        constexpr long long ProgressSteps = 1000ul;

        if (!mProgressDialog) {
            //: Title of the export progress dialog
            mProgressDialog = std::make_unique<au::au3::ProgressDialog>(mContext, ::TranslatableString("import-export", "Export"));
        }
        mProgressDialog->SetMessage(mStatus);

        const auto result = mProgressDialog->Poll(mProgress * ProgressSteps, ProgressSteps);

        if (result == BasicUI::ProgressResult::Cancelled) {
            if (!mStopped) {
                mCancelled = true;
            }
        } else if (result == BasicUI::ProgressResult::Stopped) {
            if (!mCancelled) {
                mStopped = true;
            }
        }
    }
};

void Au3Exporter::init()
{
    RegisterExportPlugins();
    ExportPluginRegistry::Get().Initialize();
}

muse::Ret Au3Exporter::prepareFormat(const Options& options)
{
    const std::string formatName = options.count(OptionKey::Format)
                                   ? options.at(OptionKey::Format).toString()
                                   : exportConfiguration()->currentFormat();
    const int exportSampleRate = options.count(OptionKey::ExportSampleRate)
                                 ? options.at(OptionKey::ExportSampleRate).toInt()
                                 : exportConfiguration()->exportSampleRate();

    ExportParameters parameters;
    if (options.count(OptionKey::Parameters)) {
        for (const auto& entryVal : options.at(OptionKey::Parameters).toList()) {
            const auto& m = entryVal.toMap();
            const int id = m.at("id").toInt();
            const auto& valueVal = m.at("value");
            OptionValue value;
            switch (valueVal.type()) {
            case muse::Val::Type::Bool:
                value = valueVal.toBool();
                break;
            case muse::Val::Type::Int:
                value = valueVal.toInt();
                break;
            case muse::Val::Type::Double:
                value = valueVal.toDouble();
                break;
            case muse::Val::Type::String:
                value = valueVal.toString();
                break;
            default: break;
            }
            parameters.emplace_back(id, value);
        }
    } else {
        const int fmt = formatIndex(formatName);
        const ExportPlugin* plugin = formatPlugin(formatName);
        if (plugin) {
            auto editor = plugin->CreateOptionsEditor(fmt, nullptr);
            editor->Load(*gPrefs);
            for (const auto& [id, val] : ExportUtils::ParametersFromEditor(*editor)) {
                parameters.emplace_back(id, std::visit([](auto v) -> OptionValue { return v; }, val));
            }
        }
    }

    const int formatIdx = formatIndex(formatName);
    if (formatIdx == -1) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }
    m_format = formatIdx;

    m_plugin = formatPlugin(formatName);
    if (!m_plugin) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    m_parameters.clear();
    for (const auto& [id, val] : parameters) {
        m_parameters.emplace_back(id, std::visit([](auto v) -> ExportValue { return v; }, val));
    }

    m_sampleRate = exportSampleRate;

    return muse::make_ok();
}

std::string Au3Exporter::formatExtension(const Options& options) const
{
    const std::string formatName = options.count(OptionKey::Format)
                                   ? options.at(OptionKey::Format).toString()
                                   : exportConfiguration()->currentFormat();
    const std::vector<std::string> extensions = formatExtensions(formatName);
    return extensions.empty() ? std::string() : extensions.front();
}

muse::Ret Au3Exporter::runExport(Au3Project& project, const wxFileName& wxfilename, muse::ProgressPtr progress)
{
    try {
        // Samples take 64 bits at most. FFmpeg may raise a low sample rate to 48 kHz, and its custom export has one of its own.
        // The rest is for the header and the tags
        const double ffmpegSampleRate = ExportPluginHelpers::GetParameterValue(m_parameters, FESampleRateID, 0);
        const double maxSize = (m_t1 - m_t0) * std::max({ m_sampleRate, ffmpegSampleRate, 48000. }) * m_numChannels * sizeof(double) + 1e6;
        const std::optional<wxFileName> temporary = createTemporaryFile(wxfilename, maxSize);
        const wxFileName& actualFilename = temporary ? *temporary : wxfilename;

        auto processor = m_plugin->CreateProcessor(m_format);
        bool removeFile = temporary.has_value(); // Not the target: if the exporter can't open it, it is still intact
        auto cleanup = finally([&] {
            processor.reset(); // Windows doesn't remove open files
            if (removeFile) {
                ::wxRemoveFile(actualFilename.GetFullPath());
                // WavPack may have written a correction file
                if (temporary && ::wxFileExists(temporary->GetFullPath() + wxT("c"))) {
                    ::wxRemoveFile(temporary->GetFullPath() + wxT("c"));
                }
            }
        });

        if (!processor->Initialize(project,
                                   m_parameters,
                                   actualFilename.GetFullPath(),
                                   m_t0, m_t1, m_selectedOnly,
                                   m_sampleRate, m_numChannels,
                                   m_mixerSpec,
                                   m_tags)) {
            return muse::make_ret(muse::Ret::Code::InternalError);
        }
        removeFile = true;

        auto exportTask = ExportTask([&processor](ExportProcessorDelegate& delegate) {
            return processor->Process(delegate);
        });

        auto f = exportTask.get_future();
        ExportResult result = ExportResult::Error;

        if (progress) {
            ProgressDelegate delegate(progress);
            std::thread(std::move(exportTask), std::ref(delegate)).detach();
            while (f.wait_for(std::chrono::milliseconds(50)) != std::future_status::ready) {}
            result = f.get();
        } else {
            DialogExportProgressDelegate delegate(iocContext());
            std::thread(std::move(exportTask), std::ref(delegate)).detach();
            while (f.wait_for(std::chrono::milliseconds(50)) != std::future_status::ready) {
                delegate.UpdateUI();
            }
            result = f.get();
        }

        if (result == ExportResult::Success || result == ExportResult::Stopped) {
            processor.reset();
            removeFile = false;
            if (temporary) {
                replaceFile(*temporary, wxfilename);
            }
        }

        if (result == ExportResult::Cancelled || result == ExportResult::Stopped) {
            return muse::make_ret(muse::Ret::Code::Cancel);
        }

        if (result != ExportResult::Success) {
            return muse::make_ret(muse::Ret::Code::InternalError);
        }
    } catch (const ExportException& e) {
        return muse::make_ret(muse::Ret::Code::InternalError, wxToStdString(e.What()));
    } catch (const ExportErrorException& e) {
        return muse::make_ret(muse::Ret::Code::InternalError, wxToStdString(e.GetMessage().Translation()));
    } catch (const ExportDiskFullError& e) {
        return muse::make_ret(muse::Ret::Code::InternalError,
                              wxToStdString(FileException::WriteFailureMessage(e.GetFileName()).Translation()));
    }

    return muse::make_ret(muse::Ret::Code::Ok);
}

muse::Ret Au3Exporter::prepareMix(Au3Project& project, const Options& options)
{
    const int exportChannelsType = options.count(OptionKey::ExportChannelsType)
                                   ? options.at(OptionKey::ExportChannelsType).toInt()
                                   : exportConfiguration()->exportChannelsType();
    const int exportChannels = options.count(OptionKey::ExportChannels)
                               ? options.at(OptionKey::ExportChannels).toInt()
                               : exportConfiguration()->exportChannels();
    const muse::Val exportCustomChannelMapping = options.count(OptionKey::ExportCustomChannelMapping)
                                                 ? options.at(OptionKey::ExportCustomChannelMapping)
                                                 : exportConfiguration()->exportCustomChannelMapping();

    const auto exportedTracks = ExportUtils::FindExportWaveTracks(TrackList::Get(project), m_selectedOnly);
    if (exportedTracks.empty()) {
        //! NOTE: All selected audio is muted
        return muse::make_ret(muse::Ret::Code::InternalError, muse::trc("export", "All selected audio is muted"));
    }

    int inputChannelsCount = 0;
    for (const auto& exportedTrack : exportedTracks) {
        inputChannelsCount += exportedTrack->NChannels();
    }

    m_downMix = std::make_unique<MixerOptions::Downmix>(inputChannelsCount, exportChannels);
    m_mixerSpec = nullptr;
    if (ExportChannelsPref::ExportChannels(exportChannelsType) == ExportChannelsPref::ExportChannels::MONO) {
        m_numChannels = 1;
    } else if (ExportChannelsPref::ExportChannels(exportChannelsType)
               == ExportChannelsPref::ExportChannels::STEREO) {
        m_numChannels = 2;
    } else {
        //Figure out the final channel mapping: mixer dialog shows
        //all tracks regardless of their mute/solo state, but
        //muted channels should not be present in exported file -
        //apply channel mask to exclude them
        auto& trackList = TrackList::Get(project);
        auto channelMask = prepareChannelMask(trackList, m_selectedOnly);
        m_downMix = std::make_unique<MixerOptions::Downmix>(*m_downMix, channelMask);
        m_mixerSpec = m_downMix.get();

        const std::vector<std::vector<bool> > matrix = utils::valToMatrix(exportCustomChannelMapping);
        m_numChannels = exportChannels;

        for (int in = 0; in < inputChannelsCount; ++in) {
            for (unsigned int out = 0; out < m_numChannels; ++out) {
                m_mixerSpec->mMap[in][out] = false;
            }
        }

        const int rows = std::min(inputChannelsCount, static_cast<int>(matrix.size()));
        for (int in = 0; in < rows; ++in) {
            const int cols = std::min(static_cast<int>(m_numChannels), static_cast<int>(matrix[in].size()));
            for (int out = 0; out < cols; ++out) {
                if (matrix[in][out]) {
                    m_mixerSpec->mMap[in][out] = true;
                }
            }
        }
    }

    return muse::make_ok();
}

muse::Ret Au3Exporter::exportData(const muse::io::path_t& path, const Options& options, muse::ProgressPtr progress,
                                  au::project::IAudacityProjectPtr project)
{
    auto exportProject = project ? project : globalContext()->currentProject();
    IF_ASSERT_FAILED(exportProject) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    Au3Project* au3Project = reinterpret_cast<Au3Project*>(exportProject->au3ProjectPtr());
    IF_ASSERT_FAILED(au3Project) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    const muse::Ret prepared = prepareFormat(options);
    if (!prepared) {
        return prepared;
    }

    const ExportProcessType processType = options.count(OptionKey::ProcessType)
                                          ? options.at(OptionKey::ProcessType).toEnum<ExportProcessType>()
                                          : exportConfiguration()->processType();
    m_selectedOnly = false;
    // TODO: implement other ExportProcessType's selections
    if (processType == ExportProcessType::SELECTED_AUDIO) {
        m_t0
            = !selectionController()->timeSelectionIsEmpty() ? selectionController()->dataSelectedStartTime()
              : selectionController()->leftMostSelectedClipStartTime().value_or(0.0);
        m_t1
            = !selectionController()->timeSelectionIsEmpty() ? selectionController()->dataSelectedEndTime()
              : selectionController()->rightMostSelectedClipEndTime().value_or(0.0);
        m_selectedOnly = true;
    } else if (processType == ExportProcessType::AUDIO_IN_LOOP_REGION) {
        auto region = playbackController()->loopRegion();
        m_t0 = region.start;
        m_t1 = region.end;
    } else {
        m_t0 = 0.0;
        const auto exportedTracks = ExportUtils::FindExportWaveTracks(TrackList::Get(*au3Project), false);
        m_t1 = !exportedTracks.empty() ? exportedTracks.max(&Track::GetEndTime)
               : exportProject->trackeditProject()->totalTime().to_double();
        if (m_t1 <= m_t0) {
            return muse::make_ret(muse::Ret::Code::InternalError, muse::trc("export", "There is no audio to export"));
        }
    }

    if (m_sampleRate <= 0) {
        m_sampleRate = exportedTracksSampleRate(TrackList::Get(*au3Project), m_selectedOnly);
    }

    m_tags = &Tags::Get(*au3Project);

    const muse::Ret mixed = prepareMix(*au3Project, options);
    if (!mixed) {
        return mixed;
    }

    if (exportConfiguration()->trimBlankSpace()) {
        const auto exportedTracks = ExportUtils::FindExportWaveTracks(TrackList::Get(*au3Project), m_selectedOnly);
        const double firstClipStart = exportedTracks.min(&Track::GetStartTime);
        if (firstClipStart > m_t0 && firstClipStart < m_t1) {
            m_t0 = firstClipStart;
        }
    }

    return runExport(*au3Project, wxFromPath(path), progress);
}

std::vector<Au3Exporter::SeparateFile> Au3Exporter::trackFiles(Au3Project& project, const std::string& prefix,
                                                               bool includeNumbers) const
{
    const bool trimBlankSpace = exportConfiguration()->trimBlankSpace();

    auto& tracks = TrackList::Get(project);
    const bool anySolo = !(tracks.Any<const WaveTrack>() + &WaveTrack::GetSolo).empty();
    auto waveTracks = tracks.Any<WaveTrack>() - (anySolo ? &WaveTrack::GetNotSolo : &WaveTrack::GetMute);

    std::vector<SeparateFile> files;
    shared::UniqueFileNames usedNames;
    int number = 1;
    for (WaveTrack* track : waveTracks) {
        if (track->IsEmpty()) {
            continue;
        }

        SeparateFile file;
        file.track = track;
        file.number = number;
        const std::string title = wxToStdString(track->GetName());
        file.title = title.empty() ? muse::trc("export", "untitled") : title;
        file.t0 = trimBlankSpace ? track->GetStartTime() : 0.0;
        file.t1 = track->GetEndTime();
        file.name = utils::makeFileName(prefix, includeNumbers ? std::optional<int>(number) : std::nullopt, file.title, usedNames);

        files.push_back(std::move(file));
        ++number;
    }

    return files;
}

std::vector<Au3Exporter::SeparateFile> Au3Exporter::labelFiles(Au3Project& project, const std::string& prefix, bool includeNumbers,
                                                               bool includeAudioBeforeFirstLabel) const
{
    const trackedit::ITrackeditProjectPtr trackeditProject = globalContext()->currentTrackeditProject();
    if (!trackeditProject) {
        return {};
    }

    trackedit::Labels labels;
    for (const trackedit::Track& track : trackeditProject->trackList()) {
        if (track.type != trackedit::TrackType::Label) {
            continue;
        }

        const auto trackLabels = trackeditProject->labelList(track.id);
        labels.assign(trackLabels.begin(), trackLabels.end());
        break;
    }

    std::sort(labels.begin(), labels.end(), [](const trackedit::Label& a, const trackedit::Label& b) {
        return a.startTime < b.startTime;
    });

    std::vector<utils::TimeRange> labelRanges;
    labelRanges.reserve(labels.size());
    for (const trackedit::Label& label : labels) {
        labelRanges.push_back({ label.startTime, label.endTime });
    }
    const std::vector<utils::TimeRange> ranges = utils::labelExportRanges(labelRanges, trackeditProject->totalTime().to_double());

    std::vector<SeparateFile> files;
    shared::UniqueFileNames usedNames;

    if (includeAudioBeforeFirstLabel && !labels.empty()) {
        double start = 0.0;
        if (exportConfiguration()->trimBlankSpace()) {
            const auto exportedTracks = ExportUtils::FindExportWaveTracks(TrackList::Get(project), false);
            if (!exportedTracks.empty()) {
                start = std::max(0.0, exportedTracks.min(&Track::GetStartTime));
            }
        }

        const double end = labels.front().startTime;
        if (start < end) {
            SeparateFile file;
            file.number = 0;
            file.title = muse::io::completeBasename(globalContext()->currentProject()->displayName()).toStdString();
            file.t0 = start;
            file.t1 = end;
            file.name = utils::makeFileName(prefix, includeNumbers ? std::optional<int>(0) : std::nullopt, file.title, usedNames);

            files.push_back(std::move(file));
        }
    }

    int number = 1;
    for (size_t i = 0; i < labels.size(); ++i) {
        if (ranges[i].end <= ranges[i].start) {
            continue;
        }

        SeparateFile file;
        file.number = number;
        const std::string title = labels[i].title.toStdString();
        file.title = title.empty() ? muse::trc("export", "untitled") : title;
        file.t0 = ranges[i].start;
        file.t1 = ranges[i].end;
        file.name = utils::makeFileName(prefix, includeNumbers ? std::optional<int>(number) : std::nullopt, file.title, usedNames);

        files.push_back(std::move(file));
        ++number;
    }

    return files;
}

muse::Ret Au3Exporter::prepareSeparateFiles(const Options& options)
{
    m_separateFiles.clear();
    m_separateFilesOptions = options;

    const auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    Au3Project* au3Project = reinterpret_cast<Au3Project*>(project->au3ProjectPtr());
    IF_ASSERT_FAILED(au3Project) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    const ExportProcessType processType = options.count(OptionKey::ProcessType)
                                          ? options.at(OptionKey::ProcessType).toEnum<ExportProcessType>()
                                          : exportConfiguration()->processType();
    const std::string prefix = options.count(OptionKey::FileNamePrefix)
                               ? options.at(OptionKey::FileNamePrefix).toString()
                               : std::string();
    const bool includeNumbers = options.count(OptionKey::IncludeNumbers)
                                ? options.at(OptionKey::IncludeNumbers).toBool()
                                : exportConfiguration()->includeNumbers();

    if (processType == ExportProcessType::EACH_LABEL_AS_SEPARATE_AUDIO_FILE) {
        const bool includeAudioBeforeFirstLabel = options.count(OptionKey::IncludeAudioBeforeFirstLabel)
                                                  ? options.at(OptionKey::IncludeAudioBeforeFirstLabel).toBool()
                                                  : exportConfiguration()->includeAudioBeforeFirstLabel();
        m_separateFiles = labelFiles(*au3Project, prefix, includeNumbers, includeAudioBeforeFirstLabel);
        if (m_separateFiles.empty()) {
            return muse::make_ret(muse::Ret::Code::InternalError, muse::trc("export", "No labels to export."));
        }
    } else {
        m_separateFiles = trackFiles(*au3Project, prefix, includeNumbers);
        if (m_separateFiles.empty()) {
            return muse::make_ret(muse::Ret::Code::InternalError, muse::trc("export", "There are no tracks to export"));
        }
    }

    return muse::make_ok();
}

std::vector<std::string> Au3Exporter::separateFileNames() const
{
    const std::string extension = formatExtension(m_separateFilesOptions);
    std::vector<std::string> names;
    names.reserve(m_separateFiles.size());
    for (const SeparateFile& file : m_separateFiles) {
        names.push_back(extension.empty() ? file.name : file.name + "." + extension);
    }

    return names;
}

muse::Ret Au3Exporter::exportSeparateFiles(const muse::io::path_t& directory, muse::ProgressPtr progress)
{
    const std::vector<SeparateFile> files = std::exchange(m_separateFiles, {});
    const Options options = std::exchange(m_separateFilesOptions, {});
    IF_ASSERT_FAILED(!files.empty()) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    const auto exportProject = globalContext()->currentProject();
    IF_ASSERT_FAILED(exportProject) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    Au3Project* au3Project = reinterpret_cast<Au3Project*>(exportProject->au3ProjectPtr());
    IF_ASSERT_FAILED(au3Project) {
        return muse::make_ret(muse::Ret::Code::InternalError);
    }

    const muse::Ret prepared = prepareFormat(options);
    if (!prepared) {
        return prepared;
    }

    const ExportProcessType processType = options.count(OptionKey::ProcessType)
                                          ? options.at(OptionKey::ProcessType).toEnum<ExportProcessType>()
                                          : exportConfiguration()->processType();
    const bool byLabels = processType == ExportProcessType::EACH_LABEL_AS_SEPARATE_AUDIO_FILE;

    const auto exportChannelsType = ExportChannelsPref::ExportChannels(options.count(OptionKey::ExportChannelsType)
                                                                       ? options.at(OptionKey::ExportChannelsType).toInt()
                                                                       : exportConfiguration()->exportChannelsType());
    const std::string extension = formatExtension(options);
    const Tags& projectTags = Tags::Get(*au3Project);
    auto& tracks = TrackList::Get(*au3Project);

    if (m_sampleRate <= 0) {
        m_sampleRate = exportedTracksSampleRate(tracks, false);
    }

    if (byLabels) {
        m_selectedOnly = false;
        const muse::Ret mixed = prepareMix(*au3Project, options);
        if (!mixed) {
            return mixed;
        }
    } else {
        m_selectedOnly = true;
        m_mixerSpec = nullptr;
    }

    for (const SeparateFile& file : files) {
        std::optional<ExclusiveTrackSelection> selection;
        if (file.track) {
            selection.emplace(tracks, file.track);

            switch (exportChannelsType) {
            case ExportChannelsPref::ExportChannels::MONO:
                m_numChannels = 1;
                break;
            case ExportChannelsPref::ExportChannels::STEREO:
                m_numChannels = 2;
                break;
            default:
                m_numChannels = file.track->NChannels();
                break;
            }
        }

        m_t0 = file.t0;
        m_t1 = file.t1;

        Tags tags = projectTags;
        tags.SetTag(TAG_TITLE, wxFromStdString(file.title));
        tags.SetTag(TAG_TRACK, wxString::Format(wxT("%d"), file.number));
        m_tags = &tags;

        muse::io::path_t path = directory.appendingComponent(file.name);
        if (!extension.empty()) {
            path = path.appendingSuffix(extension);
        }

        const muse::Ret ret = runExport(*au3Project, wxFromPath(path), progress);
        m_tags = nullptr;
        if (!ret) {
            return ret;
        }
    }

    return muse::make_ok();
}

std::vector<std::string> Au3Exporter::formatsList() const
{
    std::vector<std::string> formatsList;
    for (auto [plugin, formatIndex] : ExportPluginRegistry::Get()) {
        formatsList.push_back(plugin->GetFormatInfo(formatIndex).description.msgid().toStdString());
    }

    return formatsList;
}

int Au3Exporter::formatIndex(const std::string& format) const
{
    for (auto [plugin, formatIndex] : ExportPluginRegistry::Get()) {
        if (plugin->GetFormatInfo(formatIndex).description.msgid().toStdString() == format) {
            return formatIndex;
        }
    }

    return -1;
}

std::vector<std::string> Au3Exporter::formatExtensions(const std::string& format) const
{
    for (auto [plugin, formatIndex] : ExportPluginRegistry::Get()) {
        if (plugin->GetFormatInfo(formatIndex).description.msgid().toStdString() == format) {
            auto extensions = plugin->GetFormatInfo(formatIndex).extensions;
            if (!extensions.empty()) {
                std::vector<std::string> result;
                for (const auto& ext : extensions) {
                    result.push_back(ext.ToStdString());
                }
                return result;
            }
        }
    }

    return {};
}

std::vector<std::string> Au3Exporter::cloudPreferredAudioFormats(bool preferLossless) const
{
    const auto& registry = ExportPluginRegistry::Get();

    std::vector<std::string> result;
    for (const auto& mimeType : cloudConfiguration()->preferredAudioFormats(preferLossless)) {
        for (auto [plugin, formatIndex] : registry) {
            for (const auto& mime : plugin->GetMimeTypes(formatIndex)) {
                if (mime == mimeType) {
                    result.push_back(plugin->GetFormatInfo(formatIndex).description.msgid().toStdString());
                    break;
                }
            }
        }
    }

    if (result.empty()) {
        // Fallback to all formats if no preferred formats are found
        for (auto [plugin, formatIndex] : registry) {
            result.push_back(plugin->GetFormatInfo(formatIndex).description.msgid().toStdString());
        }
    }

    return result;
}

ExportParameters Au3Exporter::cloudExportParameters(const std::string& format) const
{
    const ExportPlugin* plugin = nullptr;
    int fmt = -1;

    for (auto [p, formatIndex] : ExportPluginRegistry::Get()) {
        if (p->GetFormatInfo(formatIndex).description.msgid().toStdString() == format) {
            plugin = p;
            fmt = formatIndex;
            break;
        }
    }

    if (!plugin) {
        return {};
    }

    for (const auto& mimeType : plugin->GetMimeTypes(fmt)) {
        auto config = cloudConfiguration()->exportConfig(mimeType);
        ExportProcessor::Parameters au3Params;
        if (plugin->ParseConfig(fmt, config, au3Params)) {
            ExportParameters result;
            for (const auto& [id, val] : au3Params) {
                result.emplace_back(id, std::visit([](auto v) -> OptionValue { return v; }, val));
            }
            return result;
        }
    }

    return {};
}

muse::RetVal<ExportParameters> Au3Exporter::exportParameters(const ExportFormatSettings& settings, int sampleRate) const
{
    return au3ExportParameters(settings, sampleRate);
}

int Au3Exporter::defaultSampleRate(const ExportFormatSettings& settings) const
{
    return au3DefaultSampleRate(settings, projectSampleRate());
}

std::optional<std::vector<int> > Au3Exporter::supportedSampleRates(const ExportFormatSettings& settings) const
{
    return au3SupportedSampleRates(settings);
}

std::optional<std::string> Au3Exporter::optionLabel(const ExportOptionValue& value) const
{
    return au3OptionLabel(value);
}

bool Au3Exporter::isCustomFFmpegExportFormat() const
{
    OptionsEditorUPtr editor = optionsEditor();
    if (!editor) {
        return false;
    }

    return editor->GetName() == "custom_ffmpeg";
}

bool Au3Exporter::hasMetadata() const
{
    std::string format = exportConfiguration()->currentFormat();

    for (auto [plugin, formatIndex] : ExportPluginRegistry::Get()) {
        if (plugin->GetFormatInfo(formatIndex).description.msgid().toStdString() == format) {
            return plugin->GetFormatInfo(formatIndex).canMetaData;
        }
    }

    return false;
}

int Au3Exporter::maxChannels() const
{
    std::string format = exportConfiguration()->currentFormat();

    for (auto [plugin, formatIndex] : ExportPluginRegistry::Get()) {
        if (plugin->GetFormatInfo(formatIndex).description.msgid().toStdString() == format) {
            return plugin->GetFormatInfo(formatIndex).maxChannels;
        }
    }

    return 1;
}

int Au3Exporter::projectSampleRate() const
{
    const auto project = globalContext()->currentProject();
    if (!project) {
        return 0;
    }

    const Au3Project* au3Project = reinterpret_cast<const Au3Project*>(project->au3ProjectPtr());
    return au3Project ? static_cast<int>(ProjectRate::Get(*au3Project).GetRate()) : 0;
}

std::vector<int> Au3Exporter::sampleRateList() const
{
    OptionsEditorUPtr editor = optionsEditor();
    if (!editor) {
        return {};
    }

    return editor->GetSampleRateList();
}

int Au3Exporter::optionsCount() const
{
    OptionsEditorUPtr editor = optionsEditor();
    if (!editor) {
        return 0;
    }

    return editor->GetOptionsCount();
}

std::optional<au::importexport::ExportOption> Au3Exporter::option(int i) const
{
    OptionsEditorUPtr editor = optionsEditor();
    if (!editor) {
        return std::nullopt;
    }

    ::ExportOption opt;

    if (editor->GetOption(i, opt)) {
        std::string title = opt.title.translated().toStdString();
        std::vector<std::string> names;
        for (const auto& name : opt.names) {
            names.push_back(name.translated().toStdString());
        }

        return ExportOption { opt.id,
                              title,
                              opt.flags,
                              opt.values,
                              names };
    }

    return std::nullopt;
}

std::optional<au::importexport::OptionValue> Au3Exporter::value(int id) const
{
    OptionsEditorUPtr editor = optionsEditor();
    if (!editor) {
        return std::nullopt;
    }

    ::ExportValue val;

    if (editor->GetValue(id, val)) {
        return val;
    }

    return std::nullopt;
}

void Au3Exporter::setValue(int id, const OptionValue& value)
{
    OptionsEditorUPtr editor = optionsEditor();
    if (!editor) {
        return;
    }

    ::ExportValue val = value;

    editor->SetValue(id, val);
    editor->Store(*gPrefs);
}

OptionsEditorUPtr Au3Exporter::optionsEditor() const
{
    std::string format = exportConfiguration()->currentFormat();

    for (auto [plugin, formatIndex] : ExportPluginRegistry::Get()) {
        if (plugin->GetFormatInfo(formatIndex).description.msgid().toStdString() == format) {
            auto editor = plugin->CreateOptionsEditor(formatIndex, nullptr);
            if (!editor) {
                LOGE() << "error: failed to create options editor";
                return nullptr;
            }

            editor->Load(*gPrefs);

            return editor;
        }
    }

    return nullptr;
}
