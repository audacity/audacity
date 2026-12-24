#include "au3trackeditproject.h"

#include <algorithm>

#include "au3-label-track/LabelTrack.h"
#include "au3-midi-track/MidiTrack.h"
#include "au3-track/Track.h"
#include "au3-wave-track/WaveTrack.h"
#include "au3-time-track/TimeTrack.h"
#include "au3-numeric-formats/ProjectTimeSignature.h"
#include "au3-clip-processing/TempoChange.h"
#include "au3-project-history/UndoManager.h"

#include "au3wrap/iau3project.h"
#include "au3wrap/internal/domconverter.h"
#include "au3wrap/internal/domaccessor.h"
#include "au3wrap/internal/wxtypes_convert.h"

#include "framework/global/log.h"

using namespace muse;
using namespace au::trackedit;
using namespace au::au3;

struct Au3TrackeditProject::Au3Impl
{
    Au3Project* prj = nullptr;
    Au3TrackList* trackList = nullptr;

    // events
    Observer::Subscription tracksSubc;
    bool trackReplacing = false;
    Observer::Subscription projectTimeSignatureSubscription;
};

Au3TrackeditProject::Au3TrackeditProject(const muse::modularity::ContextPtr& ctx, const std::shared_ptr<IAu3Project>& au3project)
    : muse::Contextable(ctx)
{
    m_impl = std::make_shared<Au3Impl>();
    m_impl->prj = reinterpret_cast<Au3Project*>(au3project->au3ProjectPtr());
    m_impl->trackList = &Au3TrackList::Get(*m_impl->prj);
    m_impl->tracksSubc = m_impl->trackList->Subscribe([this](const TrackListEvent& e) {
        onTrackListEvent(e);
    });
    m_impl->projectTimeSignatureSubscription = ProjectTimeSignature::Get(*m_impl->prj).Subscribe(
        [this](const TimeSignatureChangedMessage& event) {
        onProjectTempoChange(
            event.newTempo);

        au::trackedit::TimeSignature trackeditTimeSignature = au::trackedit::TimeSignature { event.newTempo, event.newUpperTimeSignature, event.newLowerTimeSignature };
        m_timeSignatureChanged.send(trackeditTimeSignature);
    });

    updateHasAudioContent();
    updateHasLabels();
}

Au3TrackeditProject::~Au3TrackeditProject()
{
    m_impl->tracksSubc.Reset();
}

bool Au3TrackeditProject::timeTrackFound() const
{
    return TimeTrackDetector::Get(*m_impl->prj).found;
}

std::set<int64_t> Au3TrackeditProject::groupsIdsList() const
{
    std::set<int64_t> groupsList;

    const auto add = [&groupsList](int64_t groupId) {
        if (groupId != -1) {
            groupsList.insert(groupId);
        }
    };

    for (const Au3Track* track : *m_impl->trackList) {
        if (const auto waveTrack = dynamic_cast<const Au3WaveTrack*>(track)) {
            for (const auto& clip : waveTrack->Intervals()) {
                add(clip->GetGroupId());
            }
        } else if (const auto labelTrack = dynamic_cast<const Au3LabelTrack*>(track)) {
            for (const Au3Label& label : labelTrack->GetLabels()) {
                add(label.GetGroupId());
            }
        }
    }

    return groupsList;
}

std::vector<au::trackedit::TrackId> Au3TrackeditProject::trackIdList() const
{
    std::vector<au::trackedit::TrackId> au4trackIds;

    for (const Au3Track* t : *m_impl->trackList) {
        au4trackIds.push_back(t->GetId());
    }

    return au4trackIds;
}

muse::ValCh<bool> Au3TrackeditProject::hasAudioContent() const
{
    return m_hasAudioContent;
}

muse::ValCh<bool> Au3TrackeditProject::hasLabels() const
{
    return m_hasLabels;
}

void Au3TrackeditProject::updateHasAudioContent()
{
    bool has = false;
    for (const Au3WaveTrack* track : m_impl->trackList->Any<const Au3WaveTrack>()) {
        if (!track->IsEmpty()) {
            has = true;
            break;
        }
    }

    setHasAudioContent(has);
}

void Au3TrackeditProject::setHasAudioContent(bool has)
{
    if (m_hasAudioContent.val != has) {
        m_hasAudioContent.set(has);
    }
}

void Au3TrackeditProject::updateHasLabels()
{
    bool has = false;
    for (const Au3LabelTrack* track : m_impl->trackList->Any<const Au3LabelTrack>()) {
        if (track->GetNumLabels() > 0) {
            has = true;
            break;
        }
    }

    setHasLabels(has);
}

void Au3TrackeditProject::setHasLabels(bool has)
{
    if (m_hasLabels.val != has) {
        m_hasLabels.set(has);
    }
}

au::trackedit::TrackList Au3TrackeditProject::trackList() const
{
    au::trackedit::TrackList au4tracks;

    for (const Au3Track* t : *m_impl->trackList) {
        Track au4t = DomConverter::track(t);
        au4tracks.push_back(std::move(au4t));
    }

    return au4tracks;
}

std::optional<au::trackedit::Track> Au3TrackeditProject::track(TrackId trackId) const
{
    std::optional<au::trackedit::Track> toReturn;

    for (const Au3Track* t : *m_impl->trackList) {
        if (t->GetId() == trackId) {
            toReturn = DomConverter::track(t);
        }
    }

    return toReturn;
}

static std::string eventTypeToString(const TrackListEvent& e)
{
    switch (e.mType) {
    case TrackListEvent::SELECTION_CHANGE: return "SELECTION_CHANGE";
    case TrackListEvent::TRACK_DATA_CHANGE: return "TRACK_DATA_CHANGE";
    case TrackListEvent::PERMUTED: return "PERMUTED";
    case TrackListEvent::RESIZING: return "RESIZING";
    case TrackListEvent::ADDITION: return "ADDITION";
    case TrackListEvent::DELETION: return e.mExtra ? "REPLACING" : "DELETION";
    case TrackListEvent::UNDO_REDO_BEGIN: return "UNDO_REDO_BEGIN";
    case TrackListEvent::UNDO_REDO_END: return "UNDO_REDO_END";
    }
}

void Au3TrackeditProject::onTrackListEvent(const TrackListEvent& e)
{
    if (e.mType == TrackListEvent::UNDO_REDO_BEGIN || e.mType == TrackListEvent::UNDO_REDO_END) {
        return;
    }

    TrackId trackId = -1;
    auto track = e.mpTrack.lock();
    if (track) {
        trackId = track->GetId();
    }

    switch (e.mType) {
    case TrackListEvent::DELETION: {
        if (e.mExtra == 1) {
            m_impl->trackReplacing = true;
        } else {
            updateHasAudioContent();
            updateHasLabels();
        }
    } break;
    case TrackListEvent::ADDITION: {
        if (m_impl->trackReplacing) {
            onTrackDataChanged(trackId);
            m_impl->trackReplacing = false;
        }
        updateHasAudioContent();
        updateHasLabels();
    } break;
    default:
        break;
    }
}

void Au3TrackeditProject::onTrackDataChanged(const TrackId& trackId)
{
    auto clipIt = m_clipsChanged.find(trackId);
    if (clipIt != m_clipsChanged.end()) {
        clipIt->second.changed();
    }

    auto labelIt = m_labelsChanged.find(trackId);
    if (labelIt != m_labelsChanged.end()) {
        labelIt->second.changed();
    }

    auto noteIt = m_notesChanged.find(trackId);
    if (noteIt != m_notesChanged.end()) {
        noteIt->second.changed();
    }
}

void Au3TrackeditProject::onProjectTempoChange(double newTempo)
{
    Au3TrackList& tracks = Au3TrackList::Get(*m_impl->prj);
    for (auto track : tracks) {
        DoProjectTempoChange(*track, newTempo);
        TrackId trackId = track->GetId();
        onTrackDataChanged(trackId);
    }
}

au::trackedit::Clips Au3TrackeditProject::getClips(const TrackId& trackId) const
{
    au::trackedit::Clips clips;

    if (const Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(*m_impl->prj, Au3TrackId(trackId))) {
        for (const auto& span : midiTrack->GetClipSpans()) {
            clips.push_back(DomConverter::clip(midiTrack, &span));
        }
        return clips;
    }

    const Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(*m_impl->prj, Au3TrackId(trackId));
    if (!waveTrack) {
        return clips;
    }

    for (const std::shared_ptr<const Au3WaveClip>& interval : waveTrack->Intervals()) {
        au::trackedit::Clip clip = DomConverter::clip(waveTrack, interval.get());
        clips.push_back(std::move(clip));
    }

    return clips;
}

au::trackedit::Labels Au3TrackeditProject::getLabels(const TrackId& trackId) const
{
    au::trackedit::Labels labels;

    const Au3LabelTrack* labelTrack = DomAccessor::findLabelTrack(*m_impl->prj, Au3TrackId(trackId));
    if (!labelTrack) {
        return labels;
    }

    const auto& au3labels = labelTrack->GetLabels();
    for (size_t i = 0; i < au3labels.size(); ++i) {
        au::trackedit::Label label = DomConverter::label(labelTrack, &au3labels[i]);
        labels.push_back(std::move(label));
    }

    return labels;
}

au::trackedit::Notes Au3TrackeditProject::getNotes(const TrackId& trackId) const
{
    au::trackedit::Notes notes;

    const Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(*m_impl->prj, Au3TrackId(trackId));
    if (!midiTrack) {
        return notes;
    }

    const auto& au3notes = midiTrack->GetNotes();
    notes.reserve(au3notes.size());
    for (const auto& midiNote : au3notes) {
        notes.push_back(DomConverter::note(midiTrack, &midiNote));
    }

    return notes;
}

muse::async::NotifyList<au::trackedit::Clip> Au3TrackeditProject::clipList(const au::trackedit::TrackId& trackId) const
{
    au::trackedit::Clips clips = getClips(trackId);
    muse::async::NotifyList<au::trackedit::Clip> clipNotifyList;

    clipNotifyList.reserve(clips.size());
    for (Clip& clip : clips) {
        clipNotifyList.push_back(std::move(clip));
    }

    async::ChangedNotifier<Clip>& notifier = m_clipsChanged[trackId];
    clipNotifyList.setNotify(notifier.notify());

    return clipNotifyList;
}

muse::async::NotifyList<au::trackedit::Label> Au3TrackeditProject::labelList(const au::trackedit::TrackId& trackId) const
{
    au::trackedit::Labels labels = getLabels(trackId);
    muse::async::NotifyList<au::trackedit::Label> labelNotifyList;

    labelNotifyList.reserve(labels.size());
    for (Label& label : labels) {
        labelNotifyList.push_back(std::move(label));
    }

    async::ChangedNotifier<Label>& notifier = m_labelsChanged[trackId];
    labelNotifyList.setNotify(notifier.notify());

    return labelNotifyList;
}

muse::async::NotifyList<au::trackedit::Note> Au3TrackeditProject::noteList(const au::trackedit::TrackId& trackId) const
{
    au::trackedit::Notes notes = getNotes(trackId);
    muse::async::NotifyList<au::trackedit::Note> noteNotifyList;

    noteNotifyList.reserve(notes.size());
    for (Note& note : notes) {
        noteNotifyList.push_back(std::move(note));
    }

    async::ChangedNotifier<Note>& notifier = m_notesChanged[trackId];
    noteNotifyList.setNotify(notifier.notify());

    return noteNotifyList;
}

au::trackedit::ItemTimeSpanList Au3TrackeditProject::itemTimeSpansSorted(const au::trackedit::TrackId& trackId) const
{
    const std::optional<Track> track = this->track(trackId);
    if (!track.has_value()) {
        return {};
    }

    ItemTimeSpanList items;
    if (track->type == TrackType::Label) {
        Labels labels = getLabels(trackId);
        std::sort(labels.begin(), labels.end(), [](const Label& a, const Label& b) { return a.startTime < b.startTime; });
        for (const Label& label : labels) {
            items.push_back({ label.key, TimeSpan(label.startTime, label.endTime) });
        }
    } else {
        Clips clips = getClips(trackId);
        std::sort(clips.begin(), clips.end(), [](const Clip& a, const Clip& b) { return a.startTime < b.startTime; });
        for (const Clip& clip : clips) {
            items.push_back({ clip.key, TimeSpan(clip.startTime, clip.endTime) });
        }
    }

    return items;
}

std::optional<au::trackedit::TimeSpan> Au3TrackeditProject::itemTimeSpan(const au::trackedit::TrackItemKey& key) const
{
    const std::optional<Track> track = this->track(key.trackId);
    if (!track.has_value()) {
        return std::nullopt;
    }

    if (track->type == TrackType::Label) {
        const Label label = this->label(key);
        if (!label.isValid()) {
            return std::nullopt;
        }
        return TimeSpan(label.startTime, label.endTime);
    }

    const Clip clip = this->clip(key);
    if (!clip.isValid()) {
        return std::nullopt;
    }
    return TimeSpan(clip.startTime, clip.endTime);
}

std::optional<std::string> Au3TrackeditProject::trackName(const TrackId& trackId) const
{
    const Au3Track* au3Track = au::au3::DomAccessor::findTrack(*m_impl->prj, au::au3::Au3TrackId { trackId });
    if (au3Track == nullptr) {
        return std::nullopt;
    }
    return au::au3::DomConverter::track(au3Track).title.toStdString();
}

void Au3TrackeditProject::reload()
{
    updateHasAudioContent();
    updateHasLabels();
    m_tracksChanged.send(trackList());
}

void Au3TrackeditProject::notifyAboutTrackAdded(const Track& track)
{
    m_trackAdded.send(track);
    updateHasLabels();
}

void Au3TrackeditProject::notifyAboutTrackChanged(const Track& track)
{
    m_trackChanged.send(track);
    updateHasAudioContent();
    updateHasLabels();
}

void Au3TrackeditProject::notifyAboutTrackRemoved(const Track& track)
{
    m_trackRemoved.send(track);
    updateHasLabels();
}

void Au3TrackeditProject::notifyAboutTrackInserted(const Track& track, int pos)
{
    m_trackInserted.send(track, pos);
    updateHasLabels();
}

void Au3TrackeditProject::notifyAboutTrackMoved(const Track& track, int pos)
{
    return m_trackMoved.send(track, pos);
}

au::trackedit::Clip Au3TrackeditProject::clip(const ClipKey& key) const
{
    if (const Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(*m_impl->prj, Au3TrackId(key.trackId))) {
        const MidiClipSpan* span = midiTrack->FindClipSpan(key.itemId);
        return span ? DomConverter::clip(midiTrack, span) : Clip();
    }

    Au3WaveTrack* waveTrack = DomAccessor::findWaveTrack(*m_impl->prj, Au3TrackId(key.trackId));
    if (!waveTrack) {
        return Clip();
    }

    std::shared_ptr<Au3WaveClip> au3Clip = DomAccessor::findWaveClip(waveTrack, key.itemId);
    if (!au3Clip) {
        return Clip();
    }

    return DomConverter::clip(waveTrack, au3Clip.get());
}

au::trackedit::Label Au3TrackeditProject::label(const LabelKey& key) const
{
    Au3LabelTrack* labelTrack = DomAccessor::findLabelTrack(*m_impl->prj, Au3TrackId(key.trackId));
    if (!labelTrack) {
        return Label();
    }

    const Au3Label* au3Label = DomAccessor::findLabel(labelTrack, key.itemId);
    if (!au3Label) {
        return Label();
    }

    return DomConverter::label(labelTrack, au3Label);
}

au::trackedit::Note Au3TrackeditProject::note(const au::trackedit::NoteKey& key) const
{
    Au3MidiTrack* midiTrack = DomAccessor::findMidiTrack(*m_impl->prj, Au3TrackId(key.trackId));
    if (!midiTrack) {
        return Note();
    }

    const MidiNote* au3note = midiTrack->FindNote(key.itemId);
    if (!au3note) {
        return Note();
    }

    return DomConverter::note(midiTrack, au3note);
}

void Au3TrackeditProject::notifyAboutNoteChanged(const Note& note)
{
    m_notesChanged[note.key.trackId].itemChanged(note);
}

void Au3TrackeditProject::notifyAboutNoteAdded(const Note& note)
{
    m_notesChanged[note.key.trackId].itemAdded(note);
}

void Au3TrackeditProject::notifyAboutNoteRemoved(const Note& note)
{
    m_notesChanged[note.key.trackId].itemRemoved(note);
}

void Au3TrackeditProject::notifyAboutTrackClipListChanged(const Track& track)
{
    m_trackClipListChanged.send(track);
}

void Au3TrackeditProject::notifyAboutClipChanged(const Clip& clip)
{
    async::ChangedNotifier<Clip>& notifier = m_clipsChanged[clip.key.trackId];
    notifier.itemChanged(clip);
}

void Au3TrackeditProject::notifyAboutClipRemoved(const Clip& clip)
{
    async::ChangedNotifier<Clip>& notifier = m_clipsChanged[clip.key.trackId];
    notifier.itemRemoved(clip);

    updateHasAudioContent();
}

void Au3TrackeditProject::notifyAboutClipAdded(const Clip& clip)
{
    async::ChangedNotifier<Clip>& notifier = m_clipsChanged[clip.key.trackId];
    notifier.itemAdded(clip);

    setHasAudioContent(true);
}

void Au3TrackeditProject::notifyAboutLabelChanged(const Label& label)
{
    async::ChangedNotifier<Label>& notifier = m_labelsChanged[label.key.trackId];
    notifier.itemChanged(label);
}

void Au3TrackeditProject::notifyAboutLabelRemoved(const Label& label)
{
    async::ChangedNotifier<Label>& notifier = m_labelsChanged[label.key.trackId];
    notifier.itemRemoved(label);

    updateHasLabels();
}

void Au3TrackeditProject::notifyAboutLabelAdded(const Label& label)
{
    async::ChangedNotifier<Label>& notifier = m_labelsChanged[label.key.trackId];
    notifier.itemAdded(label);

    setHasLabels(true);
}

au::trackedit::TimeSignature Au3TrackeditProject::timeSignature() const
{
    trackedit::TimeSignature result;

    ProjectTimeSignature& timeSig = ProjectTimeSignature::Get(*m_impl->prj);
    result.tempo = timeSig.GetTempo();
    result.lower = timeSig.GetLowerTimeSignature();
    result.upper = timeSig.GetUpperTimeSignature();

    return result;
}

void Au3TrackeditProject::setTimeSignature(const trackedit::TimeSignature& timeSignature, bool noStretch)
{
    ProjectTimeSignature& timeSig = ProjectTimeSignature::Get(*m_impl->prj);

    std::string historyStateMessage;
    if (!muse::is_equal(timeSig.GetTempo(), timeSignature.tempo)) {
        historyStateMessage = muse::trc("trackedit", "Tempo changed");
    }

    //! NOTE: `SetTempo` notifies synchronously, and the clips that follow the
    //! project tempo stretch from within that call. To leave them alone, they
    //! have to stop following for the duration of it.
    std::vector<Au3WaveClip* > reEnable;
    if (noStretch) {
        for (Au3WaveTrack* track : m_impl->trackList->Any<Au3WaveTrack>()) {
            for (const auto& clip : track->Intervals()) {
                if (clip->GetStretchToMatchProjectTempo()) {
                    clip->SetStretchToMatchProjectTempo(false);
                    reEnable.push_back(clip.get());
                }
            }
        }
    }

    timeSig.SetTempo(timeSignature.tempo);

    for (const auto& clip : reEnable) {
        clip->SetStretchToMatchProjectTempo(true);
    }

    if (!muse::is_equal(timeSig.GetUpperTimeSignature(), timeSignature.upper)) {
        historyStateMessage = muse::trc("trackedit", "Upper time signature changed");
    }
    timeSig.SetUpperTimeSignature(timeSignature.upper);

    if (!muse::is_equal(timeSig.GetLowerTimeSignature(), timeSignature.lower)) {
        historyStateMessage = muse::trc("trackedit", "Lower time signature changed");
    }
    timeSig.SetLowerTimeSignature(timeSignature.lower);

    projectHistory()->pushHistoryState(historyStateMessage, historyStateMessage, trackedit::UndoPushType::CONSOLIDATE);
}

muse::async::Channel<au::trackedit::TimeSignature> Au3TrackeditProject::timeSignatureChanged() const
{
    return m_timeSignatureChanged;
}

muse::async::Channel<std::vector<au::trackedit::Track> > Au3TrackeditProject::tracksChanged() const
{
    return m_tracksChanged;
}

muse::async::Channel<au::trackedit::Track> Au3TrackeditProject::trackAdded() const
{
    return m_trackAdded;
}

muse::async::Channel<au::trackedit::Track> Au3TrackeditProject::trackChanged() const
{
    return m_trackChanged;
}

muse::async::Channel<au::trackedit::Track> Au3TrackeditProject::trackClipListChanged() const
{
    return m_trackClipListChanged;
}

muse::async::Channel<au::trackedit::Track> Au3TrackeditProject::trackRemoved() const
{
    return m_trackRemoved;
}

muse::async::Channel<au::trackedit::Track, int> Au3TrackeditProject::trackInserted() const
{
    return m_trackInserted;
}

muse::async::Channel<au::trackedit::Track, int> Au3TrackeditProject::trackMoved() const
{
    return m_trackMoved;
}

secs_t Au3TrackeditProject::totalTime() const
{
    return m_impl->trackList->GetEndTime();
}

int64_t Au3TrackeditProject::createNewGroupID(int64_t startingID) const
{
    auto groupsList = groupsIdsList();
    while (muse::contains(groupsList, startingID)) {
        startingID++;
    }

    return startingID;
}

TracksAndItems Au3TrackeditProject::buildTracksAndItems() const
{
    TracksAndItems newCache;

    newCache.tracks = trackList();

    newCache.clips.reserve(newCache.tracks.size());
    newCache.labels.reserve(newCache.tracks.size());
    newCache.notes.reserve(newCache.tracks.size());

    for (const Track& track : newCache.tracks) {
        trackedit::Clips clips = getClips(track.id);
        newCache.clips.push_back(std::move(clips));

        trackedit::Labels labels = getLabels(track.id);
        newCache.labels.push_back(std::move(labels));

        trackedit::Notes notes = getNotes(track.id);
        newCache.notes.push_back(std::move(notes));
    }

    return newCache;
}

ITrackeditProjectPtr Au3TrackeditProjectCreator::create(const std::shared_ptr<IAu3Project>& au3project) const
{
    return std::make_shared<Au3TrackeditProject>(au3project->iocContext(), au3project);
}

TimeSignatureRestorer::TimeSignatureRestorer(AudacityProject& project)
    : mTempo{ProjectTimeSignature::Get(project).GetTempo()}
    , mUpper{ProjectTimeSignature::Get(project).GetUpperTimeSignature()}
    , mLower{ProjectTimeSignature::Get(project).GetLowerTimeSignature()}
{
}

void TimeSignatureRestorer::RestoreUndoRedoState(AudacityProject& project)
{
    auto& timeSignature = ProjectTimeSignature::Get(project);

    timeSignature.SetTempo(mTempo);
    timeSignature.SetUpperTimeSignature(mUpper);
    timeSignature.SetLowerTimeSignature(mLower);
}

void TimeSignatureRestorer::reg()
{
    static UndoRedoExtensionRegistry::Entry<TimeSignatureRestorer> sEntry { [](AudacityProject& project) -> std::shared_ptr<UndoStateExtension>
        { return std::make_shared<TimeSignatureRestorer>(project); }
    };
}
