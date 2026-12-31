/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "trackedit/itrackeditproject.h"

#include "au3-project-history/UndoManager.h"

#include "modularity/ioc.h"
#include "iglobalconfiguration.h"
#include "iprojecthistory.h"

struct TrackListEvent;
namespace au::trackedit {
class Au3TrackeditProject : public ITrackeditProject, public muse::Contextable
{
    muse::GlobalInject<muse::IGlobalConfiguration> globalConfiguration;

    muse::ContextInject<trackedit::IProjectHistory> projectHistory { this };

public:
    explicit Au3TrackeditProject(const muse::modularity::ContextPtr& ctx, const std::shared_ptr<au::au3::IAu3Project>& au3project);
    ~Au3TrackeditProject() override;

    TrackIdList trackIdList() const override;
    std::vector<Track> trackList() const override;
    muse::ValCh<bool> hasAudioContent() const override;
    muse::ValCh<bool> hasLabels() const override;
    bool timeTrackFound() const override;
    std::optional<Track> track(TrackId trackId) const override;
    Clip clip(const ClipKey& key) const override;
    Label label(const LabelKey& key) const override;
    Note note(const NoteKey& key) const override;
    muse::async::NotifyList<Clip> clipList(const TrackId& trackId) const override;
    muse::async::NotifyList<Label> labelList(const TrackId& trackId) const override;
    muse::async::NotifyList<Note> noteList(const TrackId& trackId) const override;
    ItemTimeSpanList itemTimeSpansSorted(const TrackId& trackId) const override;
    std::optional<TimeSpan> itemTimeSpan(const TrackItemKey& key) const override;
    std::set<int64_t> groupsIdsList() const override;
    std::optional<std::string> trackName(const TrackId& trackId) const override;

    void reload() override;

    void notifyAboutTrackAdded(const Track& track) override;
    void notifyAboutTrackChanged(const Track& track) override;
    void notifyAboutTrackRemoved(const Track& track) override;
    void notifyAboutTrackInserted(const Track& track, int pos) override;
    void notifyAboutTrackMoved(const Track& track, int pos) override;

    void notifyAboutTrackClipListChanged(const Track& track) override;

    void notifyAboutClipChanged(const Clip& clip) override;
    void notifyAboutClipAdded(const Clip& clip) override;
    void notifyAboutClipRemoved(const Clip& clip) override;

    void notifyAboutLabelChanged(const Label& label) override;
    void notifyAboutLabelAdded(const Label& label) override;
    void notifyAboutLabelRemoved(const Label& label) override;

    void notifyAboutNoteChanged(const Note& note) override;
    void notifyAboutNoteAdded(const Note& note) override;
    void notifyAboutNoteRemoved(const Note& note) override;

    TimeSignature timeSignature() const override;
    void setTimeSignature(const TimeSignature& timeSignature, bool noStretch) override;
    muse::async::Channel<TimeSignature> timeSignatureChanged() const override;

    muse::async::Channel<std::vector<au::trackedit::Track> > tracksChanged() const override;
    muse::async::Channel<Track> trackAdded() const override;
    muse::async::Channel<Track> trackChanged() const override;
    muse::async::Channel<Track> trackClipListChanged() const override;
    muse::async::Channel<Track> trackRemoved() const override;
    muse::async::Channel<Track, int> trackInserted() const override;
    muse::async::Channel<Track, int> trackMoved() const override;

    secs_t totalTime() const override;

    TracksAndItems buildTracksAndItems() const override;

    int64_t createNewGroupID(int64_t startingId = 0) const override;

private:
    void onTrackListEvent(const TrackListEvent& e);
    void onTrackDataChanged(const TrackId& trackId);
    void onProjectTempoChange(double newTempo);

    au::trackedit::Clips getClips(const TrackId& trackId) const;
    au::trackedit::Labels getLabels(const TrackId& trackId) const;
    au::trackedit::Notes getNotes(const TrackId& trackId) const;
    void updateHasAudioContent();
    void setHasAudioContent(bool has);
    void updateHasLabels();
    void setHasLabels(bool has);

    struct Au3Impl;
    std::shared_ptr<Au3Impl> m_impl;

    mutable std::map<TrackId, muse::async::ChangedNotifier<Clip> > m_clipsChanged;
    mutable std::map<TrackId, muse::async::ChangedNotifier<Label> > m_labelsChanged;
    mutable std::map<TrackId, muse::async::ChangedNotifier<Note> > m_notesChanged;
    mutable muse::async::Channel<au::trackedit::TimeSignature> m_timeSignatureChanged;

    mutable muse::async::Channel<trackedit::TrackList> m_tracksChanged;
    mutable muse::async::Channel<trackedit::Track> m_trackAdded;
    mutable muse::async::Channel<trackedit::Track> m_trackChanged;
    mutable muse::async::Channel<trackedit::Track> m_trackClipListChanged;
    mutable muse::async::Channel<trackedit::Track> m_trackRemoved;
    mutable muse::async::Channel<trackedit::Track, int> m_trackInserted;
    mutable muse::async::Channel<trackedit::Track, int> m_trackMoved;

    muse::ValCh<bool> m_hasAudioContent;
    muse::ValCh<bool> m_hasLabels;
};

class Au3TrackeditProjectCreator : public ITrackeditProjectCreator
{
public:
    ITrackeditProjectPtr create(const std::shared_ptr<au::au3::IAu3Project>& au3project) const override;
};
}

struct TimeSignatureRestorer final : UndoStateExtension
{
    explicit TimeSignatureRestorer(AudacityProject& project);
    void RestoreUndoRedoState(AudacityProject& project) override;
    static void reg();

    double mTempo;
    int mUpper;
    int mLower;
};
