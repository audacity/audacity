/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <gmock/gmock.h>

#include "trackedit/itrackeditproject.h"

namespace au::trackedit {
class TrackeditProjectMock : public ITrackeditProject
{
public:
    MOCK_METHOD(std::vector<TrackId>, trackIdList, (), (const, override));
    MOCK_METHOD(std::vector<Track>, trackList, (), (const, override));
    MOCK_METHOD((muse::ValCh<bool>), hasAudioContent, (), (const, override));
    MOCK_METHOD((muse::ValCh<bool>), hasLabels, (), (const, override));
    MOCK_METHOD(bool, timeTrackFound, (), (const, override));
    MOCK_METHOD(std::optional<Track>, track, (TrackId trackId), (const, override));

    MOCK_METHOD(Clip, clip, (const ClipKey& key), (const, override));
    MOCK_METHOD(Label, label, (const LabelKey& key), (const, override));
    MOCK_METHOD(Note, note, (const NoteKey& key), (const, override));
    MOCK_METHOD(muse::async::NotifyList<Clip>, clipList, (const TrackId& trackId), (const, override));
    MOCK_METHOD(muse::async::NotifyList<Label>, labelList, (const TrackId& trackId), (const, override));
    MOCK_METHOD(muse::async::NotifyList<Note>, noteList, (const TrackId& trackId), (const, override));
    MOCK_METHOD(ItemTimeSpanList, itemTimeSpansSorted, (const TrackId& trackId), (const, override));
    MOCK_METHOD(std::optional<TimeSpan>, itemTimeSpan, (const TrackItemKey& key), (const, override));
    MOCK_METHOD(std::set<int64_t>, groupsIdsList, (), (const, override));
    MOCK_METHOD(std::optional<std::string>, trackName, (const TrackId& trackId), (const, override));

    MOCK_METHOD(void, reload, (), (override));

    MOCK_METHOD(void, notifyAboutTrackAdded, (const Track& track), (override));
    MOCK_METHOD(void, notifyAboutTrackChanged, (const Track& track), (override));
    MOCK_METHOD(void, notifyAboutTrackRemoved, (const Track& track), (override));
    MOCK_METHOD(void, notifyAboutTrackInserted, (const Track& track, int pos), (override));
    MOCK_METHOD(void, notifyAboutTrackMoved, (const Track& track, int pos), (override));

    MOCK_METHOD(void, notifyAboutTrackClipListChanged, (const Track& track), (override));

    MOCK_METHOD(void, notifyAboutClipChanged, (const Clip& clip), (override));
    MOCK_METHOD(void, notifyAboutClipAdded, (const Clip& clip), (override));
    MOCK_METHOD(void, notifyAboutClipRemoved, (const Clip& clip), (override));

    MOCK_METHOD(void, notifyAboutLabelChanged, (const Label& label), (override));
    MOCK_METHOD(void, notifyAboutLabelAdded, (const Label& label), (override));
    MOCK_METHOD(void, notifyAboutLabelRemoved, (const Label& label), (override));

    MOCK_METHOD(void, notifyAboutNoteChanged, (const Note& note), (override));
    MOCK_METHOD(void, notifyAboutNoteAdded, (const Note& note), (override));
    MOCK_METHOD(void, notifyAboutNoteRemoved, (const Note& note), (override));

    MOCK_METHOD(TimeSignature, timeSignature, (), (const, override));
    MOCK_METHOD(void, setTimeSignature, (const TimeSignature& timeSignature, bool noStretch), (override));
    MOCK_METHOD(muse::async::Channel<TimeSignature>, timeSignatureChanged, (), (const, override));

    MOCK_METHOD(muse::async::Channel<std::vector<au::trackedit::Track> >, tracksChanged, (), (const, override));
    MOCK_METHOD(muse::async::Channel<trackedit::Track>, trackAdded, (), (const, override));
    MOCK_METHOD(muse::async::Channel<trackedit::Track>, trackChanged, (), (const, override));
    MOCK_METHOD(muse::async::Channel<trackedit::Track>, trackClipListChanged, (), (const, override));
    MOCK_METHOD(muse::async::Channel<trackedit::Track>, trackRemoved, (), (const, override));
    MOCK_METHOD((muse::async::Channel<trackedit::Track, int>), trackInserted, (), (const, override));
    MOCK_METHOD((muse::async::Channel<trackedit::Track, int>), trackMoved, (), (const, override));

    MOCK_METHOD(secs_t, totalTime, (), (const, override));

    MOCK_METHOD(int64_t, createNewGroupID, (int64_t startingId), (const, override));

    MOCK_METHOD(TracksAndItems, buildTracksAndItems, (), (const, override));
};
}
