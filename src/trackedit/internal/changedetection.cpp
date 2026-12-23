#include "changedetection.h"

#include "log.h"

using namespace au::trackedit;

namespace {
/**
 * @tparam TYPE The type of object that is being compared between the lists, to detect change.
 * @param notification The notification to trigger for each item found in the first list,
 *                     but not the second.
 * @param comparison Lambda for detecting UNDOABLE change - not actual equality.
 *                   Which is why it doesn't simply use an '==' overload.
 *                   So for example, to detect addition/deletion/move, compare only ID's,
 *                   since e.g. a simple mono->stereo change, should not trigger the same refresh,
 *                   as adding/deleting/moving.
 */
template<typename TYPE>
void notifier(const std::vector<TYPE>& first,
              const std::vector<TYPE>& second,
              const std::function<void(const TYPE& item, int)>& notification,
              const std::function<bool(const TYPE& first, const TYPE& second)>& comparison)
{
    for (size_t i = 0; i < second.size(); i++) {
        bool found = false;
        for (auto it = first.begin(); it != first.end(); ++it) {
            if (comparison(*it, second[i])) {
                found = true; // Found one, so we don't notify, go to next.
                break;
            }
        }

        if (!found) {
            notification(second[i], i);
        }
    }
}

/**
 * Iterates over two TrackLists, and when two track ID's match, it invokes the action
 */
void itemsMatcher(const TrackList& first,
                  const TrackList& second,
                  const std::function<void(int, int)>& action)
{
    for (size_t i = 0; i < second.size(); i++) {
        for (size_t j = 0; j < first.size(); j++) {
            if (second[i].id == first[j].id) {
                action(i, j);
            }
        }
    }
}

/**
 * Detect and notifies of changes between two clip lists
 * @param trackeditProject a TrackEditProjectPtr expected to be valid
 * @param before a vector of Clips lists before the change
 * @param after a vector of Clips lists after the change
 */
bool clipsPair(ITrackeditProjectPtr trackeditProjectPtr,
               const Clips& before,
               const Clips& after)
{
    bool changed = false;

    //! Check for added clips:
    notifier<Clip>(
        before,
        after,
        [&](const Clip& clip, int) {
        changed = true;
        trackeditProjectPtr->notifyAboutClipAdded(clip);
    },
        [](const Clip& first, const Clip& second) {
        return first.key.itemId == second.key.itemId; // Here we're only interested in if the "id" exists.
    }
        );

    //! Check for removed clips:
    notifier<Clip>(
        after,
        before,
        [&](const Clip& clip, int) {
        changed = true;
        trackeditProjectPtr->notifyAboutClipRemoved(clip);
    },
        [](const Clip& first, const Clip& second) {
        return first.key.itemId == second.key.itemId; // Here we're only interested in if the "id" exists.
    }
        );

    //! Check for changed clips:
    auto clipComparison = [](const Clip& first, const Clip& second) {
        IF_ASSERT_FAILED(first.key == second.key)
        {
            // This comparison assumes the key has been the same.
            return false;
        }

        return first.clipVersion == second.clipVersion
               && first.groupId == second.groupId
               && first.startTime == second.startTime
               && first.endTime == second.endTime
               && first.stereo == second.stereo
               && first.pitch == second.pitch
               && first.speed == second.speed
               && first.title == second.title;
        //! For now these do not result in "autosave",
        //  and so should not be criteria under undo/redo refresh.
        //  This might change in future AU4 versions.
        // first.colorIndex == second.colorIndex &&
        // first.optimizeForVoice == second.optimizeForVoice &&
        // first.stretchToMatchTempo == second.stretchToMatchTempo
    };

    // Brute force I'm afraid. Still much faster than redrawing:
    for (const Clip& clipBefore : before) {
        for (const Clip& clipAfter : after) {
            if ((clipBefore.key == clipAfter.key)
                && !clipComparison(clipBefore, clipAfter)) {
                changed = true;
                trackeditProjectPtr->notifyAboutClipChanged(clipAfter);
            }
        }
    }

    return changed;
}

/**
 * Detect and notifies of changes between two label lists
 * @param trackeditProject a TrackEditProjectPtr expected to be valid
 * @param before a vector of Labels lists before the change
 * @param after a vector of Labels lists after the change
 */
bool labelsPair(ITrackeditProjectPtr trackeditProjectPtr,
                const Labels& before,
                const Labels& after)
{
    bool changed = false;

    //! Check for added labels:
    notifier<Label>(
        before,
        after,
        [&](const Label& label, int) {
        changed = true;
        trackeditProjectPtr->notifyAboutLabelAdded(label);
    },
        [](const Label& first, const Label& second) {
        return first.key.itemId == second.key.itemId; // Here we're only interested in if the "id" exists.
    }
        );

    //! Check for removed labels:
    notifier<Label>(
        after,
        before,
        [&](const Label& label, int) {
        changed = true;
        trackeditProjectPtr->notifyAboutLabelRemoved(label);
    },
        [](const Label& first, const Label& second) {
        return first.key.itemId == second.key.itemId; // Here we're only interested in if the "id" exists.
    }
        );

    //! Check for changed labels:
    auto labelComparison = [](const Label& first, const Label& second) {
        IF_ASSERT_FAILED(first.key == second.key)
        {
            // This comparison assumes the key has been the same.
            return false;
        }

        return first.startTime == second.startTime
               && first.endTime == second.endTime
               && first.title == second.title
               && first.groupId == second.groupId;
    };

    // Brute force I'm afraid. Still much faster than redrawing:
    for (const Label& labelBefore : before) {
        for (const Label& labelAfter : after) {
            if ((labelBefore.key == labelAfter.key)
                && !labelComparison(labelBefore, labelAfter)) {
                changed = true;
                trackeditProjectPtr->notifyAboutLabelChanged(labelAfter);
            }
        }
    }

    return changed;
}
/**
 * Detect and notifies of changes between two MIDI note lists
 */
bool notesPair(ITrackeditProjectPtr trackeditProjectPtr,
               const Notes& before,
               const Notes& after)
{
    bool changed = false;

    notifier<Note>(
        before,
        after,
        [&](const Note& note, int) {
        changed = true;
        trackeditProjectPtr->notifyAboutNoteAdded(note);
    },
        [](const Note& first, const Note& second) {
        return first.key.itemId == second.key.itemId;
    }
        );

    notifier<Note>(
        after,
        before,
        [&](const Note& note, int) {
        changed = true;
        trackeditProjectPtr->notifyAboutNoteRemoved(note);
    },
        [](const Note& first, const Note& second) {
        return first.key.itemId == second.key.itemId;
    }
        );

    auto noteComparison = [](const Note& first, const Note& second) {
        return first.pitch == second.pitch
               && first.velocity == second.velocity
               && first.startTime == second.startTime
               && first.duration == second.duration
               && first.channel == second.channel;
    };

    for (const Note& noteBefore : before) {
        for (const Note& noteAfter : after) {
            if (noteBefore.key == noteAfter.key && !noteComparison(noteBefore, noteAfter)) {
                changed = true;
                trackeditProjectPtr->notifyAboutNoteChanged(noteAfter);
            }
        }
    }

    return changed;
}
}  // namespace

namespace au::trackedit::changeDetection {
void notifyOfUndoRedo(const TracksAndItems& before,
                      const TracksAndItems& after,
                      ITrackeditProjectPtr trackeditProject)
{
    bool changed = false;

    auto trackIdCheck = [](const Track& first, const Track& second) {
        return first.id == second.id;
    };

    //! Checking for Track reorder. If detected, reload and return.
    {
        auto trackBefore = before.tracks.begin();
        auto trackAfter = after.tracks.begin();

        //! Not assuming they are of equal length,
        //  since a reorder could have happened as part of a compound action.
        while (trackBefore != before.tracks.end()
               && trackAfter != after.tracks.end()) {
            if (trackBefore->id != trackAfter->id) {
                //! Reorder found.
                //  Reload and return.
                trackeditProject->reload();
                return;
            }
            ++trackBefore;
            ++trackAfter;
        }
    }

    //! Checking for Track addition:
    notifier<Track>(
        before.tracks,
        after.tracks,
        [&](Track track, int index) {
        changed = true;
        trackeditProject->trackInserted().send(track, index);
        if (index >= 0 && index < static_cast<int>(after.clips.size())) {
            for (const Clip& clip : after.clips[index]) {
                trackeditProject->notifyAboutClipAdded(clip);
            }
        }
        if (index >= 0 && index < static_cast<int>(after.notes.size())) {
            for (const Note& note : after.notes[index]) {
                trackeditProject->notifyAboutNoteAdded(note);
            }
        }
    },
        trackIdCheck
        );

    //! Checking for Track removal:
    notifier<Track>(
        after.tracks,
        before.tracks,
        [&](Track track, int index) {
        changed = true;
        if (index >= 0 && index < static_cast<int>(before.clips.size())) {
            for (const Clip& clip : before.clips[index]) {
                trackeditProject->notifyAboutClipRemoved(clip);
            }
        }
        if (index >= 0 && index < static_cast<int>(before.notes.size())) {
            for (const Note& note : before.notes[index]) {
                trackeditProject->notifyAboutNoteRemoved(note);
            }
        }
        trackeditProject->trackRemoved().send(track);
    },
        trackIdCheck
        );

    //! Checking for Track field change - brute force I'm afraid:
    {
        auto trackFieldComparison = [](const Track& first, const Track& second) {
            return first.type == second.type
                   && first.title == second.title
                   && first.solo == second.solo
                   && first.mute == second.mute
                   && first.instrumentId == second.instrumentId;

            //! For now these do not result in "autosave",
            //  and so should not be criteria under undo/redo.
            //  This might change in future AU4 versions.
            // first.colorIndex == second.colorIndex;
        };

        for (const Track& trackBefore : before.tracks) {
            for (const Track& trackAfter : after.tracks) {
                if ((trackBefore.id == trackAfter.id)
                    && !trackFieldComparison(trackBefore, trackAfter)) {
                    changed = true;
                    trackeditProject->trackChanged().send(trackAfter);
                }
            }
        }
    }

    //! Now checking for changes in Clips lists.
    itemsMatcher(after.tracks,
                 before.tracks,
                 [&](int i, int j) {
        if (i >= 0 && i < static_cast<int>(after.clips.size()) && j >= 0 && j < static_cast<int>(before.clips.size())) {
            bool clipChange = clipsPair(trackeditProject, before.clips[j], after.clips[i]);
            if (clipChange) {
                changed = true;
            }
        }
    }
                 );

    //! Now checking for changes in Labels lists.
    itemsMatcher(after.tracks,
                 before.tracks,
                 [&](int i, int j) {
        if (i >= 0 && i < static_cast<int>(after.labels.size()) && j >= 0 && j < static_cast<int>(before.labels.size())) {
            bool labelChange = labelsPair(trackeditProject, before.labels[j], after.labels[i]);
            if (labelChange) {
                changed = true;
            }
        }
    }
                 );

    //! Now checking for changes in MIDI Notes lists.
    itemsMatcher(after.tracks,
                 before.tracks,
                 [&](int i, int j) {
        if (i >= 0 && i < static_cast<int>(after.notes.size()) && j >= 0 && j < static_cast<int>(before.notes.size())) {
            bool noteChange = notesPair(trackeditProject, before.notes[j], after.notes[i]);
            if (noteChange) {
                changed = true;
            }
        }
    }
                 );

    //! Despite Undo-Redo being called, if this fails no change was detected.
    //  Reload everything to be sure - slow,
    //  but better than leaving the UI in an invalid state.
    if (!changed) {
        trackeditProject->reload();

        //! And log. This means there are undetected changes,
        //  and the change-detector needs updating to find them.
        LOGE() << "Undo-Redo changes were not detected - reloading UI.";
    }
}
}
