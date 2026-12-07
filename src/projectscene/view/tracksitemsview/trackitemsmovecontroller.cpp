/*
* Audacity: A Digital Audio Editor
*/
#include "trackitemsmovecontroller.h"

#include <algorithm>
#include <QScopedValueRollback>

#include "global/realfn.h"

using namespace au::projectscene;
using namespace au::trackedit;

namespace {
int indexOf(const TrackIdList& tracks, TrackId id)
{
    const auto it = std::find(tracks.begin(), tracks.end(), id);
    return it == tracks.end() ? -1 : static_cast<int>(std::distance(tracks.begin(), it));
}

bool isAudioTrack(TrackType type)
{
    return type == TrackType::Mono || type == TrackType::Stereo;
}

bool isLabelTrack(TrackType type)
{
    return type == TrackType::Label;
}

using TrackFilter = bool (*)(TrackType);

TrackFilter filterFor(TrackType type)
{
    return isAudioTrack(type) ? isAudioTrack : isLabelTrack;
}

TrackIdList tracksMatching(const std::vector<Track>& tracks, TrackFilter filter)
{
    TrackIdList ids;
    for (const Track& track : tracks) {
        if (filter(track.type)) {
            ids.push_back(track.id);
        }
    }
    return ids;
}
}

TrackItemsMoveController::TrackItemsMoveController(QObject* parent)
    : QObject(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

TrackItemsMoveController::~TrackItemsMoveController()
{
    if (active() && globalContext()->currentTrackeditProject() == m_project) {
        cancel();
    }
}

void TrackItemsMoveController::init()
{
    tracksViewRequestsService()->itemMoveRequested().onReceive(this, [this](secs_t timeOffset, int trackOffset) {
        moveByKeyboard(timeOffset, trackOffset);
    }, muse::async::Asyncable::Mode::SetReplace);
    const auto observeTrackRemoval = [this]() {
        const auto project = globalContext()->currentTrackeditProject();
        if (!project) {
            return;
        }
        project->trackRemoved().onReceive(this, [this](const Track&) {
            if (active() && !m_updating) {
                cancel();
            }
        }, muse::async::Asyncable::Mode::SetReplace);
    };
    observeTrackRemoval();
    globalContext()->currentTrackeditProjectChanged().onNotify(this, observeTrackRemoval, muse::async::Asyncable::Mode::SetReplace);
    projectHistory()->historyChanged().onReceive(this, [this](HistoryEvent) {
        if (keyboardActive() && !m_updating) {
            endInteraction();
        }
    }, muse::async::Asyncable::Mode::SetReplace);
}

TimelineContext* TrackItemsMoveController::timelineContext() const
{
    return m_context;
}

void TrackItemsMoveController::setTimelineContext(TimelineContext* context)
{
    if (m_context == context) {
        return;
    }
    if (m_context) {
        disconnect(m_context, nullptr, this, nullptr);
    }
    m_context = context;
    if (m_context) {
        connect(m_context, &TimelineContext::frameTimeChanged, this, [this] {
            if (m_moved) {
                update();
            }
        });
    }
    emit contextChanged();
}

void TrackItemsMoveController::start(const TrackItemKey& key)
{
    start(key, false);
}

void TrackItemsMoveController::start(const TrackItemKey& key, bool keyboard)
{
    if (active() || !m_context || !key.isValid()) {
        return;
    }
    const auto project = globalContext()->currentProject();
    const auto trackeditProject = globalContext()->currentTrackeditProject();
    if (!project || !project->viewState() || !trackeditProject) {
        return;
    }
    const auto track = trackeditProject->track(key.key.trackId);
    if (!track) {
        return;
    }
    const bool rangeSelection = !keyboard && !selectionController()->timeSelectionIsEmpty();
    if (globalContext()->isRecording() && wouldMoveClips(isLabelTrack(track->type), rangeSelection)) {
        return;
    }
    m_sourceType = track->type;
    if (isLabelTrack(m_sourceType)) {
        const Label label = trackeditProject->label(key.key);
        if (!label.isValid()) {
            return;
        }
        m_startTime = label.startTime;
        m_endTime = label.endTime;
    } else {
        const Clip clip = trackeditProject->clip(key.key);
        if (!clip.isValid()) {
            return;
        }
        m_startTime = clip.startTime;
        m_endTime = clip.endTime;
    }

    m_project = trackeditProject;
    m_viewState = project->viewState();
    m_sourceKey = key.key;
    m_clips = selectionController()->selectedClipsInTrackOrder();
    m_labels = selectionController()->selectedLabels();
    m_keyboardMove = keyboard;
    if (keyboard) {
        muse::remove_if(m_clips, [this](const auto& clipKey) { return !m_project->clip(clipKey).isValid(); });
        muse::remove_if(m_labels, [this](const auto& labelKey) { return !m_project->label(labelKey).isValid(); });
        auto& items = isLabelTrack(m_sourceType) ? m_labels : m_clips;
        if (!muse::contains(items, m_sourceKey)) {
            items.push_back(m_sourceKey);
        }
        m_viewState->setKeyboardMoveActive(true);
        m_viewState->modifiersReleased().onNotify(this, [this] {
            if (keyboardActive()) {
                finish();
            }
        }, muse::async::Asyncable::Mode::SetReplace);
    }
    m_rangeSelection = rangeSelection;
    m_originalTrackCount = m_project->trackList().size();

    projectHistory()->startUserInteraction();
    m_viewState->setItemEditStartTimeOffset(m_context->mousePositionTime() - m_startTime);
    m_viewState->setItemEditEndTimeOffset(m_endTime - m_context->mousePositionTime());
    m_viewState->setEditedItem(m_sourceKey);
    m_viewState->updateItemsBoundaries(true, m_sourceKey);
    emit activeChanged();
}

bool TrackItemsMoveController::wouldMoveClips(bool sourceIsLabel, bool rangeSelection) const
{
    if (rangeSelection) {
        return !trackeditInteraction()->rangeSelectionMoveItems().clips.empty();
    }
    return !sourceIsLabel || !selectionController()->selectedClips().empty();
}

bool TrackItemsMoveController::active() const
{
    return m_sourceKey.isValid();
}

bool TrackItemsMoveController::keyboardActive() const
{
    return active() && m_keyboardMove;
}

bool TrackItemsMoveController::rangeSelectionActive() const
{
    return active() && m_rangeSelection;
}

void TrackItemsMoveController::moveByKeyboard(double timeOffset, int trackOffset)
{
    if (m_updating || (active() && !keyboardActive())) {
        return;
    }
    if (!active()) {
        const auto project = globalContext()->currentTrackeditProject();
        if (!project) {
            return;
        }
        const TrackFocus focus = trackNavigationController()->focus();
        if (focus.trackId != INVALID_TRACK && focus.isTrack()) {
            if (trackOffset != 0) {
                trackeditInteraction()->moveTracks({ focus.trackId }, trackOffset < 0 ? TrackMoveDirection::Up : TrackMoveDirection::Down);
            }
            return;
        }
        const auto exists = [&project](const trackedit::TrackItemKey& key) {
            const auto track = project->track(key.trackId);
            return track && (track->type == TrackType::Label ? project->label(key).isValid() : project->clip(key).isValid());
        };
        trackedit::TrackItemKey source = focus.itemKey().value_or(trackedit::TrackItemKey {});
        if (!exists(source)) {
            TrackItemKeyList selected = selectionController()->selectedLabels();
            const auto clips = selectionController()->selectedClipsInTrackOrder();
            selected.insert(selected.end(), clips.begin(), clips.end());
            const auto item = std::find_if(selected.begin(), selected.end(), exists);
            if (item == selected.end()) {
                return;
            }
            source = *item;
        }
        start(TrackItemKey(source), true);
    }
    if (!keyboardActive() || globalContext()->currentTrackeditProject() != m_project) {
        return;
    }
    QScopedValueRollback<bool> guard(m_updating, true);
    m_moved = true;
    m_viewState->setMoveInitiated(true);
    int destinationOffset = m_trackOffset + trackOffset;
    if (m_clips.empty()) {
        const auto tracks = tracksMatching(m_project->trackList(), isLabelTrack);
        int first = static_cast<int>(tracks.size()) - 1;
        int last = 0;
        for (const auto& key : m_labels) {
            const int source = indexOf(tracks, key.trackId);
            first = std::min(first, source);
            last = std::max(last, source);
        }
        destinationOffset = std::clamp(destinationOffset, -last, static_cast<int>(tracks.size()) - 1 - first);
    }
    updatePreview(m_timeOffset + timeOffset, destinationOffset);
    double guideline = m_context->findGuideline(m_startTime + m_timeOffset);
    if (!m_context->isGuidelineValid(guideline)) {
        guideline = m_context->findGuideline(m_endTime + m_timeOffset);
    }
    emit guidelineChanged(guideline);
    if (trackOffset != 0) {
        const auto tracks = tracksMatching(m_project->trackList(), filterFor(m_sourceType));
        const int target = std::clamp(indexOf(tracks, m_sourceKey.trackId) + m_trackOffset, 0, static_cast<int>(tracks.size()) - 1);
        emit keyboardTrackChanged(tracks[target]);
    }
}

bool TrackItemsMoveController::isDragged(const trackedit::TrackItemKey& key) const
{
    return m_moved && !m_rangeSelection && (muse::contains(m_clips, key) || muse::contains(m_labels, key));
}

double TrackItemsMoveController::timeOffset() const
{
    return m_timeOffset;
}

double TrackItemsMoveController::pointerTimeOffset(double start, double end) const
{
    double newStart = m_context->mousePositionTime() - m_viewState->itemEditStartTimeOffset();
    const double duration = end - start;
    const double newEnd = newStart + duration;
    const double snappedStart = m_viewState->isSnapEnabled()
                                ? m_context->applySnapToTime(newStart) : m_context->applySnapToItem(newStart);
    const double snappedEnd = m_viewState->isSnapEnabled() ? newEnd : m_context->applySnapToItem(newEnd);
    if (muse::RealIsEqual(snappedEnd, newEnd)) {
        newStart = snappedStart;
    } else if (muse::RealIsEqual(snappedStart, newStart)) {
        newStart = snappedEnd - duration;
    } else {
        newStart = !muse::RealIsEqualOrMore(std::abs(snappedStart - newStart), std::abs(snappedEnd - newEnd))
                   ? snappedStart : snappedEnd - duration;
    }
    const double offset = newStart - start;
    return muse::RealIsEqualOrMore(std::abs(offset), 1.0 / 192000.0) ? offset : 0.0;
}

int TrackItemsMoveController::pointerTrackOffset() const
{
    const TrackIdList tracks = tracksMatching(m_project->trackList(), filterFor(m_sourceType));
    const int source = indexOf(tracks, m_sourceKey.trackId);
    if (source < 0) {
        return m_trackOffset;
    }
    const double y = m_viewState->mousePositionY();
    const int target = indexOf(tracks, m_viewState->trackAtPosition(y));
    if (target >= 0) {
        return target - source;
    }
    const double bottom = m_viewState->totalTrackHeight().val - m_viewState->tracksVerticalOffset().val;
    if (y > bottom) {
        return static_cast<int>(tracks.size()) - source
               + static_cast<int>((y - bottom) / m_viewState->trackDefaultHeight());
    }
    // Keep the last destination while the pointer crosses another kind of track.
    return m_trackOffset;
}

void TrackItemsMoveController::update()
{
    if (!active() || keyboardActive() || !m_context || m_updating || globalContext()->currentTrackeditProject() != m_project) {
        return;
    }
    QScopedValueRollback<bool> guard(m_updating, true);

    double start = m_startTime;
    double end = m_endTime;
    if (m_rangeSelection) {
        // Range moves still edit incrementally; their source times change after each update.
        if (isLabelTrack(m_sourceType)) {
            const Label label = m_project->label(m_sourceKey);
            start = label.startTime;
            end = label.endTime;
        } else {
            const Clip clip = m_project->clip(m_sourceKey);
            start = clip.startTime;
            end = clip.endTime;
        }
    }
    const double offset = pointerTimeOffset(start, end);
    const int trackOffset = pointerTrackOffset();
    if (!m_moved && std::abs(offset * m_context->zoom()) < 3.0 && trackOffset == 0) {
        return;
    }
    m_moved = true;
    m_viewState->setMoveInitiated(true);

    if (m_rangeSelection) {
        trackeditInteraction()->moveRangeSelection(offset, false);
    } else {
        updatePreview(offset, trackOffset);
    }
    const double appliedOffset = m_rangeSelection ? offset : m_timeOffset;
    double guideline = m_context->findGuideline(start + appliedOffset);
    if (!m_context->isGuidelineValid(guideline)) {
        guideline = m_context->findGuideline(end + appliedOffset);
    }
    emit guidelineChanged(guideline);
}

void TrackItemsMoveController::updatePreview(double timeOffset, int trackOffset)
{
    double endTime = 0.0;
    for (const trackedit::ClipKey& key : m_clips) {
        const Clip clip = m_project->clip(key);
        timeOffset = std::max(timeOffset, -clip.startTime);
        endTime = std::max(endTime, clip.endTime);
    }
    for (const trackedit::LabelKey& key : m_labels) {
        const Label label = m_project->label(key);
        timeOffset = std::max(timeOffset, -label.startTime);
        endTime = std::max(endTime, label.endTime);
    }

    const auto tracks = m_project->trackList();
    const TrackIdList audio = tracksMatching(tracks, isAudioTrack);
    const int originalAudioCount = static_cast<int>(audio.size()) - static_cast<int>(tracks.size() - m_originalTrackCount);
    for (const trackedit::ClipKey& key : m_clips) {
        const int source = indexOf(audio, key.trackId);
        if (source >= 0) {
            trackOffset = std::max(trackOffset, -source);
        }
    }
    int extraTracks = 0;
    for (const trackedit::ClipKey& key : m_clips) {
        const int source = indexOf(audio, key.trackId);
        if (source >= 0) {
            extraTracks = std::max(extraTracks, source + trackOffset - (originalAudioCount - 1));
        }
    }
    const size_t targetCount = m_originalTrackCount + extraTracks;
    if (tracks.size() > targetCount) {
        tracksInteraction()->removeDragAddedTracks(targetCount, true /* emptyOnly */);
    }
    for (size_t i = tracks.size(); i < targetCount; ++i) {
        tracksInteraction()->addWaveTrack(1);
    }
    m_timeOffset = timeOffset;
    m_trackOffset = trackOffset;
    m_viewState->setMovePreviewEndTime(endTime + timeOffset);
    emit previewChanged();
}

TrackItemKeyList TrackItemsMoveController::itemsOnTrack(TrackId trackId) const
{
    TrackItemKeyList keys;
    if (!m_moved || m_rangeSelection) {
        return keys;
    }
    const auto track = m_project->track(trackId);
    if (!track) {
        return keys;
    }
    const bool labels = isLabelTrack(track->type);
    const TrackIdList destinations = tracksMatching(m_project->trackList(), filterFor(track->type));
    const TrackItemKeyList& items = labels ? m_labels : m_clips;
    for (const trackedit::TrackItemKey& key : items) {
        const int source = indexOf(destinations, key.trackId);
        if (source < 0) {
            continue;
        }
        const int target = labels ? std::clamp(source + m_trackOffset, 0, static_cast<int>(destinations.size()) - 1)
                           : source + m_trackOffset;
        if (target >= 0 && target < static_cast<int>(destinations.size()) && destinations[target] == trackId) {
            keys.push_back(key);
        }
    }
    return keys;
}

au::projectscene::TrackItemKey TrackItemsMoveController::finish()
{
    if (!active() || m_updating) {
        return {};
    }
    TrackItemKey movedKey(m_sourceKey);
    const bool keyboard = keyboardActive();
    bool refocus = keyboard;
    if (m_moved && (!keyboard || m_timeOffset != 0.0 || m_trackOffset != 0)) {
        update();
        QScopedValueRollback<bool> guard(m_updating, true);
        if (m_rangeSelection) {
            trackeditInteraction()->moveRangeSelection(0.0, true);
        } else {
            if (keyboard) {
                selectionController()->setSelectedItems(ItemKeys { m_clips, m_labels }, false);
            }
            const TrackItemKeyList& selected = isLabelTrack(m_sourceType) ? m_labels : m_clips;
            const auto result = isLabelTrack(m_sourceType)
                                ? trackeditInteraction()->moveLabels(selected, m_timeOffset, m_trackOffset)
                                : trackeditInteraction()->moveClips(selected, m_timeOffset, m_trackOffset);
            //! NOTE Keep the preview until the move ends: the move can show a progress dialog
            m_moved = false;
            emit previewChanged();
            if (result.ret) {
                const auto source = std::find(selected.begin(), selected.end(), m_sourceKey);
                const auto sourceIndex = std::distance(selected.begin(), source);
                if (source != selected.end() && sourceIndex < static_cast<int>(result.val.size())) {
                    movedKey = TrackItemKey(result.val[sourceIndex]);
                }
                refocus = true;
            }
        }
    }
    endInteraction();
    if (refocus) {
        trackNavigationController()->setFocus(TrackFocus::item(movedKey.key), keyboard /* highlight */);
    }
    return movedKey;
}

bool TrackItemsMoveController::cancel()
{
    if (!active() || m_updating) {
        return false;
    }
    QScopedValueRollback<bool> guard(m_updating, true);
    if (m_moved) {
        if (m_rangeSelection) {
            trackeditInteraction()->cancelItemDragEdit();
        } else {
            tracksInteraction()->removeDragAddedTracks(m_originalTrackCount, true /* emptyOnly */);
        }
    }
    endInteraction();
    return true;
}

void TrackItemsMoveController::endInteraction()
{
    if (m_context) {
        m_context->stopAutoScroll();
    }
    m_moved = false;
    m_timeOffset = 0.0;
    m_trackOffset = 0;
    m_sourceKey = {};
    m_clips.clear();
    m_labels.clear();
    if (m_keyboardMove) {
        m_keyboardMove = false;
        m_viewState->setKeyboardMoveActive(false);
    }
    m_viewState->setMoveInitiated(false);
    m_viewState->setMovePreviewEndTime(0.0);
    m_viewState->setItemEditStartTimeOffset(-1.0);
    m_viewState->setItemEditEndTimeOffset(-1.0);
    m_viewState->setEditedItem({});
    m_viewState->updateItemsBoundaries(false);
    emit previewChanged();
    emit guidelineChanged(TimelineContext::INVALID_GUIDELINE_TIME);
    emit activeChanged();
    projectHistory()->endUserInteraction();
    m_viewState.reset();
    m_project.reset();
}
