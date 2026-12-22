/*
* Audacity: A Digital Audio Editor
*/
#include "trackclipslistmodel.h"

#include <algorithm>
#include <iterator>

#include "fadetypeconversion.h"
#include "global/realfn.h"
#include "global/async/async.h"

#include "global/containers.h"

#include "types/projectscenetypes.h"

#include "log.h"

using namespace au::projectscene;
using namespace au::trackedit;

constexpr double MIN_CLIP_WIDTH = 3.0;

static const muse::Uri EDIT_PITCH_AND_SPEED_URI("audacity://projectscene/editpitchandspeed");
static const muse::Uri EDIT_CLIP_FADES_URI("audacity://projectscene/editclipfades");

TrackClipsListModel::TrackClipsListModel(QObject* parent)
    : TrackItemsListModel(parent)
{
    connect(this, &TrackItemsListModel::timelineContextChanged, this, [this]() {
        if (!m_context) {
            return;
        }
        connect(m_context, &TimelineContext::selectionStartTimeChanged, this, &TrackClipsListModel::onSelectionTimeChanged);
        connect(m_context, &TimelineContext::selectionEndTimeChanged, this, &TrackClipsListModel::onSelectionTimeChanged);
        onSelectionTimeChanged();
    });

    m_delegateReleaseTimer.setSingleShot(true);
    m_delegateReleaseTimer.setInterval(500);
    connect(&m_delegateReleaseTimer, &QTimer::timeout, this, &TrackClipsListModel::releaseUnusedDelegates);

    m_hoverRestTimer.setSingleShot(true);
    m_hoverRestTimer.setInterval(80);
    connect(&m_hoverRestTimer, &QTimer::timeout, this, &TrackClipsListModel::requestDelegateForHoveredClip);
}

void TrackClipsListModel::onSelectionTimeChanged()
{
    //! NOTE The context also notifies these on every scroll step, which updates the items anyway
    if (muse::RealIsEqual(m_selectionStartTime, m_context->selectionStartTime())
        && muse::RealIsEqual(m_selectionEndTime, m_context->selectionEndTime())) {
        return;
    }
    m_selectionStartTime = m_context->selectionStartTime();
    m_selectionEndTime = m_context->selectionEndTime();
    updateItemsMetrics();
}

void TrackClipsListModel::onInit()
{
    if (moveController()) {
        connect(moveController(), &TrackItemsMoveController::activeChanged, this, [this] {
            if (!moveController()->active()) {
                m_pendingToggleDeselect = {};
            }
        });
    }

    const auto updateKeyboardNavigation = [this] {
        const bool highlight = navigationController()->isHighlight();
        if (m_keyboardNavigation == highlight) {
            return;
        }
        m_keyboardNavigation = highlight;
        updateReachableByKeyboard();
        emit keyboardNavigationChanged();
    };
    updateKeyboardNavigation();
    navigationController()->highlightChanged().onNotify(this, updateKeyboardNavigation);

    selectionController()->clipsSelected().onReceive(this, [this](const ClipKeyList& keyList) {
        if (keyList.empty()) {
            resetSelectedClips();
        }

        onSelectedItems(keyList);
    });

    projectSceneConfiguration()->clipStyleChanged().onReceive(this, [this](const ClipStyles::Style& style) {
        Q_UNUSED(style);
        emit clipStyleChanged();
        update();
    });

    projectSceneConfiguration()->stereoHeightsPrefChanged().onNotify(this, [this] {
        emit asymmetricStereoHeightsPossibleChanged();
    });

    projectSceneConfiguration()->asymmetricStereoHeightsWorkspacesChanged().onNotify(this, [this] {
        emit asymmetricStereoHeightsPossibleChanged();
    });

    workspacesManager()->currentWorkspaceChanged().onNotify(this, [this]() {
        emit asymmetricStereoHeightsPossibleChanged();
    });

    tracksViewRequestsService()->clipTitleEditRequested().onReceive(this, [this](const trackedit::ClipKey&) {
        updatePendingTitleEdit();
    });

    uiConfiguration()->currentThemeChanged().onNotify(this, [this]() {
        emit isContrastFocusBorderEnabledChanged();
    });
}

void TrackClipsListModel::onReload()
{
    ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    IF_ASSERT_FAILED(prj) {
        return;
    }

    m_allClipList = prj->clipList(m_trackId);

    //! NOTE Clips in the track may not be in order (relative to startTime), here we arrange them.
    //! Accordingly, the indexes will change, we need to keep this in mind.
    //! To identify clips, clips have a key.
    std::sort(m_allClipList.begin(), m_allClipList.end(), [](const Clip& c1, const Clip& c2) {
        return c1.startTime < c2.startTime;
    });

    //! NOTE Reload everything if the list has changed completely
    m_allClipList.onChanged(this, [this]() {
        muse::async::Async::call(this, [this]() {
            reload();
        });
    }, muse::async::Asyncable::Mode::SetReplace);

    globalContext()->playbackState()->playbackPositionChanged().onReceive(this, [this](muse::secs_t) {
        if (!globalContext()->isRecording()) {
            return;
        }
        for (const auto& rk : recordController()->recordingClipKeys()) {
            if (TrackClipItem* item = clipItemByKey(rk)) {
                updateItemMetrics(item);
            }
        }
        updateNeighborDistances();
    }, muse::async::Asyncable::Mode::SetReplace);

    // When recording ends, the playhead pin disengages: recompute so the clip
    // edge lands on the real data end together with the playhead's final seek.
    globalContext()->isRecordingChanged().onNotify(this, [this]() {
        updateItemsMetrics();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_allClipList.onItemChanged(this, [this](const Clip& clip) {
        for (size_t i = 0; i < m_allClipList.size(); ++i) {
            if (m_allClipList.at(i).key != clip.key) {
                continue;
            }
            m_allClipList[i] = clip;
            break;
        }

        // LOGDA() << "clip: " << clip.key << ", startTime: " << clip.startTime;
        TrackClipItem* item = clipItemByKey(clip.key);
        if (item) {
            item->setClip(clip);
        }

        m_context->updateSelectedItemTime();

        updateItemsMetrics();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_allClipList.onItemAdded(this, [this](const Clip& clip) {
        IF_ASSERT_FAILED(!muse::contains_if(m_allClipList, [&clip](const Clip& c) { return c.key == clip.key; })) {
            return;
        }

        ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        muse::async::NotifyList<au::trackedit::Clip> newList = prj->clipList(m_trackId);
        for (size_t i = 0; i < newList.size(); ++i) {
            if (newList.at(i).key != clip.key) {
                continue;
            }

            m_allClipList.insert(m_allClipList.begin() + i, clip);

            update();

            break;
        }
    }, muse::async::Asyncable::Mode::SetReplace);

    m_allClipList.onItemRemoved(this, [this](const Clip& clip) {
        for (auto it = m_allClipList.begin(); it != m_allClipList.end(); ++it) {
            if (it->key == clip.key) {
                m_allClipList.erase(it);
                update();
                break;
            }
        }
    }, muse::async::Asyncable::Mode::SetReplace);

    update();
}

bool TrackClipsListModel::keyboardNavigation() const
{
    return m_keyboardNavigation;
}

bool TrackClipsListModel::navigationPanelActive() const
{
    return m_navigationPanelActive;
}

void TrackClipsListModel::setNavigationPanelActive(bool active)
{
    if (m_navigationPanelActive == active) {
        return;
    }
    m_navigationPanelActive = active;
    updateReachableByKeyboard();
    emit navigationPanelActiveChanged();
}

void TrackClipsListModel::requestDelegateAt(double x)
{
    //! NOTE The trim and fade handles reach a little beyond the clip
    constexpr double edgeMargin = 5.0;
    // We do not want to create ClipItems instantly for narrow clips, usually it means that there are hundreds of them in the view
    // and a simple mouse sweep could trigger a lot of unnecessary work.
    // Clips smaller than narrowClipWidth need mouse to rest on them for m_hoverRestTimer interval before the ClipItem is created
    constexpr double narrowClipWidth = 24.0;

    const trackedit::ClipId previousHoveredClip = m_hoveredClip;
    m_hoveredClip = -1;
    m_hoverRestTimer.stop();
    // Closest clip to the pointer
    TrackClipItem* clipItem = nullptr;
    double nearest = edgeMargin;
    for (ViewTrackItem* item : std::as_const(m_items)) {
        const double distance = std::max({ item->x() - x, x - item->x() - item->width(), 0.0 });
        if (item->width() > 0.0 && distance <= nearest) {
            clipItem = static_cast<TrackClipItem*>(item);
            nearest = distance;
        }
    }
    if (clipItem) {
        m_hoveredClip = clipItem->key().key.itemId;
        if (clipItem->width() >= narrowClipWidth || clipItem->delegateRequested()) {
            clipItem->setDelegateRequested(true);
        } else {
            m_hoverRestTimer.start();
        }
    }
    startDelegateRelease(m_hoveredClip != previousHoveredClip);
}

QVariantMap TrackClipsListModel::pressHeaderWithoutClipItem(double x, bool isDataSelected)
{
    for (ViewTrackItem* item : std::as_const(m_items)) {
        auto* clipItem = static_cast<TrackClipItem*>(item);
        if (item->width() <= 0.0 || x < item->x() || x > item->x() + item->width()) {
            continue;
        }
        if (clipItem->fullViewShown()) {
            return {};
        }

        m_hoverRestTimer.stop();
        m_hoveredClip = clipItem->key().key.itemId;
        clipItem->setDelegateRequested(true);

        // preserve selected data
        const double xInClip = x - item->x();
        const double selectionEnd = clipItem->selectionStart() + std::min(clipItem->selectionWidth(), item->width());
        const bool inSelectedData = isDataSelected && xInClip >= clipItem->selectionStart() && xInClip <= selectionEnd;
        if (!inSelectedData) {
            selectClip(clipItem->key());
        }
        return { { "key", QVariant::fromValue(clipItem->key()) }, { "selected", !inSelectedData } };
    }
    return {};
}

void TrackClipsListModel::requestDelegateForHoveredClip()
{
    for (ViewTrackItem* item : std::as_const(m_items)) {
        auto* clipItem = static_cast<TrackClipItem*>(item);
        if (clipItem->key().key.itemId == m_hoveredClip) {
            clipItem->setDelegateRequested(true);
            break;
        }
    }
}

void TrackClipsListModel::startDelegateRelease(bool restart)
{
    //! NOTE Restarted when the clip under the mouse or a clip in use changed, not on every move
    //! of the mouse, which would put the release off for as long as the mouse moves
    if (restart || !m_delegateReleaseTimer.isActive()) {
        m_delegateReleaseTimer.start();
    }
}

void TrackClipsListModel::releaseHoverDelegates()
{
    m_hoveredClip = -1;
    m_hoverRestTimer.stop();
    startDelegateRelease(true);
}

void TrackClipsListModel::holdDelegate(const ClipKey& key)
{
    m_heldDelegates.insert(key.key.itemId);
    if (TrackClipItem* item = clipItemByKey(key.key)) {
        item->setDelegateRequested(true);
    }
}

void TrackClipsListModel::releaseDelegate(const ClipKey& key)
{
    m_heldDelegates.erase(key.key.itemId);
    if (m_hoveredClip == key.key.itemId) {
        m_hoveredClip = -1;
    }
    startDelegateRelease(true);
}

void TrackClipsListModel::releaseUnusedDelegates()
{
    for (ViewTrackItem* item : std::as_const(m_items)) {
        auto* clipItem = static_cast<TrackClipItem*>(item);
        const ClipId id = clipItem->key().key.itemId;
        if (clipItem->delegateRequested() && id != m_hoveredClip && !muse::contains(m_heldDelegates, id)) {
            clipItem->setDelegateRequested(false);
        }
    }
}

TrackClipItem* TrackClipsListModel::clipItemByKey(const trackedit::ClipKey& k) const
{
    return static_cast<TrackClipItem*>(itemByKey(k));
}

void TrackClipsListModel::update()
{
    std::unordered_map<ClipId, TrackClipItem*> oldItems;
    for (int row = 0; row < m_items.size(); ++row) {
        TrackClipItem* clipItem = static_cast<TrackClipItem*>(m_items[row]);
        oldItems.emplace(clipItem->key().key.itemId, clipItem);
    }

    QList<TrackClipItem*> newList;
    const auto prj = globalContext()->currentTrackeditProject();
    const auto track = prj ? prj->track(m_trackId) : std::nullopt;
    const bool isStereo = track && track->type == TrackType::Stereo;

    // Building a new list, reusing exiting clips
    for (const au::trackedit::Clip& c : m_allClipList) {
        auto it = oldItems.find(c.key.itemId);
        TrackClipItem* item = nullptr;

        const bool isNew = it == oldItems.end();
        if (!isNew) {
            item = it->second;
            oldItems.erase(it);
        } else {
            item = new TrackClipItem(this);
        }

        item->setClip(c);
        // The delegate decides how to load the clip from its position when it is created
        if (isNew) {
            updateItemMetrics(item);
        }
        newList.append(item);
    }

    // Removing deleted or moved clips
    // Item deletion should be postponed, so QML is updated correctly
    QList<TrackClipItem*> cleanupList;
    for (auto& [id, item] : oldItems) {
        int row = m_items.indexOf(item);
        if (row >= 0) {
            beginRemoveRows(QModelIndex(), row, row);
            m_items.removeAt(row);
            endRemoveRows();
        }
        cleanupList.append(item);
        // Also removing clips that were destroyed while in use
        m_heldDelegates.erase(id);
    }

    // Sorting clips with a notification for each moved clip
    for (int i = 0; i < newList.size(); ++i) {
        TrackClipItem* item = newList[i];
        if (i < m_items.size() && m_items[i] == item) {
            // TODO: is it possible to know if update is neccessary?
            QModelIndex idx = index(i);
            emit dataChanged(idx, idx);
        } else {
            // If the clip was already present, then moving
            int oldIndex = m_items.indexOf(item);
            if (oldIndex >= 0) {
                beginMoveRows(QModelIndex(), oldIndex, oldIndex, QModelIndex(), i > oldIndex ? i + 1 : i);
                m_items.move(oldIndex, i);
                endMoveRows();
            } else {
                beginInsertRows(QModelIndex(), i, i);
                m_items.insert(i, item);
                endInsertRows();
            }
        }
    }

    updateItemsMetrics();

    //! NOTE We need to update the selected items
    //! to take pointers to the items from the new list
    m_selectedItems.clear();
    onSelectedItems(selectionController()->selectedClips());

    if (m_isStereo != isStereo) {
        m_isStereo = isStereo;
        emit isStereoChanged();
    }

    updatePendingTitleEdit();

    for (TrackClipItem* item : cleanupList) {
        item->deleteLater();
    }
}

void TrackClipsListModel::updatePendingTitleEdit()
{
    const std::optional<trackedit::ClipKey> pending = tracksViewRequestsService()->pendingClipTitleEdit();
    if (!pending.has_value() || pending->trackId != m_trackId) {
        return;
    }

    if (TrackClipItem* item = clipItemByKey(*pending)) {
        item->setTitleEditRequested(true);
    }
}

void TrackClipsListModel::titleEditRequestHandled(const ClipKey& key)
{
    if (TrackClipItem* item = clipItemByKey(key.key)) {
        item->setTitleEditRequested(false);
    }

    tracksViewRequestsService()->clipTitleEditRequestHandled(key.key);
}

void TrackClipsListModel::onMoveActiveChanged()
{
    // Performance: the clips moving with a time selection don't change during a move,
    // so they are collected once when it starts instead of on every metrics update
    m_clipsMovingWithSelection.clear();
    if (moveController() && moveController()->rangeSelectionActive()) {
        m_clipsMovingWithSelection = trackeditInteraction()->rangeSelectionMoveItems().clips;
    }

    for (ViewTrackItem* item : std::as_const(m_items)) {
        item->setMovesWithSelection(muse::contains(m_clipsMovingWithSelection, item->key().key));
    }
    emit clipsChanged();
}

void TrackClipsListModel::updateItemMetrics(ViewTrackItem* viewItem)
{
    TrackClipItem* item = static_cast<TrackClipItem*>(viewItem);

    double clipStartTime = item->clipStartTime();
    double clipEndTime = item->clipEndTime();

    if (item->isDragGhost()) {
        clipStartTime += moveTimeOffset();
        clipEndTime += moveTimeOffset();
    }

    // Pin the recording clip's visual boundary to the smooth playhead: data is
    // committed in chunks, so following the committed end would make the edge
    // jump. Data ahead of the playhead is revealed as the playhead reaches it.
    bool isBeingRecorded = false;
    if (globalContext()->isRecording()) {
        for (const auto& rk : recordController()->recordingClipKeys()) {
            if (rk == item->key().key) {
                double projectedEnd = globalContext()->playbackState()->playbackPosition().to_double();
                clipEndTime = std::max(clipStartTime, projectedEnd);
                isBeingRecorded = true;
                break;
            }
        }
    }
    item->setIsBeingRecorded(isBeingRecorded);

    //! NOTE The view of the track shows neither the recording clip nor the fades
    item->setNeedsFullView(isBeingRecorded || item->fadeInDuration() > 0.0 || item->fadeOutDuration() > 0.0);

    //! NOTE The first step is to calculate the position and width
    const double cacheTime = cacheBufferPx() / m_context->zoom();
    const double cacheStartTime = m_context->frameStartTime() - cacheTime;
    const double cacheEndTime = m_context->frameEndTime() + cacheTime;

    ClipTime time;
    time.startTime = clipStartTime;
    time.endTime = clipEndTime;
    time.itemStartTime = std::max(clipStartTime, cacheStartTime);
    time.itemEndTime = std::min(clipEndTime, cacheEndTime);

    if (selectionController()->isDataSelectedOnTrack(m_trackId)) {
        time.selectionStartTime = selectionController()->dataSelectedStartTime();
        time.selectionEndTime = selectionController()->dataSelectedEndTime();
    }
    item->setMovesWithSelection(muse::contains(m_clipsMovingWithSelection, item->key().key));

    //! NOTE A clip outside the view and its buffer gets values that don't follow the view, so that
    //! scrolling, e.g. with the pinned playhead, doesn't update every clip of the track on each step
    const bool beforeView = clipEndTime <= cacheStartTime;
    if (beforeView || clipStartTime >= cacheEndTime) {
        time.itemStartTime = time.itemEndTime = beforeView ? clipEndTime : clipStartTime;
        item->setTime(time);

        const double viewWidth = std::round(m_context->timeToPosition(m_context->frameEndTime()));
        item->setX(beforeView ? -cacheBufferPx() - 1 : viewWidth + cacheBufferPx() + 1);
        item->setWidth(0);
        item->setLeftVisibleMargin(0);
        item->setRightVisibleMargin(0);
        item->setSelectionPixels(0.0, 0.0);
        item->setInView(false);
        return;
    }

    item->setInView(true);
    item->setTime(time);
    // The edges lie on device pixels, so that they stay sharp. WaveView compensates for what is left
    // to the exact position. Both edges are snapped, so that trimming one does not move the other, and
    // on a grid that scrolls as a whole, so that the clip keeps its width while scrolling.
    const double left = m_context->timeToSnappedPosition(time.itemStartTime);
    const double right = m_context->timeToSnappedPosition(time.itemEndTime);
    item->setX(left);
    item->setWidth(right - left);

    //! NOTE Uses the same integer rounding as WaveBitmapCache. Computed here rather than in QML,
    //! where it depended on the selection's position in the view and so changed on every scroll step.
    const double selectionStart = m_context->timeToPosition(m_context->selectionStartTime()) - left;
    const double selectionEnd = m_context->timeToPosition(m_context->selectionEndTime()) - left;
    //! NOTE Kept within the clip: nothing cuts off what a clip draws beside itself
    const double itemWidth = right - left;
    const double start = std::clamp(std::floor(selectionStart + 0.5), 0.0, itemWidth);
    const double end = std::clamp(std::floor(selectionEnd + 0.5), start, itemWidth);
    item->setSelectionPixels(start, end - start);
    item->setLeftVisibleMargin(std::max(m_context->frameStartTime() - time.itemStartTime, 0.0) * m_context->zoom());
    item->setRightVisibleMargin(std::max(time.itemEndTime - m_context->frameEndTime(), 0.0) * m_context->zoom());
}

void TrackClipsListModel::onItemsMetricsUpdated()
{
    updateNeighborDistances();
    updateNavigationEntries();
    updateReachableByKeyboard();
    emit clipsChanged();
}

void TrackClipsListModel::updateNeighborDistances()
{
    for (int i = 0; i < m_items.size(); ++i) {
        auto* item = static_cast<TrackClipItem*>(m_items[i]);
        const ViewTrackItem* left = i > 0 ? m_items[i - 1] : nullptr;
        const ViewTrackItem* right = i + 1 < m_items.size() ? m_items[i + 1] : nullptr;
        item->setNeighborDistances(left ? item->x() - (left->x() + left->width()) : -1.0,
                                   right ? right->x() - (item->x() + item->width()) : -1.0);
    }
}

void TrackClipsListModel::updateNavigationEntries()
{
    const TrackClipItem* first = nullptr;
    const TrackClipItem* last = nullptr;
    for (const ViewTrackItem* viewItem : m_items) {
        const auto* item = static_cast<const TrackClipItem*>(viewItem);
        if (!item->inView()) {
            continue;
        }
        if (!first || item->x() < first->x()) {
            first = item;
        }
        if (!last || item->x() > last->x()) {
            last = item;
        }
    }
    for (ViewTrackItem* viewItem : m_items) {
        auto* item = static_cast<TrackClipItem*>(viewItem);
        item->setNavigationEntry(item == first || item == last);
    }
}

//! NOTE Keyboard navigation enters a track through its first or last clip in view, and then moves between the clips in view
void TrackClipsListModel::updateReachableByKeyboard()
{
    for (ViewTrackItem* viewItem : m_items) {
        auto* item = static_cast<TrackClipItem*>(viewItem);
        item->setReachableByKeyboard(m_keyboardNavigation && item->inView() && (item->navigationEntry() || m_navigationPanelActive));
    }
}

ViewTrackItem* TrackClipsListModel::createDragGhost(const trackedit::TrackItemKey& key)
{
    TrackClipItem* item = new TrackClipItem(this);
    item->setClip(globalContext()->currentTrackeditProject()->clip(key));
    return item;
}

bool TrackClipsListModel::changeClipTitle(const ClipKey& key, const QString& newTitle)
{
    return trackeditInteraction()->changeClipTitle(key.key, newTitle);
}

void TrackClipsListModel::startClipFadeEdit(const ClipKey& key, ClipSides::Side side)
{
    clipFades()->startFadeDrag(clipsForFadeEdit(key), key.key, toTrackeditClipSide(side));
}

std::optional<au::trackedit::IClipFades::DraggedFade> TrackClipsListModel::fadeDragOf(const ClipKey& key) const
{
    const std::optional<trackedit::IClipFades::DraggedFade> drag = clipFades()->draggedFade();
    return drag && drag->leadClip == key.key ? drag : std::nullopt;
}

bool TrackClipsListModel::changeClipFade(const ClipKey& key, double duration, bool completed)
{
    const std::optional<trackedit::IClipFades::DraggedFade> drag = fadeDragOf(key);
    if (!drag) {
        return false;
    }
    if (const TrackClipItem* item = clipItemByKey(key.key)) {
        if (drag->side == ClipSide::Left) {
            const double start = item->time().startTime;
            duration = m_context->applyDetectedSnap(start + duration) - start;
        } else {
            const double end = item->time().endTime;
            duration = end - m_context->applyDetectedSnap(end - duration);
        }
    }
    const bool changed = clipFades()->changeFade(duration);
    if (!completed) {
        return changed;
    }
    return clipFades()->commitFadeDrag();
}

void TrackClipsListModel::cancelClipFadeEdit()
{
    clipFades()->cancelFadeDrag();
}

double TrackClipsListModel::findFadeGuideline(const ClipKey& key) const
{
    const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    const std::optional<trackedit::IClipFades::DraggedFade> drag = fadeDragOf(key);
    if (!drag || !prj) {
        return TimelineContext::INVALID_GUIDELINE_TIME;
    }
    const trackedit::Clip clip = prj->clip(key.key);
    if (!clip.isValid()) {
        return TimelineContext::INVALID_GUIDELINE_TIME;
    }
    const double fadeEnd = drag->side == ClipSide::Left ? clip.startTime + clip.fadeInDuration
                           : clip.endTime - clip.fadeOutDuration;
    const double guidelineTime = m_context->findGuideline(fadeEnd);
    return m_context->isGuidelineValid(guidelineTime) ? guidelineTime : TimelineContext::INVALID_GUIDELINE_TIME;
}

bool TrackClipsListModel::changeClipFadeInType(const ClipKey& key, FadeTypes::Type type)
{
    const trackedit::FadeType fadeType = toTrackeditFadeType(type);
    return changeClipsForFadeEdit(key, [this, fadeType](const trackedit::ClipKey& clipKey, bool completed) {
        return trackeditInteraction()->changeClipFadeInType(clipKey, fadeType, completed);
    }, [fadeType](const trackedit::Clip& clip) { return clip.fadeInType != fadeType; });
}

bool TrackClipsListModel::changeClipFadeOutType(const ClipKey& key, FadeTypes::Type type)
{
    const trackedit::FadeType fadeType = toTrackeditFadeType(type);
    return changeClipsForFadeEdit(key, [this, fadeType](const trackedit::ClipKey& clipKey, bool completed) {
        return trackeditInteraction()->changeClipFadeOutType(clipKey, fadeType, completed);
    }, [fadeType](const trackedit::Clip& clip) { return clip.fadeOutType != fadeType; });
}

void TrackClipsListModel::openClipFadeInLengthEdit(const ClipKey& key)
{
    openClipFadesEdit(key, ClipSides::Side::Left);
}

void TrackClipsListModel::openClipFadeOutLengthEdit(const ClipKey& key)
{
    openClipFadesEdit(key, ClipSides::Side::Right);
}

bool TrackClipsListModel::removeClipFadeIn(const ClipKey& key)
{
    return removeClipFades(key, ClipSide::Left);
}

bool TrackClipsListModel::removeClipFadeOut(const ClipKey& key)
{
    return removeClipFades(key, ClipSide::Right);
}

bool TrackClipsListModel::removeClipFades(const ClipKey& key, ClipSide side)
{
    return changeClipsForFadeEdit(key, [this, side](const trackedit::ClipKey& clipKey, bool completed) {
        return side == ClipSide::Left ? trackeditInteraction()->changeClipFadeIn(clipKey, 0.0, completed)
               : trackeditInteraction()->changeClipFadeOut(clipKey, 0.0, completed);
    });
}

bool TrackClipsListModel::changeClipsForFadeEdit(const ClipKey& key,
                                                 const std::function<bool(const trackedit::ClipKey&, bool completed)>& change,
                                                 const std::function<bool(const trackedit::Clip&)>& needsChange)
{
    ClipKeyList keys = clipsForFadeEdit(key);
    if (needsChange) {
        const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        if (!prj) {
            return false;
        }
        std::erase_if(keys, [&](const trackedit::ClipKey& clipKey) { return !needsChange(prj->clip(clipKey)); });
    }
    bool changed = false;
    for (const trackedit::ClipKey& clipKey : keys) {
        changed |= change(clipKey, &clipKey == &keys.back());
    }
    return changed;
}

void TrackClipsListModel::openClipFadesEdit(const ClipKey& key, ClipSides::Side focusedFade)
{
    selectClip(key);

    if (interactive()->isOpened(EDIT_CLIP_FADES_URI).val) {
        return;
    }

    muse::UriQuery query(EDIT_CLIP_FADES_URI);
    query.addParam("focusedFade", muse::Val(static_cast<int>(focusedFade)));

    interactive()->open(query);
}

bool TrackClipsListModel::isKeyboardTriggered() const
{
    project::IAudacityProjectPtr prj = globalContext()->currentProject();
    if (!prj) {
        return 0;
    }

    auto vs = prj->viewState();

    return muse::RealIsEqual(vs->itemEditStartTimeOffset(), -1.0);
}

void TrackClipsListModel::openClipPitchEdit(const ClipKey& key)
{
    selectClip(key);

    if (interactive()->isOpened(EDIT_PITCH_AND_SPEED_URI).val) {
        return;
    }

    muse::UriQuery query(EDIT_PITCH_AND_SPEED_URI);
    query.addParam("trackId", muse::Val(std::to_string(key.key.trackId)));
    query.addParam("clipId", muse::Val(std::to_string(key.key.itemId)));
    query.addParam("focusItemName", muse::Val("pitch"));

    interactive()->open(query);
}

void TrackClipsListModel::resetClipPitch(const ClipKey& key)
{
    trackeditInteraction()->resetClipPitch(key.key);
}

void TrackClipsListModel::openClipSpeedEdit(const ClipKey& key)
{
    selectClip(key);

    if (interactive()->isOpened(EDIT_PITCH_AND_SPEED_URI).val) {
        return;
    }

    muse::UriQuery query(EDIT_PITCH_AND_SPEED_URI);
    query.addParam("trackId", muse::Val(std::to_string(key.key.trackId)));
    query.addParam("clipId", muse::Val(std::to_string(key.key.itemId)));
    query.addParam("focusItemName", muse::Val("speed"));

    interactive()->open(query);
}

void TrackClipsListModel::resetClipSpeed(const ClipKey& key)
{
    trackeditInteraction()->resetClipSpeed(key.key);
}

bool TrackClipsListModel::asymmetricStereoHeightsPossible() const
{
    auto pref = projectSceneConfiguration()->stereoHeightsPref();
    if (pref == projectscene::StereoHeightsPref::AsymmetricStereoHeights::ALWAYS) {
        return true;
    } else if (pref == projectscene::StereoHeightsPref::AsymmetricStereoHeights::WORKSPACE_DEPENDENT) {
        std::string currentWorkspace = workspacesManager()->currentWorkspace()->name();
        if (muse::contains(projectSceneConfiguration()->asymmetricStereoHeightsWorkspaces(), currentWorkspace)) {
            return true;
        }
    }

    return false;
}

bool TrackClipsListModel::isContrastFocusBorderEnabled() const
{
    return !uiConfiguration()->isDarkMode();
}

ClipKeyList TrackClipsListModel::clipsForFadeEdit(const ClipKey& key) const
{
    return keyboardModifiers().testFlag(Qt::ControlModifier) ? ClipKeyList { key.key } : clipsForInteraction(key);
}

ClipKeyList TrackClipsListModel::clipsForInteraction(const ClipKey& key) const
{
    const auto selectedClips = selectionController()->selectedClips();
    if (!muse::contains(selectedClips, key.key)) {
        return { key.key };
    }

    return selectedClips;
}

std::optional<au::trackedit::Clip> TrackClipsListModel::currentClip(const trackedit::ClipKey& key) const
{
    //! NOTE The item is updated by the clip change notification, which can arrive after the next mouse move,
    //! so boundary edits read the clip from the project
    const auto prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return std::nullopt;
    }
    trackedit::Clip clip = prj->clip(key);
    if (!clip.isValid()) {
        return std::nullopt;
    }
    return clip;
}

bool TrackClipsListModel::trimLeftClip(const ClipKey& key, bool completed, ClipBoundary::Action action)
{
    TrackClipItem* item = clipItemByKey(key.key);
    IF_ASSERT_FAILED(item) {
        return false;
    }

    const std::optional<trackedit::Clip> currentClipData = currentClip(key.key);
    IF_ASSERT_FAILED(currentClipData) {
        return false;
    }
    const trackedit::Clip& clip = *currentClipData;

    auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return false;
    }

    auto vs = project->viewState();
    IF_ASSERT_FAILED(vs) {
        return false;
    }

    UndoPushType undoType = UndoPushType::NONE;
    double newStartTime;
    if (isKeyboardTriggered()) {
        secs_t offset = 1 / m_context->zoom();

        if (action == ClipBoundary::Action::Expand) {
            offset = -offset;
        }

        newStartTime = clip.startTime + offset;

        Direction direction = Direction::Left;
        if (action == ClipBoundary::Action::Shrink) {
            direction = Direction::Right;
        }
        bool snapEnabled = vs->isSnapEnabled();
        if (snapEnabled) {
            newStartTime = m_context->singleStepToTime(m_context->timeToPosition(newStartTime), direction, vs->snap().val);
        }

        if (vs->lastEditedClip().isValid() && vs->lastEditedClip() == key.key) {
            undoType = UndoPushType::CONSOLIDATE;
        }
    } else {
        newStartTime = m_context->mousePositionTime() - vs->itemEditStartTimeOffset();
        if (vs->isSnapEnabled()) {
            newStartTime = m_context->applySnapToTime(newStartTime);
        } else {
            newStartTime = m_context->applySnapToItem(newStartTime);
        }
    }

    double minClipTime = MIN_CLIP_WIDTH / m_context->zoom();
    double newClipTime = clip.endTime - newStartTime;
    if (newClipTime < minClipTime) {
        newStartTime = clip.endTime - minClipTime;
    }

    newStartTime = std::max(newStartTime, 0.0);

    const bool ok = trackeditInteraction()->trimClipsLeft(clipsForInteraction(key),
                                                          newStartTime - clip.startTime,
                                                          minClipTime,
                                                          completed,
                                                          undoType);

    if (ok) {
        vs->setLastEditedClip(key.key);
    }

    const std::optional<trackedit::Clip> editedClip = currentClip(key.key);
    handleAutoScroll(editedClip ? editedClip->startTime : newStartTime, completed, [this, key]() {
        trimLeftClip(key, false);
    });

    return ok;
}

bool TrackClipsListModel::trimRightClip(const ClipKey& key, bool completed, ClipBoundary::Action action)
{
    TrackClipItem* item = clipItemByKey(key.key);
    IF_ASSERT_FAILED(item) {
        return false;
    }

    const std::optional<trackedit::Clip> currentClipData = currentClip(key.key);
    IF_ASSERT_FAILED(currentClipData) {
        return false;
    }
    const trackedit::Clip& clip = *currentClipData;

    auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return false;
    }

    auto vs = project->viewState();
    if (!vs) {
        return false;
    }

    UndoPushType undoType = UndoPushType::NONE;
    double newEndTime;
    if (isKeyboardTriggered()) {
        secs_t offset = 1 / m_context->zoom();

        if (action == ClipBoundary::Action::Expand) {
            offset = -offset;
        }

        newEndTime = clip.endTime - offset;

        Direction direction = Direction::Left;
        if (action == ClipBoundary::Action::Expand) {
            direction = Direction::Right;
        }
        bool snapEnabled = vs->isSnapEnabled();
        if (snapEnabled) {
            newEndTime = m_context->singleStepToTime(m_context->timeToPosition(newEndTime), direction, vs->snap().val);
        }

        if (vs->lastEditedClip().isValid() && vs->lastEditedClip() == key.key) {
            undoType = UndoPushType::CONSOLIDATE;
        }
    } else {
        newEndTime = m_context->mousePositionTime() + vs->itemEditEndTimeOffset();
        if (vs->isSnapEnabled()) {
            newEndTime = m_context->applySnapToTime(newEndTime);
        } else {
            newEndTime = m_context->applySnapToItem(newEndTime);
        }
    }

    double minClipTime = MIN_CLIP_WIDTH / m_context->zoom();
    double newClipTime = newEndTime - clip.startTime;
    if (newClipTime < minClipTime) {
        newEndTime = clip.startTime + minClipTime;
    }

    bool ok = trackeditInteraction()->trimClipsRight(clipsForInteraction(key),
                                                     clip.endTime - newEndTime,
                                                     minClipTime,
                                                     completed,
                                                     undoType);

    if (ok) {
        vs->setLastEditedClip(key.key);
    }

    const std::optional<trackedit::Clip> editedClip = currentClip(key.key);
    handleAutoScroll(editedClip ? editedClip->endTime : newEndTime, completed, [this, key]() {
        trimRightClip(key, false);
    });

    return ok;
}

bool TrackClipsListModel::stretchLeftClip(const ClipKey& key, bool completed, ClipBoundary::Action action)
{
    TrackClipItem* item = clipItemByKey(key.key);
    IF_ASSERT_FAILED(item) {
        return false;
    }

    const std::optional<trackedit::Clip> currentClipData = currentClip(key.key);
    IF_ASSERT_FAILED(currentClipData) {
        return false;
    }
    const trackedit::Clip& clip = *currentClipData;

    auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return false;
    }

    auto vs = project->viewState();
    if (!vs) {
        return false;
    }

    UndoPushType undoType = UndoPushType::NONE;
    double newStartTime;
    if (isKeyboardTriggered()) {
        secs_t offset = 1 / m_context->zoom();

        if (action == ClipBoundary::Action::Expand) {
            offset = -offset;
        }

        newStartTime = clip.startTime + offset;

        Direction direction = Direction::Left;
        if (action == ClipBoundary::Action::Shrink) {
            direction = Direction::Right;
        }
        bool snapEnabled = vs->isSnapEnabled();
        if (snapEnabled) {
            newStartTime = m_context->singleStepToTime(m_context->timeToPosition(newStartTime), direction, vs->snap().val);
        }

        if (vs->lastEditedClip().isValid() && vs->lastEditedClip() == key.key) {
            undoType = UndoPushType::CONSOLIDATE;
        }
    } else {
        newStartTime = m_context->mousePositionTime() - vs->itemEditStartTimeOffset();
        if (vs->isSnapEnabled()) {
            newStartTime = m_context->applySnapToTime(newStartTime);
        } else {
            newStartTime = m_context->applySnapToItem(newStartTime);
        }

        const double naturalDuration = (clip.endTime - clip.startTime) / clip.speed;
        const double originalStartTime = clip.endTime - naturalDuration;
        const double snapThreshold = 8.0 / m_context->zoom();
        if (std::abs(newStartTime - originalStartTime) < snapThreshold) {
            newStartTime = originalStartTime;
        }
    }

    double minClipTime = MIN_CLIP_WIDTH / m_context->zoom();
    double newClipTime = clip.endTime - newStartTime;
    if (newClipTime < minClipTime) {
        newStartTime = clip.endTime - minClipTime;
    }

    newStartTime = std::max(newStartTime, 0.0);

    bool ok = trackeditInteraction()->stretchClipsLeft(clipsForInteraction(key),
                                                       newStartTime - clip.startTime,
                                                       minClipTime,
                                                       completed,
                                                       undoType);

    if (ok) {
        vs->setLastEditedClip(key.key);
    }

    const std::optional<trackedit::Clip> editedClip = currentClip(key.key);
    handleAutoScroll(editedClip ? editedClip->startTime : newStartTime, completed, [this, key]() {
        stretchLeftClip(key, false);
    });

    return ok;
}

bool TrackClipsListModel::stretchRightClip(const ClipKey& key, bool completed, ClipBoundary::Action action)
{
    TrackClipItem* item = clipItemByKey(key.key);
    IF_ASSERT_FAILED(item) {
        return false;
    }

    const std::optional<trackedit::Clip> currentClipData = currentClip(key.key);
    IF_ASSERT_FAILED(currentClipData) {
        return false;
    }
    const trackedit::Clip& clip = *currentClipData;

    auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return false;
    }

    auto vs = project->viewState();
    if (!vs) {
        return false;
    }

    UndoPushType undoType = UndoPushType::NONE;
    double newEndTime;
    if (isKeyboardTriggered()) {
        secs_t offset = 1 / m_context->zoom();

        if (action == ClipBoundary::Action::Expand) {
            offset = -offset;
        }

        newEndTime = clip.endTime - offset;

        Direction direction = Direction::Left;
        if (action == ClipBoundary::Action::Expand) {
            direction = Direction::Right;
        }
        bool snapEnabled = vs->isSnapEnabled();
        if (snapEnabled) {
            newEndTime = m_context->singleStepToTime(m_context->timeToPosition(newEndTime), direction, vs->snap().val);
        }

        if (vs->lastEditedClip().isValid() && vs->lastEditedClip() == key.key) {
            undoType = UndoPushType::CONSOLIDATE;
        }
    } else {
        newEndTime = m_context->mousePositionTime() + vs->itemEditEndTimeOffset();
        if (vs->isSnapEnabled()) {
            newEndTime = m_context->applySnapToTime(newEndTime);
        } else {
            newEndTime = m_context->applySnapToItem(newEndTime);
        }

        const double naturalDuration = (clip.endTime - clip.startTime) / clip.speed;
        const double originalEndTime = clip.startTime + naturalDuration;
        const double snapThreshold = 8.0 / m_context->zoom();
        if (std::abs(newEndTime - originalEndTime) < snapThreshold) {
            newEndTime = originalEndTime;
        }
    }

    double minClipTime = MIN_CLIP_WIDTH / m_context->zoom();
    double newClipTime = newEndTime - clip.startTime;
    if (newClipTime < minClipTime) {
        newEndTime = clip.startTime + minClipTime;
    }

    bool ok = trackeditInteraction()->stretchClipsRight(clipsForInteraction(key),
                                                        clip.endTime - newEndTime,
                                                        minClipTime,
                                                        completed,
                                                        undoType);

    if (ok) {
        vs->setLastEditedClip(key.key);
    }

    const std::optional<trackedit::Clip> editedClip = currentClip(key.key);
    handleAutoScroll(editedClip ? editedClip->endTime : newEndTime, completed, [this, key]() {
        stretchRightClip(key, false);
    });

    return ok;
}

void TrackClipsListModel::selectClip(const ClipKey& key)
{
    constexpr auto complete = true;

    const SelectionMode mode = selectionMode();

    if (mode == SelectionMode::Range) {
        const ItemKeys box = m_context
                             ? selectionController()->itemsTouchingBoxFromAnchor(
            m_context->mousePositionTime(), m_trackId)
                             : ItemKeys();
        if (!box.empty()) {
            selectionController()->setSelectedItems(box, complete);
            return;
        }

        selectionController()->resetSelectedLabels();
        selectionController()->setSelectedClips(ClipKeyList({ key.key }), complete);
        setFocusedItem(key);
        if (m_context) {
            selectionController()->setItemSelectionAnchor(m_context->mousePositionTime(), key.key);
        }
        return;
    }

    if (selectItemGroup(key.key, mode, complete)) {
        if (mode != SelectionMode::Toggle) {
            trackNavigationController()->setFocus(TrackFocus::track(key.key.trackId));
        }
    } else {
        if (mode == SelectionMode::Toggle) {
            if (muse::contains(selectionController()->selectedClips(), key.key)) {
                m_pendingToggleDeselect.clips = { key.key };
            } else {
                selectionController()->addSelectedClip(key.key);
            }
        } else {
            if (!muse::contains(selectionController()->selectedClips(), key.key)) {
                selectionController()->resetSelectedLabels();
                selectionController()->setSelectedClips(ClipKeyList({ key.key }), complete);
            }
        }
    }

    setFocusedItem(key);
    if (m_context) {
        selectionController()->setItemSelectionAnchor(m_context->mousePositionTime(), key.key);
    }
}

void TrackClipsListModel::handleClipRelease(const ClipKey& key)
{
    handleItemRelease(key.key);
}

void TrackClipsListModel::endEditItem(const TrackItemKey& key)
{
    TrackItemsListModel::endEditItem(key);

    m_pendingToggleDeselect = {};
}

void TrackClipsListModel::resetSelectedClips()
{
    clearSelectedItems();
    selectionController()->resetSelectedClips();
}

TrackItemKeyList TrackClipsListModel::getSelectedItemKeys() const
{
    TrackItemKeyList result = selectionController()->selectedClips();

    const std::optional<trackedit::TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (focusedItemKey && !muse::contains(result, *focusedItemKey)) {
        const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        if (prj && prj->track(focusedItemKey->trackId)->type != TrackType::Label) {
            result.insert(result.cbegin(), *focusedItemKey);
        }
    }

    return result;
}

bool TrackClipsListModel::isStereo() const
{
    return m_isStereo;
}

ClipStyles::Style TrackClipsListModel::clipStyle() const
{
    return projectSceneConfiguration()->clipStyle();
}
