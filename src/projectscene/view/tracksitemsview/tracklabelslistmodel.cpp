/*
* Audacity: A Digital Audio Editor
*/
#include "tracklabelslistmodel.h"

#include <algorithm>

#include "global/async/async.h"

#include "types/projectscenetypes.h"

#include "log.h"

using namespace au::projectscene;
using namespace au::trackedit;

static constexpr double EDGE_COLLAPSE_SNAP_PX = 4.0;
static constexpr double SHARED_STALK_TOLERANCE_PX = 2.0;

TrackLabelsListModel::TrackLabelsListModel(QObject* parent)
    : TrackItemsListModel(parent)
{
}

void TrackLabelsListModel::onInit()
{
    if (moveController()) {
        connect(moveController(), &TrackItemsMoveController::activeChanged, this, [this] {
            if (!moveController()->active()) {
                m_pendingToggleDeselect = {};
            }
        });
    }

    selectionController()->labelsSelected().onReceive(this, [this](const LabelKeyList& keyList) {
        if (keyList.empty()) {
            resetSelectedLabels();
        }

        onSelectedItems(keyList);
    });

    tracksViewRequestsService()->labelTitleEditRequested().onReceive(this, [this](const trackedit::LabelKey&) {
        updatePendingTitleEdit();
    });
}

void TrackLabelsListModel::onReload()
{
    ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    IF_ASSERT_FAILED(prj) {
        return;
    }

    m_allLabelList = prj->labelList(m_trackId);

    //! NOTE Labels in the track may not be in order (relative to startTime), here we arrange them.
    std::sort(m_allLabelList.begin(), m_allLabelList.end(), [](const Label& l1, const Label& l2) {
        return l1.startTime < l2.startTime;
    });

    //! NOTE Reload everything if the list has changed completely
    m_allLabelList.onChanged(this, [this]() {
        muse::async::Async::call(this, [this]() {
            reload();
        });
    }, muse::async::Asyncable::Mode::SetReplace);

    m_allLabelList.onItemChanged(this, [this](const Label& label) {
        for (size_t i = 0; i < m_allLabelList.size(); ++i) {
            if (m_allLabelList.at(i).key != label.key) {
                continue;
            }
            m_allLabelList[i] = label;
            break;
        }

        TrackLabelItem* item = labelItemByKey(label.key);
        if (item) {
            item->setLabel(label);
        }

        m_context->updateSelectedItemTime();

        updateItemsMetrics();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_allLabelList.onItemAdded(this, [this](const Label& label) {
        ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        muse::async::NotifyList<au::trackedit::Label> newList = prj->labelList(m_trackId);
        for (size_t i = 0; i < newList.size(); ++i) {
            if (newList.at(i).key != label.key) {
                continue;
            }

            m_allLabelList.insert(m_allLabelList.begin() + i, label);

            update();

            break;
        }
    }, muse::async::Asyncable::Mode::SetReplace);

    m_allLabelList.onItemRemoved(this, [this](const Label& label) {
        for (auto it = m_allLabelList.begin(); it != m_allLabelList.end(); ++it) {
            if (it->key == label.key) {
                m_allLabelList.erase(it);
                update();
                break;
            }
        }
    }, muse::async::Asyncable::Mode::SetReplace);

    update();
}

void TrackLabelsListModel::update()
{
    std::unordered_map<LabelId, TrackLabelItem*> oldItems;
    for (int row = 0; row < m_items.size(); ++row) {
        TrackLabelItem* labelItem = static_cast<TrackLabelItem*>(m_items[row]);
        oldItems.emplace(labelItem->key().key.itemId, labelItem);
    }

    QList<TrackLabelItem*> newList;

    // Building a new list, reusing existing labels
    for (const au::trackedit::Label& l : m_allLabelList) {
        auto it = oldItems.find(l.key.itemId);
        TrackLabelItem* item = nullptr;

        if (it != oldItems.end()) {
            item = it->second;
            oldItems.erase(it);
        } else {
            item = new TrackLabelItem(this);
        }

        item->setLabel(l);
        newList.append(item);
    }

    // Removing deleted or moved labels
    // Item deletion should be postponed, so QML is updated correctly
    QList<TrackLabelItem*> cleanupList;
    for (auto& [id, item] : oldItems) {
        int row = m_items.indexOf(item);
        if (row >= 0) {
            beginRemoveRows(QModelIndex(), row, row);
            m_items.removeAt(row);
            endRemoveRows();
        }
        cleanupList.append(item);
    }

    // Sorting labels with a notification for each moved label
    for (int i = 0; i < newList.size(); ++i) {
        TrackLabelItem* item = newList[i];
        if (i < m_items.size() && m_items[i] == item) {
            // TODO: is it possible to know if update is neccessary?
            QModelIndex idx = index(i);
            emit dataChanged(idx, idx);
        } else {
            // If the label was already present, then moving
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

    if (selectionController()) {
        onSelectedItems(selectionController()->selectedLabels());
    }

    updatePendingTitleEdit();

    for (TrackLabelItem* item : cleanupList) {
        item->deleteLater();
    }
}

void TrackLabelsListModel::updatePendingTitleEdit()
{
    if (!tracksViewRequestsService()) {
        return;
    }

    const std::optional<trackedit::LabelKey> pending = tracksViewRequestsService()->pendingLabelTitleEdit();
    if (!pending.has_value() || pending->trackId != m_trackId) {
        return;
    }

    TrackLabelItem* item = labelItemByKey(*pending);
    if (item) {
        item->setTitleEditRequested(true);
    }
}

void TrackLabelsListModel::titleEditRequestHandled(const LabelKey& key)
{
    TrackLabelItem* item = labelItemByKey(key.key);
    if (item) {
        item->setTitleEditRequested(false);
    }

    tracksViewRequestsService()->labelTitleEditRequestHandled(key.key);
}

void TrackLabelsListModel::updateItemMetrics(ViewTrackItem* viewItem)
{
    TrackLabelItem* item = static_cast<TrackLabelItem*>(viewItem);

    ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return;
    }

    trackedit::Label label = prj->label(item->key().key);
    if (!label.isValid()) {
        return;
    }

    if (item->isDragGhost()) {
        label.startTime += moveTimeOffset();
        label.endTime += moveTimeOffset();
    }

    //! NOTE The first step is to calculate the position and width
    LabelTime time;
    time.startTime = label.startTime;
    time.endTime = label.endTime;
    time.itemStartTime = label.startTime;
    time.itemEndTime = label.endTime;

    if (selectionController() && selectionController()->isDataSelectedOnTrack(m_trackId)) {
        time.selectionStartTime = selectionController()->dataSelectedStartTime();
        time.selectionEndTime = selectionController()->dataSelectedEndTime();
    }

    item->setTime(time);
    item->setX(m_context->timeToPosition(time.itemStartTime));
    item->setWidth((time.itemEndTime - time.itemStartTime) * m_context->zoom());
    item->setLeftVisibleMargin(std::max(m_context->frameStartTime() - time.itemStartTime, 0.0) * m_context->zoom());
    item->setRightVisibleMargin(std::max(time.itemEndTime - m_context->frameEndTime(), 0.0) * m_context->zoom());
}

ViewTrackItem* TrackLabelsListModel::createDragGhost(const trackedit::TrackItemKey& key)
{
    TrackLabelItem* item = new TrackLabelItem(this);
    item->setLabel(globalContext()->currentTrackeditProject()->label(key));
    return item;
}

TrackItemKeyList TrackLabelsListModel::getSelectedItemKeys() const
{
    TrackItemKeyList result = selectionController()->selectedLabels();

    const std::optional<trackedit::TrackItemKey> focusedItemKey = trackNavigationController()->focus().itemKey();
    if (focusedItemKey && !muse::contains(result, *focusedItemKey)) {
        const ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
        if (prj && prj->track(focusedItemKey->trackId)->type == TrackType::Label) {
            result.insert(result.cbegin(), *focusedItemKey);
        }
    }

    return result;
}

void TrackLabelsListModel::selectLabel(const LabelKey& key)
{
    if (key.key.trackId != m_trackId) {
        return;
    }

    const SelectionMode mode = selectionMode();

    if (mode == SelectionMode::Range) {
        const ItemKeys box = m_context
                             ? selectionController()->itemsTouchingBoxFromAnchor(
            m_context->mousePositionTime(), m_trackId)
                             : ItemKeys();
        if (!box.empty()) {
            selectionController()->resetDataSelection();
            selectionController()->setSelectedItems(box, true);
            m_needToSelectTracksData = false;
            return;
        }

        selectionController()->resetDataSelection();
        selectionController()->resetSelectedClips();
        selectionController()->setSelectedLabels(LabelKeyList({ key.key }), true);
        setFocusedItem(key);
        if (m_context) {
            selectionController()->setItemSelectionAnchor(m_context->mousePositionTime(), key.key);
        }
        m_needToSelectTracksData = false;
        return;
    }

    //! NOTE As with a clip: a label pressed within the time selection is not selected, dragging it moves the selection
    if (isWithinTimeSelection(key)) {
        setFocusedItem(key);
        m_needToSelectTracksData = false;
        return;
    }

    if (trackeditInteraction()->itemGroupId(key.key) != -1) {
        if (!selectionController()->timeSelectionIsEmpty()) {
            selectionController()->resetDataSelection();
        }
        selectItemGroup(key.key, mode, true);
        m_needToSelectTracksData = false;
        setFocusedItem(key);
        if (m_context) {
            selectionController()->setItemSelectionAnchor(m_context->mousePositionTime(), key.key);
        }
        return;
    }

    if (mode == SelectionMode::Toggle) {
        if (muse::contains(selectionController()->selectedLabels(), key.key)) {
            m_pendingToggleDeselect.labels = { key.key };
        } else {
            if (!selectionController()->timeSelectionIsEmpty()) {
                selectionController()->resetDataSelection();
            }
            selectionController()->addSelectedLabel(key.key);
        }
    } else {
        if (!muse::contains(selectionController()->selectedLabels(), key.key)) {
            selectionController()->resetDataSelection();
            selectionController()->resetSelectedClips();
            selectionController()->setSelectedLabels(LabelKeyList({ key.key }), true);
        }
    }

    setFocusedItem(key);
    if (m_context) {
        selectionController()->setItemSelectionAnchor(m_context->mousePositionTime(), key.key);
    }
    m_needToSelectTracksData = false;
}

void TrackLabelsListModel::selectLabelWithSharedStalk(const LabelKey& key, bool rightSide)
{
    if (key.key.trackId != m_trackId) {
        return;
    }

    const TrackLabelItem* grabbed = labelItemByKey(key.key);
    if (!grabbed) {
        return;
    }

    const double grabbedEdge = rightSide ? grabbed->time().endTime : grabbed->time().startTime;
    const double tolerance = SHARED_STALK_TOLERANCE_PX / m_context->zoom();

    LabelKeyList keys { key.key };
    for (const ViewTrackItem* viewItem : m_items) {
        const TrackLabelItem* other = static_cast<const TrackLabelItem*>(viewItem);
        if (!other || other->key().key == key.key) {
            continue;
        }

        if (std::abs(other->time().startTime - grabbedEdge) < tolerance
            || std::abs(other->time().endTime - grabbedEdge) < tolerance) {
            keys.push_back(other->key().key);
        }
    }

    const SelectionMode mode = selectionMode();
    if (keys.size() == 1 || mode == SelectionMode::Range || isWithinTimeSelection(key)) {
        selectLabel(key);
        return;
    }

    if (mode == SelectionMode::Toggle) {
        const LabelKeyList selectedLabels = selectionController()->selectedLabels();
        const bool allSelected = std::all_of(keys.begin(), keys.end(), [&selectedLabels](const trackedit::LabelKey& labelKey) {
            return muse::contains(selectedLabels, labelKey);
        });
        if (allSelected) {
            m_pendingToggleDeselect.labels = keys;
        } else {
            if (!selectionController()->timeSelectionIsEmpty()) {
                selectionController()->resetDataSelection();
            }
            for (const trackedit::LabelKey& labelKey : keys) {
                selectionController()->addSelectedLabel(labelKey);
            }
        }
    } else {
        selectionController()->resetDataSelection();
        selectionController()->resetSelectedClips();
        selectionController()->setSelectedLabels(keys, true);
    }

    setFocusedItem(key);
    m_needToSelectTracksData = false;
}

void TrackLabelsListModel::resetSelectedLabels()
{
    clearSelectedItems();
    selectionController()->resetSelectedLabels();
}

bool TrackLabelsListModel::changeLabelTitle(const LabelKey& key, const QString& newTitle)
{
    return trackeditInteraction()->changeLabelTitle(key.key, muse::String::fromQString(newTitle));
}

void TrackLabelsListModel::toggleTracksDataSelectionByLabel(const LabelKey& key)
{
    if (key.key.trackId != m_trackId) {
        return;
    }

    if (muse::contains(m_pendingToggleDeselect.labels, key.key)) {
        handleItemRelease(key.key);
        return;
    }

    if (!m_needToSelectTracksData) {
        m_needToSelectTracksData = true;
        return;
    }

    TrackLabelItem* labelItem = labelItemByKey(key.key);
    if (!labelItem || labelItem->isEditing()) {
        return;
    }

    TrackIdList selectedTracksIds = selectionController()->selectedTracks();

    if (labelItem->selected() && selectedTracksIds.size() == 1 && selectedTracksIds.front() == key.key.trackId) {
        selectTracksDataFromLabelRange(key);
    } else {
        resetSelectedTracksData();
        selectionController()->setSelectedTracks({ key.key.trackId }, true);
    }
}

double TrackLabelsListModel::findGuideline(const TrackItemKey& key, DirectionType::Direction direction) const
{
    const ViewTrackItem* item = itemByKey(key.key);
    if (item && !muse::RealIsEqual(item->time().startTime, item->time().endTime)) {
        if (direction == DirectionType::Direction::Right && muse::RealIsEqual(item->time().endTime, m_editedLabelStartTime)) {
            direction = DirectionType::Direction::Left;
        } else if (direction == DirectionType::Direction::Left && muse::RealIsEqual(item->time().startTime, m_editedLabelEndTime)) {
            direction = DirectionType::Direction::Right;
        }
    }

    return TrackItemsListModel::findGuideline(key, direction);
}

bool TrackLabelsListModel::stretchLabelLeft(const LabelKey& key, const LabelKey& leftLinkedLabel, bool unlink, bool completed)
{
    auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return false;
    }

    auto vs = project->viewState();
    IF_ASSERT_FAILED(vs) {
        return false;
    }

    double newStartTime = m_context->mousePositionTime() - vs->itemEditStartTimeOffset();
    if (vs->isSnapEnabled()) {
        newStartTime = m_context->applySnapToTime(newStartTime);
    } else {
        newStartTime = m_context->applySnapToItem(newStartTime);
    }

    if (std::abs(newStartTime - m_editedLabelEndTime) * m_context->zoom() < EDGE_COLLAPSE_SNAP_PX) {
        newStartTime = m_editedLabelEndTime;
    }

    bool ok = trackeditInteraction()->stretchLabelLeft(key.key, newStartTime, completed);

    if (ok && !unlink && leftLinkedLabel.isValid()) {
        ok = trackeditInteraction()->stretchLabelRight(leftLinkedLabel.key, newStartTime, completed);
    }

    if (ok && isTrackDataSelected()) {
        doSelectTracksData(key);
    }

    handleAutoScroll(newStartTime, completed || !ok, [this, key, leftLinkedLabel, unlink]() {
        stretchLabelLeft(key, leftLinkedLabel, unlink, false);
    });

    return ok;
}

bool TrackLabelsListModel::stretchLabelRight(const LabelKey& key, const LabelKey& rightLinkedLabel, bool unlink, bool completed)
{
    auto project = globalContext()->currentProject();
    IF_ASSERT_FAILED(project) {
        return false;
    }

    auto vs = project->viewState();
    IF_ASSERT_FAILED(vs) {
        return false;
    }

    double newEndTime = m_context->mousePositionTime() + vs->itemEditEndTimeOffset();
    if (vs->isSnapEnabled()) {
        newEndTime = m_context->applySnapToTime(newEndTime);
    } else {
        newEndTime = m_context->applySnapToItem(newEndTime);
    }

    if (std::abs(newEndTime - m_editedLabelStartTime) * m_context->zoom() < EDGE_COLLAPSE_SNAP_PX) {
        newEndTime = m_editedLabelStartTime;
    }

    bool ok = trackeditInteraction()->stretchLabelRight(key.key, newEndTime, completed);

    if (ok && !unlink && rightLinkedLabel.isValid()) {
        ok = trackeditInteraction()->stretchLabelLeft(rightLinkedLabel.key, newEndTime, completed);
    }

    if (ok && isTrackDataSelected()) {
        doSelectTracksData(key);
    }

    handleAutoScroll(newEndTime, completed || !ok, [this, key, rightLinkedLabel, unlink]() {
        stretchLabelRight(key, rightLinkedLabel, unlink, false);
    });

    return ok;
}

void TrackLabelsListModel::startEditItem(const TrackItemKey& key)
{
    trackeditInteraction()->resetLabelStretchState();

    if (const ViewTrackItem* item = itemByKey(key.key)) {
        m_editedLabelStartTime = item->time().startTime;
        m_editedLabelEndTime = item->time().endTime;
    }

    TrackItemsListModel::startEditItem(key);
}

void TrackLabelsListModel::endEditItem(const TrackItemKey& key)
{
    TrackItemsListModel::endEditItem(key);

    trackeditInteraction()->resetLabelStretchState();

    m_pendingToggleDeselect = {};
}

TrackLabelItem* TrackLabelsListModel::labelItemByKey(const trackedit::LabelKey& k) const
{
    return static_cast<TrackLabelItem*>(itemByKey(k));
}

void TrackLabelsListModel::selectTracksDataFromLabelRange(const LabelKey& key)
{
    TrackLabelItem* labelItem = labelItemByKey(key.key);
    if (!labelItem || labelItem->isEditing() || labelItem->isPoint()) {
        return;
    }

    auto selectedLabels = selectionController()->selectedLabels();

    if (selectedLabels.size() > 1 || !muse::contains(selectionController()->selectedLabels(), key.key)) {
        return;
    }

    doSelectTracksData(key);
}

void TrackLabelsListModel::doSelectTracksData(const LabelKey& key)
{
    ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!prj) {
        return;
    }

    trackedit::Label label = prj->label(key.key);
    if (!label.isValid()) {
        return;
    }

    selectionController()->setSelectedAllAudioData(label.startTime, label.endTime);
}

bool TrackLabelsListModel::isWithinTimeSelection(const LabelKey& key) const
{
    return !selectionController()->timeSelectionIsEmpty()
           && muse::contains(selectionController()->selectedTracks(), key.key.trackId)
           && muse::contains(selectionController()->labelsIntersectingRangeSelection(), key.key);
}

bool TrackLabelsListModel::isTrackDataSelected() const
{
    return !selectionController()->selectedTracks().empty() && !selectionController()->timeSelectionIsEmpty();
}

void TrackLabelsListModel::resetSelectedTracksData()
{
    selectionController()->resetSelectedTracks();
    selectionController()->resetDataSelection();
}
