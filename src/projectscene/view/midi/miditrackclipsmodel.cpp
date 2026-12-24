/*
 * Audacity: A Digital Audio Editor
 */
#include "miditrackclipsmodel.h"
#include "projectscenecommands.h"
#include "trackedit/itrackeditproject.h"

#include <algorithm>
#include <cmath>

using namespace au::projectscene;

MidiTrackClipsModel::MidiTrackClipsModel(QObject* parent)
    : QAbstractListModel(parent)
    , muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

void MidiTrackClipsModel::setTrackId(qint64 trackId)
{
    if (m_trackId == trackId) {
        return;
    }
    m_trackId = trackId;
    emit trackIdChanged();
    if (m_initialized) {
        subscribe();
    }
}

int MidiTrackClipsModel::rowCount(const QModelIndex& parent) const
{
    return parent.isValid() ? 0 : static_cast<int>(m_ids.size());
}

QHash<int, QByteArray> MidiTrackClipsModel::roleNames() const
{
    QHash<int, QByteArray> roles;
    roles[ClipIdRole] = "clipId";
    roles[StartTimeRole] = "startTime";
    roles[EndTimeRole] = "endTime";
    roles[TitleRole] = "title";
    roles[SelectedRole] = "selected";
    roles[NotesRole] = "notes";
    return roles;
}

QVariant MidiTrackClipsModel::data(const QModelIndex& index, int role) const
{
    if (!index.isValid() || index.row() < 0 || index.row() >= m_maps.size()) {
        return QVariant();
    }
    const QVariantMap& m = m_maps.at(index.row());
    switch (role) {
    case ClipIdRole: return m.value("clipId");
    case StartTimeRole: return m.value("startTime");
    case EndTimeRole: return m.value("endTime");
    case TitleRole: return m.value("title");
    case SelectedRole: return m.value("selected");
    case NotesRole: return m.value("notes");
    default: break;
    }
    return QVariant();
}

void MidiTrackClipsModel::init()
{
    if (m_initialized) {
        return;
    }
    m_initialized = true;
    subscribe();

    if (selectionController()) {
        selectionController()->clipsSelected().onReceive(this, [this](const au::trackedit::ClipKeyList&) {
            reload();
        }, muse::async::Asyncable::Mode::SetReplace);
        selectionController()->selectedTracksChanged().onReceive(this, [this](const au::trackedit::TrackIdList&) {
            reload();
        }, muse::async::Asyncable::Mode::SetReplace);
    }

    if (globalContext()) {
        globalContext()->currentTrackeditProjectChanged().onNotify(this, [this]() {
            subscribe();
        }, muse::async::Asyncable::Mode::SetReplace);
    }
}

void MidiTrackClipsModel::subscribe()
{
    if (m_hasSubscription) {
        m_clipList.disconnect(this);
        m_hasSubscription = false;
    }
    m_clipList = muse::async::NotifyList<au::trackedit::Clip>();

    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (prj && m_trackId >= 0) {
        m_clipList = prj->clipList(static_cast<au::trackedit::TrackId>(m_trackId));
        m_clipList.onChanged(this, [this]() { reload(); }, muse::async::Asyncable::Mode::SetReplace);
        m_clipList.onItemAdded(this, [this](const au::trackedit::Clip&) { reload(); }, muse::async::Asyncable::Mode::SetReplace);
        m_clipList.onItemChanged(this, [this](const au::trackedit::Clip&) { reload(); }, muse::async::Asyncable::Mode::SetReplace);
        m_clipList.onItemRemoved(this, [this](const au::trackedit::Clip&) { reload(); }, muse::async::Asyncable::Mode::SetReplace);
        m_hasSubscription = true;
    }
    reload();
}

void MidiTrackClipsModel::reload()
{
    if (m_reloading) {
        return;
    }
    m_reloading = true;
    struct ReloadGuard { bool& flag; ~ReloadGuard() { flag = false; } } guard { m_reloading };

    QList<qint64> newIds;
    QVector<QVariantMap> newMaps;

    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (prj && m_trackId >= 0) {
        const au::trackedit::TrackId tid = static_cast<au::trackedit::TrackId>(m_trackId);
        au::trackedit::Clips clips;
        if (prj->track(tid).has_value()) {
            const auto list = prj->clipList(tid);
            clips.assign(list.begin(), list.end());
        }
        const auto notes = prj->noteList(tid);
        const auto selected = selectionController() ? selectionController()->selectedClips() : au::trackedit::ClipKeyList{};

        std::sort(clips.begin(), clips.end(), [](const au::trackedit::Clip& a, const au::trackedit::Clip& b) {
            return a.startTime < b.startTime;
        });

        for (const auto& c : clips) {
            if (c.endTime <= c.startTime) {
                continue;
            }
            const bool isSel = std::find(selected.begin(), selected.end(), c.key) != selected.end();

            QVariantList noteRects;
            double minP = 127.0, maxP = 0.0;
            for (const auto& n : notes) {
                if (n.startTime >= c.startTime - 1e-6 && n.startTime < c.endTime - 1e-6) {
                    minP = std::min(minP, static_cast<double>(n.pitch));
                    maxP = std::max(maxP, static_cast<double>(n.pitch));
                }
            }
            minP = std::max(0.0, minP - 1.0);
            maxP = std::min(127.0, maxP + 1.0);
            const double pSpan = std::max(1.0, maxP - minP);
            const double dur = c.endTime - c.startTime;

            for (const auto& n : notes) {
                if (n.startTime < c.startTime - 1e-6 || n.startTime >= c.endTime - 1e-6) {
                    continue;
                }
                const double x = std::clamp((n.startTime - c.startTime) / dur, 0.0, 0.999);
                const double maxW = std::max(0.02, 1.0 - x);
                const double w = std::clamp(n.duration / dur, 0.02, maxW);
                const double y = 1.0 - (static_cast<double>(n.pitch) - minP) / pSpan;
                QVariantMap nr;
                nr["x"] = x;
                nr["w"] = w;
                nr["y"] = y;
                noteRects.push_back(nr);
            }

            QVariantMap item;
            item["clipId"] = QVariant::fromValue<qlonglong>(c.key.itemId);
            item["startTime"] = c.startTime;
            item["endTime"] = c.endTime;
            item["title"] = c.title.toQString();
            item["selected"] = isSel;
            item["notes"] = noteRects;

            newIds.push_back(c.key.itemId);
            newMaps.push_back(item);
        }
    }

    if (newIds == m_ids) {
        // Same clips in same order -> update in place so delegate instances and drags stay alive
        m_maps = newMaps;
        if (!m_maps.isEmpty()) {
            emit dataChanged(index(0, 0), index(static_cast<int>(m_maps.size()) - 1, 0));
        }
    } else {
        beginResetModel();
        m_ids = newIds;
        m_maps = newMaps;
        endResetModel();
    }
}

au::trackedit::ClipKeyList MidiTrackClipsModel::selectedKeysForTrack() const
{
    au::trackedit::ClipKeyList out;
    if (!selectionController()) {
        return out;
    }
    for (const auto& key : selectionController()->selectedClips()) {
        if (static_cast<qint64>(key.trackId) == m_trackId) {
            out.push_back(key);
        }
    }
    return out;
}

void MidiTrackClipsModel::selectClip(qint64 clipId, bool additive)
{
    if (!selectionController()) {
        return;
    }
    const au::trackedit::TrackId tid = static_cast<au::trackedit::TrackId>(m_trackId);
    const au::trackedit::ClipKey key { tid, static_cast<int64_t>(clipId) };

    selectionController()->resetDataSelection();
    selectionController()->setSelectedTracks({ tid }, true);

    au::trackedit::ClipKeyList keys = selectionController()->selectedClips();
    if (additive) {
        auto it = std::find(keys.begin(), keys.end(), key);
        if (it != keys.end()) {
            keys.erase(it);
        } else {
            keys.push_back(key);
        }
    } else {
        const bool alreadyOnly = (keys.size() == 1 && keys.front() == key);
        if (!alreadyOnly) {
            keys = { key };
        }
    }
    selectionController()->setSelectedClips(keys, true);

    if (trackNavigationController()) {
        trackNavigationController()->setFocus(au::trackedit::TrackFocus::track(tid));
    }
    reload();
}

void MidiTrackClipsModel::focusTrack()
{
    const au::trackedit::TrackId tid = static_cast<au::trackedit::TrackId>(m_trackId);
    if (selectionController()) {
        selectionController()->resetDataSelection();
        selectionController()->setSelectedTracks({ tid }, true);
    }
    if (trackNavigationController()) {
        trackNavigationController()->setFocus(au::trackedit::TrackFocus::track(tid));
    }
    reload();
}

void MidiTrackClipsModel::commitMove(qint64 draggedClipId, qreal dtSeconds, bool snapEnabled, qreal pixelsPerSecond)
{
    if (!trackeditInteraction() || m_trackId < 0 || m_committingMove) {
        return;
    }
    m_committingMove = true;
    struct CommitGuard { bool& flag; ~CommitGuard() { flag = false; } } guard { m_committingMove };

    const au::trackedit::TrackId tid = static_cast<au::trackedit::TrackId>(m_trackId);
    au::trackedit::ClipKeyList keys = selectedKeysForTrack();
    if (draggedClipId > 0) {
        const au::trackedit::ClipKey targetKey { tid, static_cast<int64_t>(draggedClipId) };
        if (std::find(keys.begin(), keys.end(), targetKey) == keys.end()) {
            keys = { targetKey };
        }
    }
    if (keys.empty()) {
        reload();
        return;
    }

    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    double minStart = 1e18;
    double maxEnd = 0.0;
    if (prj) {
        for (const auto& key : keys) {
            const auto t = prj->itemTimeSpan(key);
            if (t.has_value()) {
                minStart = std::min(minStart, static_cast<double>(t->start()));
                maxEnd = std::max(maxEnd, static_cast<double>(t->end()));
            }
        }
    }
    if (minStart > 1e17) {
        minStart = 0.0;
        maxEnd = minStart;
    }

    double dt = std::max(static_cast<double>(dtSeconds), -minStart);
    const double thresholdSec = std::clamp(8.0 / std::max(1.0, static_cast<double>(pixelsPerSecond)), 0.015, 0.5);

    if (snapEnabled && prj) {
        std::vector<double> candidates { 0.0 };
        for (const auto& tr : prj->trackList()) {
            const auto cl = prj->clipList(tr.id);
            for (const auto& c : cl) {
                if (std::find(keys.begin(), keys.end(), c.key) != keys.end()) {
                    continue;
                }
                candidates.push_back(c.startTime);
                candidates.push_back(c.endTime);
            }
        }

        const double movingDur = std::max(0.0, maxEnd - minStart);
        const double movingStart = minStart + dt;
        const double movingEnd = movingStart + movingDur;

        bool hasEdgeSnap = false;
        double bestAdjust = 0.0;
        for (double cand : candidates) {
            const double adjustStart = cand - movingStart;
            if (std::abs(adjustStart) <= thresholdSec && (!hasEdgeSnap || std::abs(adjustStart) < std::abs(bestAdjust))) {
                hasEdgeSnap = true;
                bestAdjust = adjustStart;
            }
            const double adjustEnd = cand - movingEnd;
            if (std::abs(adjustEnd) <= thresholdSec && (!hasEdgeSnap || std::abs(adjustEnd) < std::abs(bestAdjust))) {
                hasEdgeSnap = true;
                bestAdjust = adjustEnd;
            }
        }

        if (hasEdgeSnap) {
            dt = std::max(dt + bestAdjust, -minStart);
        } else {
            const double bpm = prj->timeSignature().tempo > 0.0 ? prj->timeSignature().tempo : 120.0;
            const double step = 0.25 * (60.0 / bpm);
            if (step > 1e-6) {
                const double gridDt = std::round(dt / step) * step;
                if (std::abs(gridDt - dt) <= thresholdSec) {
                    dt = std::max(gridDt, -minStart);
                }
            }
        }
    }

    dt = std::max(dt, -minStart);
    if (std::abs(dt) > 1e-7) {
        trackeditInteraction()->moveClips(keys, au::trackedit::secs_t(dt), 0);
    }
    reload();
}

void MidiTrackClipsModel::createMidiRegionAt(qreal beginTime)
{
    if (!trackeditInteraction() || m_trackId < 0) {
        return;
    }
    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    const double tempo = (prj && prj->timeSignature().tempo > 0.0) ? prj->timeSignature().tempo : 120.0;
    const int upper = (prj && prj->timeSignature().upper > 0) ? prj->timeSignature().upper : 4;
    const double barDur = std::max(0.25, upper * (60.0 / tempo));
    const double startT = std::max(0.0, static_cast<double>(beginTime));

    trackeditInteraction()->createMidiRegion(static_cast<au::trackedit::TrackId>(m_trackId), startT, barDur);
    reload();
}

void MidiTrackClipsModel::copySelected()
{
    const auto keys = selectedKeysForTrack();
    if (!keys.empty() && trackeditInteraction()) {
        trackeditInteraction()->copyItems(keys, {});
    }
}

void MidiTrackClipsModel::cutSelected()
{
    const auto keys = selectedKeysForTrack();
    if (!keys.empty() && trackeditInteraction()) {
        trackeditInteraction()->cutItems(keys, {}, false);
        reload();
    }
}

void MidiTrackClipsModel::deleteSelected()
{
    const auto keys = selectedKeysForTrack();
    if (!keys.empty() && trackeditInteraction()) {
        trackeditInteraction()->removeClips(keys, false);
        reload();
    }
}

void MidiTrackClipsModel::pasteAtTime(qreal beginTime)
{
    if (trackeditInteraction()) {
        trackeditInteraction()->pasteFromClipboard(au::trackedit::secs_t(std::max(0.0, static_cast<double>(beginTime))), false, false);
        reload();
    }
}

MidiClipContextMenuModel::MidiClipContextMenuModel(QObject* parent)
    : AbstractMenuModel(parent)
{
}

void MidiClipContextMenuModel::setClipsModel(QObject* model)
{
    if (m_clipsModel == model) {
        return;
    }
    m_clipsModel = model;
    emit clipsModelChanged();
    load();
}

void MidiClipContextMenuModel::setContextTime(qreal t)
{
    if (qFuzzyCompare(m_contextTime, t)) {
        return;
    }
    m_contextTime = t;
    emit contextTimeChanged();
}

muse::uicomponents::MenuItem* MidiClipContextMenuModel::actionItem(const QString& id, const muse::TranslatableString& title, bool enabled)
{
    auto* item = new muse::uicomponents::MenuItem(this);
    item->setId(id);
    item->setTitle(title);
    item->setEnabled(enabled);
    return item;
}

void MidiClipContextMenuModel::load()
{
    AbstractMenuModel::load();
    const auto* model = qobject_cast<const MidiTrackClipsModel*>(m_clipsModel);
    const bool hasClips = model && model->rowCount() > 0;

    muse::uicomponents::MenuItemList items {
        actionItem("copy", muse::TranslatableString("trackedit", "Copy"), hasClips),
        actionItem("cut", muse::TranslatableString("trackedit", "Cut"), hasClips),
        actionItem("paste", muse::TranslatableString("trackedit", "Paste"), true),
        makeSeparator(),
        actionItem("create-region", muse::TranslatableString("trackcontextmenu", "Create MIDI Region"), true),
        actionItem("piano-roll", muse::TranslatableString("trackcontextmenu", "Open in piano roll"), true),
        makeSeparator(),
        actionItem("delete", muse::TranslatableString("trackedit", "Delete"), hasClips)
    };
    setItems(items);
}

void MidiClipContextMenuModel::handleMenuItem(const QString& itemId)
{
    auto* model = qobject_cast<MidiTrackClipsModel*>(m_clipsModel);
    if (!model) {
        return;
    }

    const QByteArray id = itemId.toUtf8();
    if (id == "copy") {
        model->copySelected();
    } else if (id == "cut") {
        model->cutSelected();
    } else if (id == "paste") {
        model->pasteAtTime(m_contextTime);
    } else if (id == "create-region") {
        model->createMidiRegionAt(m_contextTime);
    } else if (id == "delete") {
        model->deleteSelected();
    } else if (id == "piano-roll") {
        commandDispatcher()->dispatch(PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_COMMAND);
    }
}