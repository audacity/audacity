/*
 * Audacity: A Digital Audio Editor
 */
#include "pianorollview.h"

#include <algorithm>
#include <cmath>
#include <limits>

#include <QContextMenuEvent>
#include <QHoverEvent>
#include <QKeyEvent>
#include <QMouseEvent>
#include <QPainter>
#include <QPainterPath>
#include <QWheelEvent>
#include <QtMath>

#include "framework/global/types/uri.h"
#include "framework/global/types/val.h"
#include "project/projectcommands.h"
#include "au3-midi-track/NoteAuditioner.h"

#include "pianokeyboardview.h"

using namespace au::projectscene;
using namespace au::trackedit;

namespace {
constexpr qreal RESIZE_EDGE_PX = 6.0;
struct ClipboardNote
{
    double relStart = 0.0;
    double duration = 0.1;
    int pitch = 60;
    int velocity = 100;
    int channel = 0;
};

std::vector<ClipboardNote> s_noteClipboard;
}

PianoRollView::PianoRollView(QQuickItem* parent)
    : QQuickPaintedItem(parent)
    , muse::Contextable(muse::iocCtxForQmlObject(this))
{
    setAcceptedMouseButtons(Qt::LeftButton | Qt::RightButton);
    setAcceptHoverEvents(true);
    setFlag(QQuickItem::ItemIsFocusScope, true);
    setCursor(Qt::CrossCursor);
    connect(this, &QQuickItem::heightChanged, this, [this]() {
        emit gridHeightChanged();
        update();
    });
}

double PianoRollView::noteTimeToLocalX(double time, double startTime, double pixelsPerSecond)
{
    return (time - startTime) * pixelsPerSecond;
}

double PianoRollView::localXToNoteTime(double x, double startTime, double pixelsPerSecond)
{
    return pixelsPerSecond > 0.0 ? startTime + x / pixelsPerSecond : startTime;
}

double PianoRollView::pitchToY(int pitch, int bottomPitch, qreal rowHeight, qreal gridHeight)
{
    return gridHeight - static_cast<double>(pitch - bottomPitch + 1) * rowHeight;
}

int PianoRollView::yToPitch(qreal y, int bottomPitch, qreal rowHeight, qreal gridHeight)
{
    if (rowHeight <= 0.0) {
        return std::clamp(bottomPitch, 0, 127);
    }
    const int pitch = bottomPitch + static_cast<int>(std::floor((gridHeight - y) / rowHeight));
    return std::clamp(pitch, 0, 127);
}

double PianoRollView::snapTimeToGrid(double time, double gridDuration, bool enabled)
{
    if (!enabled || gridDuration <= 0.0) {
        return std::max(0.0, time);
    }
    const double snapped = std::round(time / gridDuration) * gridDuration;
    return std::max(0.0, snapped);
}

double PianoRollView::clampNoteDuration(double duration)
{
    return std::max(static_cast<double>(MIN_NOTE_DURATION), duration);
}

void PianoRollView::setTrackId(qint64 trackId)
{
    if (m_trackId == trackId) {
        return;
    }
    m_trackId = trackId;
    m_selectedIds.clear();
    m_initialPitchFitDone = false;
    emit trackIdChanged();
    notifyDataAndSelectionChanged();
    if (m_initialized) {
        loadNotes();
    }
}

void PianoRollView::setStartTime(qreal t)
{
    if (qFuzzyCompare(m_startTime, t)) {
        return;
    }
    m_startTime = t;
    emit startTimeChanged();
    update();
}

void PianoRollView::setPixelsPerSecond(qreal pps)
{
    pps = std::clamp(pps, 1.0, 200000.0);
    if (qFuzzyCompare(m_pixelsPerSecond, pps)) {
        return;
    }
    m_pixelsPerSecond = pps;
    emit pixelsPerSecondChanged();
    update();
}

void PianoRollView::setRowHeight(qreal h)
{
    h = std::clamp(h, 3.0, 40.0);
    if (qFuzzyCompare(m_rowHeight, h)) {
        return;
    }
    // Keep the pitch at vertical center stable while zooming
    const double centerPitch = m_bottomPitch + (gridHeight() / m_rowHeight) * 0.5;
    m_rowHeight = h;
    m_bottomPitch = static_cast<int>(std::llround(centerPitch - (gridHeight() / h) * 0.5));
    m_bottomPitch = std::clamp(m_bottomPitch, 0, 127);
    emit rowHeightChanged();
    emit bottomPitchChanged();
    update();
}

void PianoRollView::setBottomPitch(int pitch)
{
    pitch = std::clamp(pitch, 0, 127);
    if (m_bottomPitch == pitch) {
        return;
    }
    m_bottomPitch = pitch;
    emit bottomPitchChanged();
    update();
}

void PianoRollView::setVelocityLaneHeight(qreal h)
{
    h = std::clamp(h, 0.0, 300.0);
    if (qFuzzyCompare(m_velocityLaneHeight, h)) {
        return;
    }
    m_velocityLaneHeight = h;
    emit velocityLaneHeightChanged();
    emit gridHeightChanged();
    update();
}

void PianoRollView::setGridDuration(qreal d)
{
    d = std::max(0.0, d);
    if (qFuzzyCompare(m_gridDuration, d)) {
        return;
    }
    m_gridDuration = d;
    emit gridDurationChanged();
    update();
}

void PianoRollView::setSnapEnabled(bool enabled)
{
    if (m_snapEnabled == enabled) {
        return;
    }
    m_snapEnabled = enabled;
    emit snapEnabledChanged();
}
void PianoRollView::setAuditionEnabled(bool enabled)
{
    if (m_auditionEnabled == enabled) {
        return;
    }
    m_auditionEnabled = enabled;
    emit auditionEnabledChanged();
}

void PianoRollView::setPlayheadTime(qreal t)
{
    if (qFuzzyCompare(m_playheadTime, t)) {
        return;
    }
    m_playheadTime = t;
    emit playheadTimeChanged();
    update();
}


void PianoRollView::setToolMode(int mode)
{
    mode = std::clamp(mode, 0, 1);
    if (m_toolMode == mode) {
        return;
    }
    m_toolMode = mode;
    emit toolModeChanged();
    setCursor(mode == 1 ? Qt::ArrowCursor : Qt::CrossCursor);
}

void PianoRollView::setDefaultVelocity(int velocity)
{
    velocity = std::clamp(velocity, MIDI_VELOCITY_MIN, MIDI_VELOCITY_MAX);
    if (m_defaultVelocity == velocity) {
        return;
    }
    m_defaultVelocity = velocity;
    emit defaultVelocityChanged();
}

void PianoRollView::setDefaultNoteDuration(qreal d)
{
    d = std::max(0.0, d);
    if (qFuzzyCompare(m_defaultNoteDuration, d)) {
        return;
    }
    m_defaultNoteDuration = d;
    emit defaultNoteDurationChanged();
}

void PianoRollView::setBackgroundColor(const QColor& c) { if (m_backgroundColor != c) { m_backgroundColor = c; emit colorsChanged(); update(); } }
void PianoRollView::setNoteColor(const QColor& c) { if (m_noteColor != c) { m_noteColor = c; emit colorsChanged(); update(); } }
void PianoRollView::setSelectedNoteColor(const QColor& c) { if (m_selectedNoteColor != c) { m_selectedNoteColor = c; emit colorsChanged(); update(); } }

QVariantList PianoRollView::selectedPitches() const
{
    std::set<int> pitches;
    for (const Note& n : m_noteList) {
        if (isSelected(n.key.itemId)) {
            pitches.insert(n.pitch);
        }
    }
    QVariantList result;
    for (const int p : pitches) {
        result.append(p);
    }
    return result;
}

void PianoRollView::init()
{
    if (m_initialized) {
        return;
    }
    m_initialized = true;

    if (globalContext()) {
        globalContext()->currentTrackeditProjectChanged().onNotify(this, [this]() {
            m_selectedIds.clear();
            subscribeProjectChannels();
            loadNotes();
            reloadTempo();
            notifyDataAndSelectionChanged();
        }, muse::async::Asyncable::Mode::SetReplace);
    }

    subscribeProjectChannels();
    loadNotes();
    reloadTempo();
    notifyDataAndSelectionChanged();
}

void PianoRollView::subscribeProjectChannels()
{
    m_trackChangedChannel.disconnect(this);
    m_trackRemovedChannel.disconnect(this);
    m_trackChangedChannel = muse::async::Channel<trackedit::Track>();
    m_trackRemovedChannel = muse::async::Channel<trackedit::Track>();

    const trackedit::ITrackeditProjectPtr prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj) {
        return;
    }

    m_trackChangedChannel = prj->trackChanged();
    m_trackChangedChannel.onReceive(this, [this](const trackedit::Track& t) {
        if (static_cast<qint64>(t.id) == m_trackId) {
            m_auditionInstrumentRef = t.instrument.toStdString();
            if (m_dragKind == DragKind::None) {
                reloadNotesData();
            }
        }
    }, muse::async::Asyncable::Mode::SetReplace);

    m_trackRemovedChannel = prj->trackRemoved();
    m_trackRemovedChannel.onReceive(this, [this](const trackedit::Track& t) {
        if (static_cast<qint64>(t.id) != m_trackId) {
            return;
        }
        m_dragKind = DragKind::None;
        m_dragOriginalNotes.clear();
        m_previewNotes.clear();
        m_drawPreviewNote.reset();
        m_selectedIds.clear();
        m_noteList.clear();
        m_trackId = -1;
        emit trackIdChanged();
        notifyDataAndSelectionChanged();
    }, muse::async::Asyncable::Mode::SetReplace);
}


void PianoRollView::loadNotes()
{
    if (m_hasNoteListSubscription) {
        m_noteList.disconnect(this);
        m_hasNoteListSubscription = false;
    }
    m_noteList.clear();

    const trackedit::ITrackeditProjectPtr prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj || m_trackId < 0 || !prj->track(static_cast<trackedit::TrackId>(m_trackId)).has_value()) {
        m_selectedIds.clear();
        if (m_trackId != -1) {
            m_trackId = -1;
            emit trackIdChanged();
        }
        notifyDataAndSelectionChanged();
        return;
    }

    if (const auto tr = prj->track(static_cast<trackedit::TrackId>(m_trackId)); tr.has_value()) {
        m_auditionInstrumentRef = tr->instrument.toStdString();
    }
    m_noteList = prj->noteList(static_cast<trackedit::TrackId>(m_trackId));

    m_noteList.onChanged(this, [this]() {
        reloadNotesData();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_noteList.onItemAdded(this, [this](const trackedit::Note& note) {
        for (auto& n : m_noteList) {
            if (n.key == note.key) {
                n = note;
                notifyDataAndSelectionChanged();
                return;
            }
        }
        m_noteList.push_back(note);
        notifyDataAndSelectionChanged();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_noteList.onItemChanged(this, [this](const trackedit::Note& note) {
        for (auto& n : m_noteList) {
            if (n.key == note.key) {
                n = note;
                break;
            }
        }
        notifyDataAndSelectionChanged();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_noteList.onItemRemoved(this, [this](const trackedit::Note& note) {
        for (auto it = m_noteList.begin(); it != m_noteList.end(); ++it) {
            if (it->key == note.key) {
                m_noteList.erase(it);
                break;
            }
        }
        m_selectedIds.erase(note.key.itemId);
        notifyDataAndSelectionChanged();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_hasNoteListSubscription = true;
    pruneSelection();

    if (!m_noteList.empty() && !m_initialPitchFitDone) {
        m_initialPitchFitDone = true;
        int minP = 127;
        int maxP = 0;
        for (const Note& n : m_noteList) {
            minP = std::min(minP, n.pitch);
            maxP = std::max(maxP, n.pitch);
        }
        const int low = std::max(0, minP - 2);
        const int high = std::min(127, maxP + 2);
        const int rows = std::max(8, high - low + 1);
        const qreal gh = gridHeight() > 0.0 ? gridHeight() : height();
        if (gh > 0.0 && rows > gh / m_rowHeight) {
            setRowHeight(std::clamp(gh / rows, 3.0, 24.0));
        }
        const double visibleRows = (gh > 0.0 ? gh : 160.0) / m_rowHeight;
        setBottomPitch(static_cast<int>(std::lround((low + high) * 0.5 - visibleRows * 0.5)));
    } else if (m_noteList.empty()) {
        m_initialPitchFitDone = true;
    }
}

void PianoRollView::reloadTempo()
{
    const trackedit::ITrackeditProjectPtr prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj) {
        return;
    }
    const trackedit::TimeSignature ts = prj->timeSignature();
    const double oldBpm = m_bpm;
    m_bpm = ts.tempo > 0.0 ? ts.tempo : 120.0;
    m_timeSigUpper = ts.upper > 0 ? ts.upper : 4;
    m_timeSigLower = ts.lower > 0 ? ts.lower : 4;
    m_tempoChannel = prj->timeSignatureChanged();
    m_tempoChannel.onReceive(this, [this](const trackedit::TimeSignature&) {
        reloadTempo();
    }, muse::async::Asyncable::Mode::SetReplace);
    if (!qFuzzyCompare(oldBpm, m_bpm)) {
        emit tempoChanged();
    }
    update();
}

void PianoRollView::reloadNotesData()
{
    const trackedit::ITrackeditProjectPtr prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    m_noteList.clear();
    if (prj && m_trackId >= 0 && prj->track(static_cast<trackedit::TrackId>(m_trackId)).has_value()) {
        const auto fresh = prj->noteList(static_cast<trackedit::TrackId>(m_trackId));
        for (const auto& n : fresh) {
            m_noteList.push_back(n);
        }
    }
    pruneSelection();
    notifyDataAndSelectionChanged();
}


void PianoRollView::pruneSelection()
{
    std::set<int64_t> validIds;
    for (const Note& n : m_noteList) {
        validIds.insert(n.key.itemId);
    }
    for (auto it = m_selectedIds.begin(); it != m_selectedIds.end();) {
        if (!validIds.count(*it)) {
            it = m_selectedIds.erase(it);
        } else {
            ++it;
        }
    }
}

void PianoRollView::notifyDataAndSelectionChanged()
{
    emit noteCountChanged();
    emit selectedCountChanged();
    emit selectedPitchesChanged();
    update();
}

void PianoRollView::setSelectedInternal(const std::set<int64_t>& ids)
{
    m_selectedIds = ids;
    emit selectedCountChanged();
    emit selectedPitchesChanged();
    update();
}

au::trackedit::NoteKeyList PianoRollView::selectedKeys() const
{
    trackedit::NoteKeyList keys;
    const trackedit::TrackId tid = static_cast<trackedit::TrackId>(m_trackId);
    for (const int64_t id : m_selectedIds) {
        keys.push_back(NoteKey { tid, id });
    }
    return keys;
}

double PianoRollView::effectiveGridDuration() const
{
    if (m_gridDuration > 0.0) {
        return m_gridDuration;
    }
    return (60.0 / m_bpm) / 4.0;
}

double PianoRollView::snapTime(double time, Qt::KeyboardModifiers mods) const
{
    const bool useSnap = m_snapEnabled && !mods.testFlag(Qt::AltModifier);
    return snapTimeToGrid(time, effectiveGridDuration(), useSnap);
}

void PianoRollView::selectAllNotes()
{
    std::set<int64_t> ids;
    for (const Note& n : m_noteList) {
        ids.insert(n.key.itemId);
    }
    setSelectedInternal(ids);
    auditionSelectedNotes(0.3);
}

void PianoRollView::previewPitch(int pitch)
{
    if (pitch < 0 || pitch > 127) {
        return;
    }
    auditionNotes({ pitch }, 0.6, m_defaultVelocity, true);
}

void PianoRollView::auditionNotes(const std::vector<int>& pitches, double durationSec, int velocity, bool force)
{
    if (!m_auditionEnabled && !force) {
        return;
    }
    if (pitches.empty()) {
        return;
    }
    const int vel = velocity > 0 ? velocity : m_defaultVelocity;
    NoteAuditioner::instance().audition(m_auditionInstrumentRef, pitches, vel, durationSec, 6);
}

void PianoRollView::auditionSelectedNotes(double durationSec)
{
    std::vector<int> pitches;
    int velSum = 0;
    int count = 0;
    for (const Note& n : m_noteList) {
        if (isSelected(n.key.itemId)) {
            pitches.push_back(n.pitch);
            velSum += n.velocity;
            ++count;
        }
    }
    if (!pitches.empty()) {
        auditionNotes(pitches, durationSec, count > 0 ? velSum / count : m_defaultVelocity);
    }
}

void PianoRollView::clearSelection()
{
    if (m_selectedIds.empty()) {
        return;
    }
    setSelectedInternal({});
}

void PianoRollView::deleteSelectedNotes()
{
    if (m_selectedIds.empty() || m_trackId < 0) {
        return;
    }
    const NoteKeyList keys = selectedKeys();
    m_selectedIds.clear();
    trackeditInteraction()->removeNotes(keys);
    notifyDataAndSelectionChanged();
}

void PianoRollView::deleteAllNotes()
{
    if (m_noteList.empty() || m_trackId < 0) {
        return;
    }
    NoteKeyList keys;
    for (const Note& n : m_noteList) {
        keys.push_back(n.key);
    }
    m_selectedIds.clear();
    trackeditInteraction()->removeNotes(keys);
    notifyDataAndSelectionChanged();
}

void PianoRollView::transposeSelectedNotes(int semitones)
{
    if (semitones == 0 || m_selectedIds.empty()) {
        return;
    }
    Notes updates;
    for (const Note& n : m_noteList) {
        if (!isSelected(n.key.itemId)) {
            continue;
        }
        const int newPitch = std::clamp(n.pitch + semitones, MIDI_PITCH_MIN, MIDI_PITCH_MAX);
        if (newPitch != n.pitch) {
            Note copy = n;
            copy.pitch = newPitch;
            updates.push_back(copy);
        }
    }
    if (!updates.empty()) {
        trackeditInteraction()->setNotes(updates, true);
        std::vector<int> newPitches;
        for (const Note& n : updates) {
            newPitches.push_back(n.pitch);
        }
        auditionNotes(newPitches, 0.3);
    }
}

void PianoRollView::setSelectedNotesVelocity(int velocity)
{
    velocity = std::clamp(velocity, MIDI_VELOCITY_MIN, MIDI_VELOCITY_MAX);
    setDefaultVelocity(velocity);
    if (m_selectedIds.empty()) {
        return;
    }
    Notes updates;
    for (const Note& n : m_noteList) {
        if (isSelected(n.key.itemId) && n.velocity != velocity) {
            Note copy = n;
            copy.velocity = velocity;
            updates.push_back(copy);
        }
    }
    if (!updates.empty()) {
        trackeditInteraction()->setNotes(updates, true);
    }
}

int PianoRollView::selectedVelocity() const
{
    if (m_selectedIds.empty()) {
        return m_defaultVelocity;
    }
    int total = 0;
    int count = 0;
    for (const Note& n : m_noteList) {
        if (isSelected(n.key.itemId)) {
            total += n.velocity;
            ++count;
        }
    }
    return count > 0 ? static_cast<int>(std::lround(static_cast<double>(total) / count)) : m_defaultVelocity;
}

void PianoRollView::quantizeSelectedNotes()
{
    if (m_selectedIds.empty()) {
        return;
    }
    const double grid = effectiveGridDuration();
    Notes updates;
    for (const Note& n : m_noteList) {
        if (!isSelected(n.key.itemId)) {
            continue;
        }
        const double snappedStart = snapTimeToGrid(n.startTime, grid, true);
        if (!qFuzzyCompare(n.startTime, snappedStart)) {
            Note copy = n;
            copy.startTime = snappedStart;
            updates.push_back(copy);
        }
    }
    if (!updates.empty()) {
        trackeditInteraction()->setNotes(updates, false);
    }
}

void PianoRollView::fitToNotes()
{
    const qreal gh = gridHeight() > 0.0 ? gridHeight() : height();
    if (m_noteList.empty()) {
        setRowHeight(gh > 0.0 ? std::clamp(gh / 32.0, 4.0, 20.0) : 8.0);
        setBottomPitch(48);
        return;
    }

    int minP = 127;
    int maxP = 0;
    double minT = std::numeric_limits<double>::max();
    double maxT = 0.0;
    for (const Note& n : m_noteList) {
        minP = std::min(minP, n.pitch);
        maxP = std::max(maxP, n.pitch);
        minT = std::min(minT, n.startTime);
        maxT = std::max(maxT, n.startTime + n.duration);
    }

    const int low = std::max(0, minP - 3);
    const int high = std::min(127, maxP + 3);
    const int rows = std::max(8, high - low + 1);

    if (gh > 0.0) {
        const qreal newRowHeight = std::clamp(gh / rows, 3.0, 24.0);
        m_rowHeight = newRowHeight;
        emit rowHeightChanged();
        const double visibleRows = gh / m_rowHeight;
        setBottomPitch(static_cast<int>(std::lround((low + high) * 0.5 - visibleRows * 0.5)));
    }

    const double span = std::max(0.5, maxT - minT);
    const double pad = span * 0.05;
    emit fitRequested(std::max(0.0, minT - pad), maxT + pad);
}

void PianoRollView::zoomPitch(qreal factor)
{
    if (factor > 0.0) {
        setRowHeight(m_rowHeight * factor);
    }
}

void PianoRollView::scrollPitch(int semitones)
{
    setBottomPitch(m_bottomPitch + semitones);
}

void PianoRollView::importMidi()
{
    if (commandDispatcher()) {
        commandDispatcher()->dispatch(project::PROJECT_IMPORT_MIDI_COMMAND);
    }
}

void PianoRollView::exportMidi()
{
    if (!commandDispatcher() || m_trackId < 0) {
        return;
    }
    muse::rcommand::Params params;
    params["trackId"] = muse::Val(static_cast<int64_t>(m_trackId));
    commandDispatcher()->dispatch(project::PROJECT_EXPORT_MIDI_COMMAND, params);
}

void PianoRollView::pasteClipboard()
{
    if (s_noteClipboard.empty() || m_trackId < 0) {
        return;
    }
    double targetTime = m_startTime;
    if (m_hoverValid) {
        targetTime = localXToNoteTime(m_hoverX, m_startTime, m_pixelsPerSecond);
    }
    targetTime = snapTime(targetTime);

    Notes toAdd;
    toAdd.reserve(s_noteClipboard.size());
    for (const ClipboardNote& cn : s_noteClipboard) {
        Note n;
        n.key.trackId = static_cast<trackedit::TrackId>(m_trackId);
        n.startTime = std::max(0.0, targetTime + cn.relStart);
        n.duration = clampNoteDuration(cn.duration);
        n.pitch = std::clamp(cn.pitch, MIDI_PITCH_MIN, MIDI_PITCH_MAX);
        n.velocity = std::clamp(cn.velocity, MIDI_VELOCITY_MIN, MIDI_VELOCITY_MAX);
        n.channel = cn.channel;
        toAdd.push_back(n);
    }

    const auto result = trackeditInteraction()->addNotes(static_cast<trackedit::TrackId>(m_trackId), toAdd);
    if (result.ret.success() && !result.val.empty()) {
        std::set<int64_t> newIds;
        for (const NoteKey& k : result.val) {
            newIds.insert(k.itemId);
        }
        setSelectedInternal(newIds);
    }
}

const Note* PianoRollView::findDomainNote(int64_t itemId) const
{
    for (const Note& n : m_noteList) {
        if (n.key.itemId == itemId) {
            return &n;
        }
    }
    return nullptr;
}

std::vector<Note> PianoRollView::effectiveNotes() const
{
    std::vector<Note> result = m_noteList;
    for (const auto& [id, preview] : m_previewNotes) {
        (void)id;
        for (auto& n : result) {
            if (n.key.itemId == preview.key.itemId) {
                n = preview;
                break;
            }
        }
    }
    if (m_drawPreviewNote.has_value()) {
        result.push_back(*m_drawPreviewNote);
    }
    std::stable_sort(result.begin(), result.end(), [](const Note& a, const Note& b) { return a.startTime < b.startTime; });
    return result;
}

au::trackedit::NoteKey PianoRollView::noteKeyAt(qreal lx, qreal ly, EdgeZone* edge) const
{
    if (edge) {
        *edge = EdgeZone::None;
    }
    if (ly < 0.0 || ly > gridHeight()) {
        return NoteKey();
    }

    const auto notes = effectiveNotes();
    for (auto it = notes.rbegin(); it != notes.rend(); ++it) {
        const Note& n = *it;
        const qreal x1 = static_cast<qreal>(noteTimeToLocalX(n.startTime, m_startTime, m_pixelsPerSecond));
        const qreal x2 = static_cast<qreal>(noteTimeToLocalX(n.startTime + n.duration, m_startTime, m_pixelsPerSecond));
        const qreal w = std::max(1.0, x2 - x1);
        const qreal y = static_cast<qreal>(pitchToY(n.pitch, m_bottomPitch, m_rowHeight, gridHeight()));

        if (ly >= y && ly <= y + m_rowHeight && lx >= x1 - 1.5 && lx <= x2 + 1.5) {
            if (edge) {
                const qreal edgeW = std::min(static_cast<qreal>(RESIZE_EDGE_PX), w * 0.4);
                if (w >= 8.0 && lx >= x2 - edgeW) {
                    *edge = EdgeZone::Right;
                } else if (w >= 14.0 && lx <= x1 + edgeW) {
                    *edge = EdgeZone::Left;
                }
            }
            return n.key;
        }
    }

    return NoteKey();
}

void PianoRollView::updateMovePreview(const QPointF& pos, Qt::KeyboardModifiers mods)
{
    m_previewNotes.clear();
    if (m_dragOriginalNotes.empty()) {
        return;
    }

    const auto anchorIt = m_dragOriginalNotes.find(m_pressNoteId);
    const Note& anchor = anchorIt != m_dragOriginalNotes.end() ? anchorIt->second : m_dragOriginalNotes.begin()->second;

    const double dxPx = pos.x() - m_pressPos.x();
    const double dyPx = pos.y() - m_pressPos.y();
    const double dtRaw = dxPx / m_pixelsPerSecond;

    double dt = snapTime(anchor.startTime + dtRaw, mods) - anchor.startTime;
    int dpitch = -static_cast<int>(std::llround(dyPx / m_rowHeight));

    double minStart = std::numeric_limits<double>::max();
    int minP = 127;
    int maxP = 0;
    for (const auto& [id, orig] : m_dragOriginalNotes) {
        minStart = std::min(minStart, orig.startTime);
        minP = std::min(minP, orig.pitch);
        maxP = std::max(maxP, orig.pitch);
    }
    dt = std::max(dt, -minStart);
    dpitch = std::clamp(dpitch, -minP, 127 - maxP);

    for (const auto& [id, orig] : m_dragOriginalNotes) {
        Note preview = orig;
        preview.startTime = std::max(0.0, orig.startTime + dt);
        preview.pitch = orig.pitch + dpitch;
        m_previewNotes[id] = preview;
    }

    const auto anchorNow = m_previewNotes.find(m_pressNoteId);
    if (anchorNow != m_previewNotes.end() && anchorNow->second.pitch != m_lastDragChimePitch) {
        const auto now = std::chrono::steady_clock::now();
        const auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(now - m_lastChimeTime).count();
        if (ms >= 35) {
            m_lastDragChimePitch = anchorNow->second.pitch;
            m_lastChimeTime = now;
            auditionNotes({ anchorNow->second.pitch }, 0.22, anchorNow->second.velocity);
        }
    }
}

void PianoRollView::updateResizePreview(const QPointF& pos, Qt::KeyboardModifiers mods, bool leftEdge)
{
    m_previewNotes.clear();
    if (m_dragOriginalNotes.empty()) {
        return;
    }

    const auto anchorIt = m_dragOriginalNotes.find(m_pressNoteId);
    const Note& anchor = anchorIt != m_dragOriginalNotes.end() ? anchorIt->second : m_dragOriginalNotes.begin()->second;
    const double dtRaw = (pos.x() - m_pressPos.x()) / m_pixelsPerSecond;

    double dt = 0.0;
    if (leftEdge) {
        dt = snapTime(anchor.startTime + dtRaw, mods) - anchor.startTime;

        double minStart = std::numeric_limits<double>::max();
        double maxShrink = std::numeric_limits<double>::max();
        for (const auto& [id, orig] : m_dragOriginalNotes) {
            minStart = std::min(minStart, orig.startTime);
            maxShrink = std::min(maxShrink, orig.duration - minNoteDuration());
        }
        dt = std::max(dt, -minStart);
        dt = std::min(dt, maxShrink);

        for (const auto& [id, orig] : m_dragOriginalNotes) {
            Note preview = orig;
            preview.startTime = orig.startTime + dt;
            preview.duration = orig.duration - dt;
            m_previewNotes[id] = preview;
        }
    } else {
        dt = snapTime(anchor.endTime() + dtRaw, mods) - anchor.endTime();

        double minDelta = std::numeric_limits<double>::lowest();
        for (const auto& [id, orig] : m_dragOriginalNotes) {
            minDelta = std::max(minDelta, minNoteDuration() - orig.duration);
        }
        dt = std::max(dt, minDelta);

        for (const auto& [id, orig] : m_dragOriginalNotes) {
            Note preview = orig;
            preview.duration = orig.duration + dt;
            m_previewNotes[id] = preview;
        }
    }
}

void PianoRollView::updateDrawPreview(const QPointF& pos, Qt::KeyboardModifiers mods)
{
    if (!m_drawPreviewNote.has_value()) {
        return;
    }

    const double dx = pos.x() - m_pressPos.x();
    const double dy = pos.y() - m_pressPos.y();
    if (!m_movedDuringDrag && std::abs(dx) <= 3.0 && std::abs(dy) <= 3.0) {
        return;
    }
    m_movedDuringDrag = true;

    const double pressT = localXToNoteTime(m_pressPos.x(), m_startTime, m_pixelsPerSecond);
    const double curT = localXToNoteTime(pos.x(), m_startTime, m_pixelsPerSecond);
    const double minDur = minNoteDuration();

    double startT = 0.0;
    double endT = 0.0;
    if (curT >= pressT) {
        startT = snapTime(pressT, mods);
        endT = snapTime(curT, mods);
        if (endT < startT + minDur) {
            endT = startT + minDur;
        }
    } else {
        endT = snapTime(pressT, mods);
        startT = snapTime(curT, mods);
        if (startT > endT - minDur) {
            startT = std::max(0.0, endT - minDur);
        }
        if (endT < startT + minDur) {
            endT = startT + minDur;
        }
    }

    m_drawPreviewNote->startTime = std::max(0.0, startT);
    m_drawPreviewNote->duration = std::max(minDur, endT - startT);

    const int pitchAtPress = yToPitch(m_pressPos.y(), m_bottomPitch, m_rowHeight, gridHeight());
    if (std::abs(dy) >= m_rowHeight * 0.5) {
        m_drawPreviewNote->pitch = yToPitch(pos.y(), m_bottomPitch, m_rowHeight, gridHeight());
    } else {
        m_drawPreviewNote->pitch = pitchAtPress;
    }

    if (m_drawPreviewNote->pitch != m_lastDragChimePitch) {
        const auto now = std::chrono::steady_clock::now();
        const auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(now - m_lastChimeTime).count();
        if (ms >= 35) {
            m_lastDragChimePitch = m_drawPreviewNote->pitch;
            m_lastChimeTime = now;
            auditionNotes({ m_drawPreviewNote->pitch }, 0.22, m_drawPreviewNote->velocity);
        }
    }
}

void PianoRollView::updateVelocityPreview(const QPointF& pos)
{
    const qreal laneTop = gridHeight();
    const qreal laneH = std::max(1.0, m_velocityLaneHeight);
    const double relY = pos.y() - laneTop;
    const int vel = std::clamp(static_cast<int>(std::lround((1.0 - (relY - 4.0) / std::max(1.0, laneH - 8.0)) * 127.0)),
                               MIDI_VELOCITY_MIN, MIDI_VELOCITY_MAX);

    m_previewNotes.clear();
    for (const auto& [id, orig] : m_dragOriginalNotes) {
        Note preview = orig;
        preview.velocity = vel;
        m_previewNotes[id] = preview;
    }
}

void PianoRollView::applyMarqueeSelection(bool addToExisting)
{
    QRectF rect = QRectF(m_pressPos, m_marqueeEnd).normalized();
    rect = rect.intersected(QRectF(0.0, 0.0, width(), gridHeight()));

    std::set<int64_t> ids = addToExisting ? m_selectedIds : std::set<int64_t> {};
    if (!rect.isEmpty()) {
        for (const Note& n : m_noteList) {
            const qreal x1 = static_cast<qreal>(noteTimeToLocalX(n.startTime, m_startTime, m_pixelsPerSecond));
            const qreal x2 = static_cast<qreal>(noteTimeToLocalX(n.startTime + n.duration, m_startTime, m_pixelsPerSecond));
            const qreal y = static_cast<qreal>(pitchToY(n.pitch, m_bottomPitch, m_rowHeight, gridHeight()));
            const QRectF noteRect(x1, y, std::max(1.0, x2 - x1), m_rowHeight);
            if (noteRect.intersects(rect)) {
                ids.insert(n.key.itemId);
            }
        }
    }
    setSelectedInternal(ids);
}

void PianoRollView::commitPreviewChanges()
{
    const DragKind kind = m_dragKind;

    if (kind == DragKind::DrawNote) {
        if (m_drawPreviewNote.has_value() && m_trackId >= 0) {
            Note toAdd = *m_drawPreviewNote;
            m_drawPreviewNote.reset();
            const auto result = trackeditInteraction()->addNotes(static_cast<trackedit::TrackId>(m_trackId), { toAdd });
            if (result.ret.success() && !result.val.empty()) {
                std::set<int64_t> ids;
                for (const NoteKey& k : result.val) {
                    ids.insert(k.itemId);
                }
                m_selectedIds = ids;
                emit selectedCountChanged();
                emit selectedPitchesChanged();
            }
        }
    } else if (kind == DragKind::Move || kind == DragKind::ResizeLeft || kind == DragKind::ResizeRight || kind == DragKind::Velocity) {
        Notes updates;
        for (const auto& [id, prev] : m_previewNotes) {
            auto it = m_dragOriginalNotes.find(id);
            if (it == m_dragOriginalNotes.end()) {
                continue;
            }
            const Note& orig = it->second;
            if (prev.pitch != orig.pitch || prev.velocity != orig.velocity
                || std::abs(prev.startTime - orig.startTime) > 1e-7
                || std::abs(prev.duration - orig.duration) > 1e-7) {
                updates.push_back(prev);
            }
        }
        if (!updates.empty()) {
            trackeditInteraction()->setNotes(updates, kind == DragKind::Velocity);
        }
    }

    m_previewNotes.clear();
    m_drawPreviewNote.reset();
    m_dragOriginalNotes.clear();
    m_dragKind = DragKind::None;
    m_movedDuringDrag = false;
    m_pressNoteId = -1;
    update();
}

void PianoRollView::cancelActiveDrag()
{
    m_previewNotes.clear();
    m_drawPreviewNote.reset();
    m_dragOriginalNotes.clear();
    m_dragKind = DragKind::None;
    m_movedDuringDrag = false;
    m_pressNoteId = -1;
    update();
}

void PianoRollView::paint(QPainter* painter)
{
    if (!painter || width() <= 0 || height() <= 0) {
        return;
    }

    const qreal w = width();
    const qreal gh = gridHeight();
    painter->fillRect(boundingRect(), m_backgroundColor);

    const qreal pps = std::max(1.0, m_pixelsPerSecond);
    const double tStart = m_startTime;
    const double tEnd = std::max(tStart, m_startTime + w / pps);

    painter->save();
    painter->setClipRect(QRectF(0.0, 0.0, w, gh));

    const int bottomVis = std::max(0, m_bottomPitch);
    const int topVis = std::min(127, m_bottomPitch + static_cast<int>(std::ceil(gh / std::max(1.0, m_rowHeight))) + 1);

    painter->setRenderHint(QPainter::Antialiasing, false);
    for (int p = bottomVis; p <= topVis; ++p) {
        const qreal y = static_cast<qreal>(pitchToY(p, m_bottomPitch, m_rowHeight, gh));
        if (y > gh || y + m_rowHeight < 0) {
            continue;
        }
        if (PianoKeyboardView::isBlackKey(p)) {
            painter->fillRect(QRectF(0.0, y, w, m_rowHeight), m_blackKeyRowColor);
        }
        const bool octaveLine = (p % 12) == 0;
        painter->setPen(QPen(octaveLine ? m_barLineColor : m_gridLineColor, 1.0));
        painter->drawLine(QPointF(0.0, y), QPointF(w, y));
    }

    const double beatSec = 60.0 / m_bpm;
    const double barSec = std::max(1e-3, beatSec * m_timeSigUpper * 4.0 / std::max(1, m_timeSigLower));

    double minorStep = effectiveGridDuration();
    if (minorStep <= 0.0) {
        minorStep = beatSec / 4.0;
    }
    int guardSteps = 0;
    while (minorStep * pps < 5.0 && minorStep < barSec && guardSteps++ < 32) {
        minorStep *= 2.0;
    }

    if (minorStep * pps >= 5.0 && minorStep > 0.0) {
        const long long k0 = std::max(0LL, static_cast<long long>(std::ceil(tStart / minorStep - 1e-7)));
        const long long k1 = std::min(k0 + 3000LL, static_cast<long long>(std::floor(tEnd / minorStep + 1e-7)));
        painter->setPen(QPen(m_gridLineColor, 1.0));
        for (long long k = k0; k <= k1; ++k) {
            const double t = k * minorStep;
            const double barPos = std::fmod(t, barSec);
            if (barPos < 1e-5 || barSec - barPos < 1e-5) {
                continue;
            }
            const qreal x = static_cast<qreal>(noteTimeToLocalX(t, m_startTime, pps));
            painter->drawLine(QPointF(x, 0.0), QPointF(x, gh));
        }
    }

    if (barSec * pps >= 3.0) {
        const long long k0 = std::max(0LL, static_cast<long long>(std::ceil(tStart / barSec - 1e-7)));
        const long long k1 = std::min(k0 + 1500LL, static_cast<long long>(std::floor(tEnd / barSec + 1e-7)));
        painter->setPen(QPen(m_barLineColor, 1.0));
        for (long long k = k0; k <= k1; ++k) {
            const qreal x = static_cast<qreal>(noteTimeToLocalX(k * barSec, m_startTime, pps));
            painter->drawLine(QPointF(x, 0.0), QPointF(x, gh));
        }
    }

    // Notes
    painter->setRenderHint(QPainter::Antialiasing, true);
    const auto notes = effectiveNotes();
    for (const Note& n : notes) {
        const qreal x1 = static_cast<qreal>(noteTimeToLocalX(n.startTime, m_startTime, pps));
        const qreal x2 = static_cast<qreal>(noteTimeToLocalX(n.startTime + n.duration, m_startTime, pps));
        if (x2 < 0.0 || x1 > w) {
            continue;
        }
        const qreal y = static_cast<qreal>(pitchToY(n.pitch, m_bottomPitch, m_rowHeight, gh));
        if (y > gh || y + m_rowHeight < 0.0) {
            continue;
        }

        const qreal rw = std::max(2.0, x2 - x1);
        const qreal rh = noteHeightPx();
        const bool selected = isSelected(n.key.itemId);

        QColor c = selected ? m_selectedNoteColor : m_noteColor;
        const double velFactor = 0.68 + 0.32 * (static_cast<double>(n.velocity) / 127.0);
        float h = 0, s = 0, v = 0, a = 1;
        c.getHsvF(&h, &s, &v, &a);
        c = QColor::fromHsvF(h, s, static_cast<float>(std::clamp(v * velFactor, 0.0, 1.0)), 0.96f);

        const QRectF noteRect(x1, y, rw, rh);
        QPainterPath path;
        const qreal radius = std::min<qreal>(3.0, rh / 3.0);
        path.addRoundedRect(noteRect, radius, radius);

        painter->fillPath(path, c);
        painter->setPen(QPen(selected ? c.lighter(155) : c.darker(135), selected ? 1.4 : 1.0));
        painter->drawPath(path);

        if (rw >= 6.0 && rh >= 4.0) {
            painter->fillRect(QRectF(x1 + 1.0, y + 1.0, 2.0, rh - 2.0), c.darker(125));
        }

        if (rw >= 28.0 && m_rowHeight >= 10.0) {
            painter->setPen(QColor(20, 20, 25, 210));
            QFont font = painter->font();
            font.setPixelSize(std::min(11.0, std::max(8.0, m_rowHeight * 0.65)));
            painter->setFont(font);
            painter->drawText(noteRect.adjusted(5, 0, -3, 0), Qt::AlignVCenter | Qt::AlignLeft,
                              PianoKeyboardView::octaveName(n.pitch));
        }
    }

    painter->restore();

    if (m_velocityLaneHeight > 0.0) {
        painter->save();
        painter->setRenderHint(QPainter::Antialiasing, false);
        const qreal laneTop = gh;
        const qreal laneH = m_velocityLaneHeight;
        painter->setClipRect(QRectF(0.0, laneTop, w, laneH));
        painter->fillRect(QRectF(0.0, laneTop, w, laneH), m_velocityLaneBackgroundColor);

        painter->setPen(QPen(m_gridLineColor, 1.0));
        const qreal halfY = laneTop + laneH * 0.5;
        painter->drawLine(QPointF(0.0, halfY), QPointF(w, halfY));
        painter->setPen(QPen(m_barLineColor, 1.0));
        painter->drawLine(QPointF(0.0, laneTop), QPointF(w, laneTop));

        for (const Note& n : notes) {
            const qreal bx = static_cast<qreal>(noteTimeToLocalX(n.startTime, m_startTime, pps));
            if (bx < -12.0 || bx > w + 12.0) {
                continue;
            }
            const qreal barH = (n.velocity / 127.0) * std::max(4.0, laneH - 10.0);
            const qreal barTop = height() - 4.0 - barH;
            const bool selected = isSelected(n.key.itemId);
            const QColor barColor = selected ? m_selectedNoteColor : m_noteColor;
            painter->fillRect(QRectF(bx, barTop, 3.0, std::max(1.0, barH)), barColor);

            painter->setRenderHint(QPainter::Antialiasing, true);
            painter->setPen(Qt::NoPen);
            painter->setBrush(barColor);
            painter->drawEllipse(QPointF(bx + 1.5, barTop), 3.2, 3.2);
            painter->setBrush(Qt::NoBrush);
            painter->setRenderHint(QPainter::Antialiasing, false);
        }
        painter->restore();
    }

    if (m_playheadTime >= 0.0) {
        const qreal phx = static_cast<qreal>(noteTimeToLocalX(m_playheadTime, m_startTime, pps));
        if (phx >= -2.0 && phx <= w + 2.0) {
            painter->save();
            painter->setRenderHint(QPainter::Antialiasing, false);
            painter->setPen(QPen(QColor(255, 92, 92, 235), 2.0));
            painter->drawLine(QPointF(phx, 0.0), QPointF(phx, gh));
            painter->restore();
        }
    }

    if (m_dragKind == DragKind::Marquee) {
        const QRectF rect = QRectF(m_pressPos, m_marqueeEnd).normalized()
                                .intersected(QRectF(0.0, 0.0, w, gh));
        QColor fill = m_selectedNoteColor;
        fill.setAlpha(40);
        painter->fillRect(rect, fill);
        painter->setPen(QPen(m_selectedNoteColor, 1.0));
        painter->drawRect(rect);
    }
}

void PianoRollView::mousePressEvent(QMouseEvent* event)
{
    if (!event) {
        return;
    }

    forceActiveFocus(Qt::MouseFocusReason);
    m_pressPos = event->position();
    m_lastPos = m_pressPos;
    m_pressNoteId = -1;
    m_movedDuringDrag = false;
    m_dragOriginalNotes.clear();
    m_previewNotes.clear();
    m_lastPressWasEmptyGrid = false;

    if (event->button() == Qt::RightButton) {
        // Select clicked note (if not already selected) so context menu actions apply to it
        EdgeZone zone = EdgeZone::None;
        const NoteKey hit = noteKeyAt(m_pressPos.x(), m_pressPos.y(), &zone);
        if (hit.isValid() && !(event->modifiers() & (Qt::ShiftModifier | Qt::ControlModifier))) {
            if (!isSelected(hit.itemId)) {
                setSelectedInternal({ static_cast<int64_t>(hit.itemId) });
            }
        }
        event->accept();
        return;
    }

    if (event->button() != Qt::LeftButton) {
        event->ignore();
        return;
    }

    const bool shift = event->modifiers().testFlag(Qt::ShiftModifier);
    const bool ctrl = event->modifiers().testFlag(Qt::ControlModifier);

    // Velocity lane interaction (bottom lane area)
    if (m_velocityLaneHeight > 0.0 && m_pressPos.y() >= gridHeight()) {
        // Velocity bars are drawn at note start x; prefer direct hits on a bar,
        // then notes whose horizontal span contains the click. Empty lane space misses.
        NoteKey bestKey;
        double bestDist = std::numeric_limits<double>::max();
        const auto notes = effectiveNotes();
        for (const Note& n : notes) {
            const qreal bx = static_cast<qreal>(noteTimeToLocalX(n.startTime, m_startTime, m_pixelsPerSecond));
            const qreal x1 = bx;
            const qreal x2 = static_cast<qreal>(noteTimeToLocalX(n.startTime + n.duration, m_startTime, m_pixelsPerSecond));
            const qreal mid = (x1 + x2) * 0.5;
            const qreal barDist = std::abs(m_pressPos.x() - bx);
            double dist = std::numeric_limits<double>::max();
            if (barDist <= 10.0) {
                dist = barDist;
            } else if (m_pressPos.x() >= x1 - 4.0 && m_pressPos.x() <= x2 + 4.0) {
                dist = 20.0 + std::abs(m_pressPos.x() - mid) * 0.01;
            }
            if (dist < bestDist) {
                bestDist = dist;
                bestKey = n.key;
            }
        }

        if (bestKey.isValid()) {
            int64_t targetId = bestKey.itemId;
            if (!isSelected(targetId)) {
                setSelectedInternal({ targetId });
            }
            for (const Note& n : m_noteList) {
                if (isSelected(n.key.itemId)) {
                    m_dragOriginalNotes[n.key.itemId] = n;
                }
            }
            m_dragKind = DragKind::Velocity;
            updateVelocityPreview(m_pressPos);
            update();
            event->accept();
            return;
        }
    }

    EdgeZone zone = EdgeZone::None;
    const NoteKey hit = noteKeyAt(m_pressPos.x(), m_pressPos.y(), &zone);
    if (hit.isValid()) {
        // Note clicked: select and start move or resize
        int64_t id = hit.itemId;
        if (ctrl) {
            std::set<int64_t> ids = m_selectedIds;
            if (ids.count(id)) {
                ids.erase(id);
                setSelectedInternal(ids);
                m_dragKind = DragKind::None;
                event->accept();
                return;
            } else {
                ids.insert(id);
                setSelectedInternal(ids);
            }
        } else if (!isSelected(id)) {
            setSelectedInternal({ id });
        }

        if (const Note* clicked = findDomainNote(id); clicked && isSelected(id)) {
            if (m_selectedIds.size() <= 1) {
                auditionNotes({ clicked->pitch }, 0.38, clicked->velocity);
            } else {
                auditionSelectedNotes(0.32);
            }
            m_lastDragChimePitch = clicked->pitch;
            m_lastChimeTime = std::chrono::steady_clock::now();
        }

        m_pressNoteId = id;
        for (const Note& n : m_noteList) {
            if (isSelected(n.key.itemId)) {
                m_dragOriginalNotes[n.key.itemId] = n;
            }
        }

        if (zone == EdgeZone::Right) {
            m_dragKind = DragKind::ResizeRight;
        } else if (zone == EdgeZone::Left) {
            m_dragKind = DragKind::ResizeLeft;
        } else {
            m_dragKind = DragKind::Move;
        }
        event->accept();
        return;
    }

    if (shift || m_toolMode == 1) {
        m_dragKind = DragKind::Marquee;
        m_marqueeEnd = m_pressPos;
        m_marqueeAdditive = ctrl || shift;
        update();
        event->accept();
        return;
    }

    // Draw mode on empty grid: draw a new note (drag to set duration/pitch)
    Note draft;
    draft.key = NoteKey { static_cast<trackedit::TrackId>(m_trackId), -1 };
    draft.pitch = yToPitch(m_pressPos.y(), m_bottomPitch, m_rowHeight, gridHeight());
    draft.velocity = m_defaultVelocity;
    // Without an explicit grid size (inline lane), default to a quarter note so
    // drawn notes stay visible and easy to grab at zoomed-out timeline scales.
    const double defaultDur = m_defaultNoteDuration > 0.0 ? m_defaultNoteDuration
                                  : (m_gridDuration > 0.0 ? m_gridDuration : (60.0 / m_bpm));
    draft.startTime = snapTime(localXToNoteTime(m_pressPos.x(), m_startTime, m_pixelsPerSecond), event->modifiers());
    draft.duration = clampNoteDuration(defaultDur);
    m_drawPreviewNote = draft;
    m_lastPressWasEmptyGrid = true;
    m_dragKind = DragKind::DrawNote;
    m_lastDragChimePitch = draft.pitch;
    m_lastChimeTime = std::chrono::steady_clock::now();
    auditionNotes({ draft.pitch }, 0.38, draft.velocity);
    update();
    event->accept();
}

void PianoRollView::mouseMoveEvent(QMouseEvent* event)
{
    if (!event) {
        return;
    }

    m_lastPos = event->position();
    m_hoverX = m_lastPos.x();
    m_hoverY = m_lastPos.y();
    m_hoverValid = true;

    if (m_dragKind == DragKind::None) {
        EdgeZone zone = EdgeZone::None;
        const NoteKey hit = noteKeyAt(m_hoverX, m_hoverY, &zone);
        m_hoverNoteId = hit.isValid() ? hit.itemId : -1;
        if (hit.isValid() && m_hoverY < gridHeight()) {
            if (zone == EdgeZone::Left || zone == EdgeZone::Right) {
                setCursor(Qt::SizeHorCursor);
            } else {
                setCursor(m_toolMode == 1 ? Qt::OpenHandCursor : Qt::SizeAllCursor);
            }
        } else {
            setCursor(m_toolMode == 1 ? Qt::ArrowCursor : Qt::CrossCursor);
        }
        event->accept();
        return;
    }

    switch (m_dragKind) {
    case DragKind::Move:
        if (std::abs(m_lastPos.x() - m_pressPos.x()) > 2.0 || std::abs(m_lastPos.y() - m_pressPos.y()) > 2.0) {
            m_movedDuringDrag = true;
        }
        updateMovePreview(m_lastPos, event->modifiers());
        break;
    case DragKind::ResizeLeft:
        m_movedDuringDrag = true;
        updateResizePreview(m_lastPos, event->modifiers(), true);
        break;
    case DragKind::ResizeRight:
        m_movedDuringDrag = true;
        updateResizePreview(m_lastPos, event->modifiers(), false);
        break;
    case DragKind::DrawNote:
        updateDrawPreview(m_lastPos, event->modifiers());
        break;
    case DragKind::Marquee:
        m_marqueeEnd = m_lastPos;
        applyMarqueeSelection(m_marqueeAdditive);
        break;
    case DragKind::Velocity:
        updateVelocityPreview(m_lastPos);
        break;
    default:
        break;
    }
    update();
    event->accept();
}

void PianoRollView::mouseReleaseEvent(QMouseEvent* event)
{
    if (!event) {
        return;
    }

    if (event->button() == Qt::RightButton) {
        event->accept();
        return;
    }

    if (m_ignoreNextRelease) {
        m_ignoreNextRelease = false;
        event->accept();
        return;
    }

    if (m_dragKind == DragKind::Move && !m_movedDuringDrag) {
        // Plain click on an already-multi-selected note collapses selection to that note
        if (m_pressNoteId > 0 && !(event->modifiers() & (Qt::ShiftModifier | Qt::ControlModifier))) {
            setSelectedInternal({ static_cast<int64_t>(m_pressNoteId) });
        }
        cancelActiveDrag();
        event->accept();
        return;
    }

    if (m_dragKind == DragKind::Marquee) {
        applyMarqueeSelection(m_marqueeAdditive);
        m_dragKind = DragKind::None;
        m_movedDuringDrag = false;
        update();
        if (!m_selectedIds.empty()) {
            auditionSelectedNotes(0.3);
        }
        event->accept();
        return;
    }

    if (m_dragKind != DragKind::None) {
        const DragKind finishedKind = m_dragKind;
        const bool didMove = m_movedDuringDrag;
        const int finalChimePitch = m_lastDragChimePitch;
        commitPreviewChanges();
        if (finishedKind == DragKind::Move && didMove && finalChimePitch >= 0) {
            auditionNotes({ finalChimePitch }, 0.3);
        }
        event->accept();
        return;
    }

    event->accept();
}

void PianoRollView::mouseDoubleClickEvent(QMouseEvent* event)
{
    if (!event || event->button() != Qt::LeftButton) {
        if (event) {
            event->ignore();
        }
        return;
    }

    m_ignoreNextRelease = true;

    if (m_dragKind != DragKind::None) {
        cancelActiveDrag();
    }

    if (m_lastPressWasEmptyGrid) {
        // First click of the double-click already created one note on empty grid; keep it.
        m_lastPressWasEmptyGrid = false;
        event->accept();
        return;
    }

    const QPointF pos = event->position();
    const NoteKey hit = noteKeyAt(pos.x(), pos.y());
    if (hit.isValid()) {
        m_selectedIds.erase(hit.itemId);
        NoteKeyList keys { hit };
        trackeditInteraction()->removeNotes(keys);
        notifyDataAndSelectionChanged();
    }
    event->accept();
}

void PianoRollView::hoverMoveEvent(QHoverEvent* event)
{
    if (!event) {
        return;
    }
    m_hoverX = event->position().x();
    m_hoverY = event->position().y();
    m_hoverValid = true;
    if (m_dragKind == DragKind::None) {
        EdgeZone zone = EdgeZone::None;
        const NoteKey hit = noteKeyAt(m_hoverX, m_hoverY, &zone);
        m_hoverNoteId = hit.isValid() ? hit.itemId : -1;
        if (hit.isValid() && m_hoverY < gridHeight()) {
            setCursor(zone != EdgeZone::None ? Qt::SizeHorCursor : (m_toolMode == 1 ? Qt::OpenHandCursor : Qt::SizeAllCursor));
        } else {
            setCursor(m_toolMode == 1 ? Qt::ArrowCursor : Qt::CrossCursor);
        }
    }
    event->accept();
}

void PianoRollView::hoverLeaveEvent(QHoverEvent* event)
{
    m_hoverValid = false;
    m_hoverNoteId = -1;
    setCursor(m_toolMode == 1 ? Qt::ArrowCursor : Qt::CrossCursor);
    QQuickPaintedItem::hoverLeaveEvent(event);
}

void PianoRollView::wheelEvent(QWheelEvent* event)
{
    if (!event) {
        return;
    }
    emit wheelScrolled(event->position().x(), event->pixelDelta().x(), event->pixelDelta().y(),
                       event->angleDelta().y(), static_cast<int>(event->modifiers().toInt()));
    event->accept();
}

bool PianoRollView::isGridShortcutEvent(const QKeyEvent* keyEvent) const
{
    if (!keyEvent) {
        return false;
    }
    const int key = keyEvent->key();
    const Qt::KeyboardModifiers mods = keyEvent->modifiers();
    const bool ctrl = mods.testFlag(Qt::ControlModifier) || mods.testFlag(Qt::MetaModifier);

    switch (key) {
    case Qt::Key_Delete:
    case Qt::Key_Backspace:
    case Qt::Key_Up:
    case Qt::Key_Down:
    case Qt::Key_Left:
    case Qt::Key_Right:
        return true;
    case Qt::Key_Escape:
        return m_dragKind != DragKind::None || hasSelection();
    default:
        break;
    }

    if (ctrl) {
        return key == Qt::Key_A || key == Qt::Key_C || key == Qt::Key_V || key == Qt::Key_X
               || key == Qt::Key_Z || key == Qt::Key_Y;
    }
    return false;
}

void PianoRollView::keyPressEvent(QKeyEvent* event)
{
    if (!event) {
        return;
    }

    const int key = event->key();
    const Qt::KeyboardModifiers mods = event->modifiers();
    const bool ctrl = mods.testFlag(Qt::ControlModifier) || mods.testFlag(Qt::MetaModifier);
    const bool shift = mods.testFlag(Qt::ShiftModifier);

    const auto copySelectedToClipboard = [this]() {
        s_noteClipboard.clear();
        double minStart = std::numeric_limits<double>::max();
        for (const Note& n : m_noteList) {
            if (isSelected(n.key.itemId)) {
                minStart = std::min(minStart, n.startTime);
            }
        }
        if (minStart == std::numeric_limits<double>::max()) {
            return;
        }
        for (const Note& n : m_noteList) {
            if (isSelected(n.key.itemId)) {
                ClipboardNote cn;
                cn.relStart = n.startTime - minStart;
                cn.duration = n.duration;
                cn.pitch = n.pitch;
                cn.velocity = n.velocity;
                cn.channel = n.channel;
                s_noteClipboard.push_back(cn);
            }
        }
    };

    if (key == Qt::Key_Delete || key == Qt::Key_Backspace) {
        deleteSelectedNotes();
        event->accept();
        return;
    }

    if (key == Qt::Key_Escape) {
        if (m_dragKind != DragKind::None) {
            cancelActiveDrag();
            event->accept();
        } else if (hasSelection()) {
            clearSelection();
            event->accept();
        } else {
            event->ignore();
        }
        return;
    }

    if (ctrl && key == Qt::Key_A) {
        selectAllNotes();
        event->accept();
        return;
    }
    if (ctrl && key == Qt::Key_C) {
        copySelectedToClipboard();
        event->accept();
        return;
    }
    if (ctrl && key == Qt::Key_X) {
        copySelectedToClipboard();
        deleteSelectedNotes();
        event->accept();
        return;
    }
    if (ctrl && key == Qt::Key_V) {
        pasteClipboard();
        event->accept();
        return;
    }

    // Handle undo/redo directly so it also works inside the modal editor dialog,
    // where main-window PROJECT_PAGE shortcuts are not active.
    if (ctrl && key == Qt::Key_Z) {
        if (trackeditInteraction()) {
            if (shift) {
                trackeditInteraction()->redo();
            } else {
                trackeditInteraction()->undo();
            }
        }
        event->accept();
        return;
    }
    if (ctrl && key == Qt::Key_Y) {
        if (trackeditInteraction()) {
            trackeditInteraction()->redo();
        }
        event->accept();
        return;
    }

    if (key == Qt::Key_Up || key == Qt::Key_Down) {
        const int direction = (key == Qt::Key_Up) ? 1 : -1;
        transposeSelectedNotes(direction * (shift ? 12 : 1));
        event->accept();
        return;
    }

    if (key == Qt::Key_Left || key == Qt::Key_Right) {
        if (!m_selectedIds.empty()) {
            const double step = std::max(minNoteDuration(), effectiveGridDuration()) * (shift ? 4.0 : 1.0);
            double dt = (key == Qt::Key_Right ? step : -step);
            double minStart = std::numeric_limits<double>::max();
            for (const Note& n : m_noteList) {
                if (isSelected(n.key.itemId)) {
                    minStart = std::min(minStart, n.startTime);
                }
            }
            dt = std::max(dt, -minStart);

            Notes updates;
            for (const Note& n : m_noteList) {
                if (isSelected(n.key.itemId) && std::abs(dt) > 1e-9) {
                    Note copy = n;
                    copy.startTime = std::max(0.0, n.startTime + dt);
                    updates.push_back(copy);
                }
            }
            if (!updates.empty()) {
                trackeditInteraction()->setNotes(updates, true);
            }
        }
        event->accept();
        return;
    }

    event->ignore();
    QQuickPaintedItem::keyPressEvent(event);
}

bool PianoRollView::event(QEvent* event)
{
    if (!event) {
        return false;
    }

    switch (event->type()) {
    case QEvent::ShortcutOverride: {
        auto* ke = static_cast<QKeyEvent*>(event);
        if (isGridShortcutEvent(ke)) {
            event->accept();
            return true;
        }
        break;
    }
    case QEvent::ContextMenu: {
        auto* ce = static_cast<QContextMenuEvent*>(event);
        const QPointF local = mapFromGlobal(ce->globalPos());
        emit contextMenuRequested(local.x(), local.y());
        event->accept();
        return true;
    }
    case QEvent::FocusOut:
        if (m_dragKind != DragKind::None) {
            cancelActiveDrag();
        }
        break;
    default:
        break;
    }

    return QQuickPaintedItem::event(event);
}
