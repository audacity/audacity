/*
 * Audacity: A Digital Audio Editor
 */
#include "pianorollpanelmodel.h"

#include "trackedit/dom/track.h"
#include "trackedit/itrackeditproject.h"
#include <algorithm>

using namespace au::projectscene;

namespace {
PianoRollOpenRequest g_lastOpenRequest;
muse::async::Channel<PianoRollOpenRequest> g_openRequests;
}

PianoRollOpenRequest& au::projectscene::lastPianoRollOpenRequest()
{
    return g_lastOpenRequest;
}

muse::async::Channel<PianoRollOpenRequest>& au::projectscene::pianoRollOpenRequests()
{
    return g_openRequests;
}

PianoRollPanelModel::PianoRollPanelModel(QObject* parent)
    : QObject(parent)
    , muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

void PianoRollPanelModel::init()
{
    if (m_initialized) {
        return;
    }
    m_initialized = true;

    if (globalContext()) {
        globalContext()->currentTrackeditProjectChanged().onNotify(this, [this]() {
            subscribeTrackRemoval();
            refreshFollowTrack(false);
            if (m_trackId < 0) {
                const qint64 id = resolveTargetMidiTrack();
                if (id >= 0) {
                    setTrackInternal(id);
                    emit fitNotesRequested();
                }
            }
        }, muse::async::Asyncable::Mode::SetReplace);
    }

    if (trackNavigationController()) {
        trackNavigationController()->focusedTrackChanged().onReceive(this, [this](trackedit::TrackId, bool) {
            refreshFollowTrack(true);
        }, muse::async::Asyncable::Mode::SetReplace);
    }

    if (selectionController()) {
        selectionController()->selectedTracksChanged().onReceive(this, [this](const trackedit::TrackIdList&) {
            refreshFollowTrack(true);
        }, muse::async::Asyncable::Mode::SetReplace);

        selectionController()->dataSelectedStartTimeSelected().onReceive(this, [this](trackedit::secs_t t) {
            // Keep track following up to date and scroll the view to the clicked section if needed.
            refreshFollowTrack(false);
            emit revealTimeRequested(t.raw());
        }, muse::async::Asyncable::Mode::SetReplace);
    }

    pianoRollOpenRequests().onReceive(this, [this](const PianoRollOpenRequest& req) {
        applyOpenRequest(req);
    }, muse::async::Asyncable::Mode::SetReplace);

    subscribeTrackRemoval();

    if (globalContext() && globalContext()->playbackState()) {
        auto ps = globalContext()->playbackState();
        m_playbackPosChannel = ps->playbackPositionChanged();
        m_playbackPosChannel.onReceive(this, [this](muse::secs_t pos) {
            const double time = std::max(0.0, static_cast<double>(pos));
            if (!qFuzzyCompare(m_playheadTime, time)) {
                m_playheadTime = time;
                emit playheadTimeChanged();
            }
            auto pstate = globalContext() ? globalContext()->playbackState() : nullptr;
            if (pstate && pstate->isPlaying()) {
                emit followPlayheadRequested(time);
            } else {
                emit revealTimeRequested(time);
            }
        }, muse::async::Asyncable::Mode::SetReplace);
        m_playheadTime = std::max(0.0, static_cast<double>(ps->playbackPosition()));
    }

    // Initial track: last explicit open target if still a MIDI track, else follow focus/selection.
    if (isMidiTrack(g_lastOpenRequest.trackId)) {
        m_trackId = g_lastOpenRequest.trackId;
        emit trackIdChanged();
        emit trackTitleChanged();
    } else {
        const qint64 id = resolveTargetMidiTrack();
        if (id >= 0) {
            m_trackId = id;
            emit trackIdChanged();
            emit trackTitleChanged();
        }
    }
}

bool PianoRollPanelModel::isMidiTrack(qint64 trackId) const
{
    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj || trackId < 0) {
        return false;
    }
    const auto t = prj->track(static_cast<trackedit::TrackId>(trackId));
    return t.has_value() && t->type == trackedit::TrackType::Midi;
}

qint64 PianoRollPanelModel::resolveTargetMidiTrack() const
{
    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj) {
        return -1;
    }

    if (trackNavigationController()) {
        const trackedit::TrackId focused = trackNavigationController()->focusedTrack();
        if (isMidiTrack(focused)) {
            return focused;
        }
    }

    if (selectionController()) {
        for (const trackedit::TrackId id : selectionController()->selectedTracks()) {
            if (isMidiTrack(id)) {
                return id;
            }
        }
    }

    for (const trackedit::Track& t : prj->trackList()) {
        if (t.type == trackedit::TrackType::Midi) {
            return t.id;
        }
    }
    return -1;
}

void PianoRollPanelModel::setTrackInternal(qint64 trackId)
{
    if (m_trackId == trackId) {
        return;
    }
    m_trackId = trackId;
    emit trackIdChanged();
    emit trackTitleChanged();
}

void PianoRollPanelModel::subscribeTrackRemoval()
{
    m_trackRemovedChannel.disconnect(this);
    m_trackRemovedChannel = muse::async::Channel<trackedit::Track>();
    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj) {
        return;
    }
    m_trackRemovedChannel = prj->trackRemoved();
    m_trackRemovedChannel.onReceive(this, [this](const trackedit::Track& t) {
        if (static_cast<qint64>(t.id) == m_trackId) {
            setTrackInternal(-1);
        }
    }, muse::async::Asyncable::Mode::SetReplace);
}

void PianoRollPanelModel::selectTrack(qint64 trackId)
{
    if (!isMidiTrack(trackId)) {
        return;
    }
    setTrackInternal(trackId);
    emit fitNotesRequested();
}

void PianoRollPanelModel::refreshFollowTrack(bool emitFitOnChange)
{
    // Follow focused/selected MIDI tracks, but stay on the current MIDI track when
    // the user clicks an audio or label track so the editor does not blank out.
    qint64 target = -1;
    if (trackNavigationController() && isMidiTrack(trackNavigationController()->focusedTrack())) {
        target = trackNavigationController()->focusedTrack();
    } else if (selectionController()) {
        for (const trackedit::TrackId id : selectionController()->selectedTracks()) {
            if (isMidiTrack(id)) {
                target = id;
                break;
            }
        }
    }

    if (target < 0) {
        if (isMidiTrack(m_trackId)) {
            return;
        }
        target = resolveTargetMidiTrack();
    }

    if (target >= 0 && target != m_trackId) {
        setTrackInternal(target);
        if (emitFitOnChange) {
            emit fitNotesRequested();
        }
    }
}

void PianoRollPanelModel::applyOpenRequest(const PianoRollOpenRequest& req)
{
    if (req.trackId >= 0 && isMidiTrack(req.trackId)) {
        setTrackInternal(req.trackId);
    }

    if (req.fitNotes) {
        emit fitNotesRequested();
    } else if (req.anchorTime >= 0.0) {
        emit revealTimeRequested(req.anchorTime);
    }
}

QString PianoRollPanelModel::trackTitle() const
{
    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (!prj || m_trackId < 0) {
        return QString();
    }
    const auto t = prj->track(static_cast<trackedit::TrackId>(m_trackId));
    return t.has_value() ? t->title.toQString() : QString();
}
