/*
* Audacity: A Digital Audio Editor
*/
#include "trackclipitem.h"

#include "fadetypeconversion.h"
#include "framework/global/realfn.h"

using namespace au::projectscene;

TrackClipItem::TrackClipItem(QObject* parent)
    : ViewTrackItem(parent)
{
    for (const auto signal : { &ViewTrackItem::selectedChanged, &ViewTrackItem::focusedChanged, &ViewTrackItem::draggedChanged,
                               &ViewTrackItem::isDragGhostChanged, &ViewTrackItem::titleEditRequestedChanged }) {
        connect(this, signal, this, &TrackClipItem::updateClipItemWanted);
    }
}

void TrackClipItem::setClip(const trackedit::Clip& clip)
{
    m_key = TrackItemKey(clip.key);
    m_title = clip.title;
    m_color = configuration()->clipColor(clip.colorIndex).toQColor();
    m_selectedColor = configuration()->clipSelectedColor(clip.colorIndex).toQColor();
    m_groupId = clip.groupId;
    m_pitch = clip.pitch;
    m_speed = clip.speed;
    m_fadeInDuration = clip.fadeInDuration;
    m_fadeOutDuration = clip.fadeOutDuration;
    m_fadeInType = toFadeTypesType(clip.fadeInType);
    m_fadeOutType = toFadeTypesType(clip.fadeOutType);
    m_clipStartTime = clip.startTime;
    m_clipEndTime = clip.endTime;

    emit titleChanged();
    emit pitchChanged();
    emit speedPercentageChanged();
    emit fadesChanged();
    emit colorChanged();
    emit groupIdChanged();
    emit contentChanged();
    emit timeChanged();
}

bool TrackClipItem::isGrouped() const
{
    return m_groupId != -1;
}

int TrackClipItem::pitch() const
{
    return m_pitch;
}

int TrackClipItem::speedPercentage() const
{
    return qRound(100.0 / m_speed);
}

bool TrackClipItem::isPitchModified() const
{
    return m_pitch != 0;
}

bool TrackClipItem::isSpeedModified() const
{
    return !muse::RealIsEqual(m_speed, 1.0);
}

double TrackClipItem::fadeInDuration() const
{
    return m_fadeInDuration;
}

double TrackClipItem::fadeOutDuration() const
{
    return m_fadeOutDuration;
}

FadeTypes::Type TrackClipItem::fadeInType() const
{
    return m_fadeInType;
}

FadeTypes::Type TrackClipItem::fadeOutType() const
{
    return m_fadeOutType;
}

void TrackClipItem::setSelectionPixels(double start, double width)
{
    if (muse::RealIsEqual(m_selectionStart, start) && muse::RealIsEqual(m_selectionWidth, width)) {
        return;
    }
    m_selectionStart = start;
    m_selectionWidth = width;
    emit selectionPixelsChanged();
}

void TrackClipItem::setDelegateRequested(bool requested)
{
    if (m_delegateRequested == requested) {
        return;
    }
    m_delegateRequested = requested;
    emit delegateRequestedChanged();
    updateClipItemWanted();
}

void TrackClipItem::setNeedsFullView(bool needsFullView)
{
    if (m_needsFullView == needsFullView) {
        return;
    }
    m_needsFullView = needsFullView;
    emit needsFullViewChanged();
    updateClipItemWanted();
}

void TrackClipItem::setInView(bool inView)
{
    if (m_inView == inView) {
        return;
    }
    m_inView = inView;
    emit inViewChanged();
}

void TrackClipItem::setNavigationEntry(bool entry)
{
    if (m_navigationEntry == entry) {
        return;
    }
    m_navigationEntry = entry;
    emit navigationEntryChanged();
}

void TrackClipItem::setReachableByKeyboard(bool reachable)
{
    if (m_reachableByKeyboard == reachable) {
        return;
    }
    m_reachableByKeyboard = reachable;
    updateClipItemWanted();
}

void TrackClipItem::updateClipItemWanted()
{
    const bool wanted = m_needsFullView || m_delegateRequested || selected() || focused() || dragged() || isDragGhost()
                        || titleEditRequested() || m_reachableByKeyboard;
    if (m_clipItemWanted == wanted) {
        return;
    }
    m_clipItemWanted = wanted;
    emit clipItemWantedChanged();
}

void TrackClipItem::setNeighborDistances(double left, double right)
{
    if (muse::RealIsEqual(m_distanceToLeftNeighbor, left) && muse::RealIsEqual(m_distanceToRightNeighbor, right)) {
        return;
    }
    m_distanceToLeftNeighbor = left;
    m_distanceToRightNeighbor = right;
    emit neighborDistancesChanged();
}

void TrackClipItem::setFullViewShown(bool shown)
{
    if (m_fullViewShown == shown) {
        return;
    }
    m_fullViewShown = shown;
    emit fullViewShownChanged();
}

bool TrackClipItem::isBeingRecorded() const
{
    return m_isBeingRecorded;
}

void TrackClipItem::setIsBeingRecorded(bool isBeingRecorded)
{
    if (m_isBeingRecorded == isBeingRecorded) {
        return;
    }
    m_isBeingRecorded = isBeingRecorded;
    emit isBeingRecordedChanged();
}
