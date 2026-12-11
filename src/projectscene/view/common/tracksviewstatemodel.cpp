/*
* Audacity: A Digital Audio Editor
*/
#include "tracksviewstatemodel.h"

#include <algorithm>

#include "trackedit/itrackeditproject.h"

using namespace au::projectscene;
using namespace au::project;

TracksViewStateModel::TracksViewStateModel(QObject* parent)
    : QObject(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

IProjectViewStatePtr TracksViewStateModel::viewState() const
{
    IAudacityProjectPtr prj = globalContext()->currentProject();
    return prj ? prj->viewState() : nullptr;
}

void TracksViewStateModel::init()
{
    globalContext()->currentProjectChanged().onNotify(this, [this]() {
        init();
    }, muse::async::Asyncable::Mode::SetReplace);

    IProjectViewStatePtr vs = viewState();
    if (!vs) {
        return;
    }

    m_tracksVerticalOffset = vs->tracksVerticalOffset();
    m_tracksVerticalOffset.ch.onReceive(this, [this](int y) {
        m_tracksVerticalOffset.val = y;
        emit tracksVerticalOffsetChanged();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_tracksVerticalScrollLocked = vs->tracksVerticalScrollLocked();
    m_tracksVerticalScrollLocked.ch.onReceive(this, [this](bool locked) {
        m_tracksVerticalScrollLocked.val = locked;
        emit tracksVerticalScrollLockedChanged();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_snapEnabled = vs->isSnapEnabled();
    vs->snap().ch.onReceive(this, [this](const Snap& snap) {
        if (m_snapEnabled != snap.enabled) {
            m_snapEnabled = snap.enabled;
            emit snapEnabledChanged();
        }
    }, muse::async::Asyncable::Mode::SetReplace);

    m_altPressed = vs->altPressed();
    m_altPressed.ch.onReceive(this, [this](bool v) {
        m_altPressed.val = v;
        emit altPressedChanged();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_ctrlPressed = vs->ctrlPressed();
    m_ctrlPressed.ch.onReceive(this, [this](bool v) {
        m_ctrlPressed.val = v;
        emit ctrlPressedChanged();
    }, muse::async::Asyncable::Mode::SetReplace);

    m_keyboardMoveActive = vs->keyboardMoveActive();
    m_keyboardMoveActive.ch.onReceive(this, [this](bool v) {
        m_keyboardMoveActive.val = v;
        emit keyboardMoveActiveChanged();
    }, muse::async::Asyncable::Mode::SetReplace);
}

bool TracksViewStateModel::snapEnabled() const
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        return vs->isSnapEnabled();
    }

    return false;
}

bool TracksViewStateModel::isItemEditInProgress() const
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        return !muse::RealIsEqual(vs->itemEditStartTimeOffset(), -1.0);
    }
    return false;
}

au::trackedit::TrackId TracksViewStateModel::trackAtPosition(double x, double y) const
{
    UNUSED(x);
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        return vs->trackAtPosition(y);
    }
    return {};
}

void TracksViewStateModel::changeTracksVerticalOffset(int deltaY)
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        vs->changeTracksVerticalOffset(deltaY);
    }
}

void TracksViewStateModel::setMouseY(double y)
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        vs->setMousePositionY(y);
    }
}

void TracksViewStateModel::requestVerticalScrollLock()
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        vs->setTracksVerticalScrollLocked(true);
    }
}

void TracksViewStateModel::requestVerticalScrollUnlock()
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        vs->setTracksVerticalScrollLocked(false);
    }
}

void TracksViewStateModel::setTracksViewportHeight(int height)
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        vs->setTracksViewportHeight(height);
    }
}

void TracksViewStateModel::ensureVerticallyVisible(int viewContentY, int viewHeight, int itemY, int itemHeight)
{
    static constexpr int PADDING = 10;

    int itemTop = itemY;
    int itemBottom = itemY + itemHeight;

    int viewTop = viewContentY;
    int viewBottom = viewContentY + viewHeight;

    int delta = 0;

    if (itemTop >= (viewTop + PADDING) && itemBottom <= (viewBottom - PADDING)) {
        delta = 0;
    } else if (itemTop < (viewTop + PADDING)) {
        delta = itemTop - (viewTop + PADDING);
    } else if (itemBottom > (viewBottom - PADDING)) {
        delta = itemBottom - (viewBottom - PADDING);
    }

    int newOffset = viewContentY + delta;
    if (newOffset < 0) {
        changeTracksVerticalOffset(0);
    } else {
        changeTracksVerticalOffset(newOffset);
    }
}

int TracksViewStateModel::tracksVerticalOffset() const
{
    return m_tracksVerticalOffset.val;
}

bool TracksViewStateModel::tracksVerticalScrollLocked() const
{
    return m_tracksVerticalScrollLocked.val;
}

int TracksViewStateModel::tracksVerticalScrollPadding() const
{
    return m_tracksVerticalScrollPadding;
}

int TracksViewStateModel::trackHeight(trackedit::TrackId trackId) const
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        return vs->trackHeight(trackId).val;
    }
    return {};
}

int TracksViewStateModel::trackVerticalPosition(trackedit::TrackId trackId) const
{
    IProjectViewStatePtr vs = viewState();
    if (vs) {
        return vs->trackVerticalPosition(trackId);
    }
    return {};
}

int TracksViewStateModel::tracksHeightAbove(int trackIndex) const
{
    const IProjectViewStatePtr vs = viewState();
    const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!vs || !prj) {
        return 0;
    }

    const trackedit::TrackIdList tracks = prj->trackIdList();
    const int count = std::min(trackIndex, static_cast<int>(tracks.size()));
    int height = 0;
    for (int i = 0; i < count; ++i) {
        height += vs->trackHeight(tracks[i]).val;
    }
    return height;
}

int TracksViewStateModel::trackIndexAtHeight(int height) const
{
    const IProjectViewStatePtr vs = viewState();
    const trackedit::ITrackeditProjectPtr prj = globalContext()->currentTrackeditProject();
    if (!vs || !prj) {
        return -1;
    }

    const trackedit::TrackIdList tracks = prj->trackIdList();
    const int count = static_cast<int>(tracks.size());
    int bottom = 0;
    for (int i = 0; i < count; ++i) {
        bottom += vs->trackHeight(tracks[i]).val;
        if (height < bottom) {
            return i;
        }
    }
    return count - 1;
}

bool TracksViewStateModel::altPressed() const
{
    return m_altPressed.val;
}

bool TracksViewStateModel::ctrlPressed() const
{
    return m_ctrlPressed.val;
}

bool TracksViewStateModel::keyboardMoveActive() const
{
    return m_keyboardMoveActive.val;
}
