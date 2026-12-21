/*
* Audacity: A Digital Audio Editor
*/

#include "loopregionmodel.h"

#include "playback/iplayer.h"

namespace au {
LoopRegionModel::LoopRegionModel(QObject* parent)
    : QObject{parent}, muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

void LoopRegionModel::init()
{
    playbackController()->loopRegionChanged().onNotify(this, [this]() {
        onLoopRegionChanged();
    });
}

double LoopRegionModel::start() const
{
    return m_start;
}

void LoopRegionModel::setStart(double newStart)
{
    if (muse::is_equal(m_start, newStart)) {
        return;
    }
    m_start = newStart;
    emit startChanged();
}

double LoopRegionModel::end() const
{
    return m_end;
}

void LoopRegionModel::setEnd(double newEnd)
{
    if (muse::is_equal(m_end, newEnd)) {
        return;
    }
    m_end = newEnd;
    emit endChanged();
}

bool LoopRegionModel::active() const
{
    return m_active;
}

void LoopRegionModel::setActive(bool newActive)
{
    if (m_active == newActive) {
        return;
    }
    m_active = newActive;
    emit activeChanged();
}

void LoopRegionModel::onLoopRegionChanged()
{
    const auto region = playbackController()->loopRegion();
    setStart(region.start);
    setEnd(region.end);
    setActive(playbackController()->isLoopRegionActive());
}
}
