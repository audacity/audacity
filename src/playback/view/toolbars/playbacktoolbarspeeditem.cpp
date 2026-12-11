/*
* Audacity: A Digital Audio Editor
*/
#include "playbacktoolbarspeeditem.h"

#include <cmath>

#include "playback/playbackcommands.h"
#include "playback/playbacktypes.h"

using namespace au::playback;

namespace {
int toPercent(const double speed)
{
    return static_cast<int>(std::lround(speed * 100.0));
}
}

PlaybackToolBarSpeedItem::PlaybackToolBarSpeedItem(const muse::rcommand::CommandInfo& info,
                                                   muse::uicomponents::ToolBarItemType::Type type,
                                                   QObject* parent)
    : muse::uicomponents::ToolBarItem(info, type, parent)
{
    configuration()->playbackSpeedChanged().onNotify(this, [this]() {
        emit percentChanged();
    });

    configuration()->preservePitchAtSpeedChanged().onNotify(this, [this]() {
        emit preservePitchChanged();
    });

    recordController()->isRecordingChanged().onNotify(this, [this]() {
        updateState();
    });

    updateState();
}

int PlaybackToolBarSpeedItem::percent() const
{
    return toPercent(configuration()->playbackSpeed());
}

void PlaybackToolBarSpeedItem::setPercent(int percent)
{
    if (percent == this->percent()) {
        return;
    }

    configuration()->setPlaybackSpeed(percent / 100.0);
}

int PlaybackToolBarSpeedItem::minPercent() const
{
    return toPercent(MIN_PLAYBACK_SPEED);
}

int PlaybackToolBarSpeedItem::maxPercent() const
{
    return toPercent(MAX_PLAYBACK_SPEED);
}

bool PlaybackToolBarSpeedItem::preservePitch() const
{
    return configuration()->preservePitchAtSpeed();
}

void PlaybackToolBarSpeedItem::setPreservePitch(bool preserve)
{
    if (preserve == preservePitch()) {
        return;
    }

    configuration()->setPreservePitchAtSpeed(preserve);
}

void PlaybackToolBarSpeedItem::stepUp()
{
    commandDispatcher()->dispatch(PLAYBACK_INCREASE_SPEED_COMMAND);
}

void PlaybackToolBarSpeedItem::stepDown()
{
    commandDispatcher()->dispatch(PLAYBACK_DECREASE_SPEED_COMMAND);
}

void PlaybackToolBarSpeedItem::updateState()
{
    setCommandState(muse::rcommand::CommandState(!recordController()->isRecording()));
}
