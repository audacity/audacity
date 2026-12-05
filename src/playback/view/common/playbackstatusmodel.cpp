/*
* Audacity: A Digital Audio Editor
*/
#include "playbackstatusmodel.h"

#include <cmath>

#include "framework/global/translation.h"

using namespace au::playback;

static constexpr int NORMAL_SPEED_PERCENT = 100;

PlaybackStatusModel::PlaybackStatusModel(QObject* parent)
    : QObject(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

void PlaybackStatusModel::init()
{
    playbackController()->isPlayingChanged().onNotify(this, [this]() {
        emit statusChanged();
    });

    recordController()->isRecordingChanged().onNotify(this, [this]() {
        emit statusChanged();
    });

    configuration()->playbackSpeedChanged().onNotify(this, [this]() {
        emit statusChanged();
    });

    emit statusChanged();
}

QString PlaybackStatusModel::status() const
{
    if (recordController()->isRecording()) {
        return muse::qtrc("playback", "Recording");
    }

    if (playbackController()->isPlaying()) {
        const int percent = speedPercent();
        if (percent == NORMAL_SPEED_PERCENT) {
            return muse::qtrc("playback", "Playing");
        }
        //: %1 is the playback speed, as a percentage of the normal speed
        return muse::qtrc("playback", "Playing at %1%").arg(percent);
    }

    if (playbackController()->isPaused()) {
        return muse::qtrc("playback", "Paused");
    }

    return muse::qtrc("playback", "Stopped");
}

QString PlaybackStatusModel::speed() const
{
    const int percent = speedPercent();
    if (percent == NORMAL_SPEED_PERCENT || recordController()->isRecording() || playbackController()->isPlaying()) {
        return QString();
    }

    //: %1 is the playback speed, as a percentage of the normal speed
    return muse::qtrc("playback", "%1%").arg(percent);
}

int PlaybackStatusModel::speedPercent() const
{
    return static_cast<int>(std::lround(configuration()->playbackSpeed() * 100.0));
}
