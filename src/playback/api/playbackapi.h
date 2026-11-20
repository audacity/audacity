/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <QVariantMap>

#include "api/apiobject.h"
#include "context/iglobalcontext.h"
#include "modularity/ioc.h"
#include "playback/iplaybackcontroller.h"

namespace au::playback::api {
//! Read-only view of the playback state for scripts (testflow, extensions)
class PlaybackApi : public muse::api::ApiObject
{
    Q_OBJECT
    Q_PROPERTY(bool isPlaying READ isPlaying)
    Q_PROPERTY(double position READ position)
    Q_PROPERTY(double cursor READ cursor)
    Q_PROPERTY(QVariantMap loopRegion READ loopRegion)

    muse::ContextInject<context::IGlobalContext> globalContext = { this };
    muse::ContextInject<IPlaybackController> playbackController = { this };

public:
    explicit PlaybackApi(muse::api::IApiEngine* e);

    //! Whether a playback stream is running (neither paused nor stopped)
    bool isPlaying() const;
    //! The playhead position, in seconds
    double position() const;
    //! Where the next play starts from (the last seek position), in seconds
    double cursor() const;
    //! The loop region as { start, end, active }: times in seconds, `active` is the loop toggle
    QVariantMap loopRegion() const;

private:
    bool hasProject() const;
};
}
