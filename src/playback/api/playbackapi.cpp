/*
 * Audacity: A Digital Audio Editor
 */
#include "playbackapi.h"

using namespace au::playback;
using namespace au::playback::api;

PlaybackApi::PlaybackApi(muse::api::IApiEngine* e)
    : ApiObject(e)
{
}

bool PlaybackApi::hasProject() const
{
    return globalContext() && globalContext()->currentProject() && playbackController();
}

bool PlaybackApi::isPlaying() const
{
    const auto state = globalContext() ? globalContext()->playbackState() : nullptr;
    return state ? state->isPlaying() : false;
}

double PlaybackApi::position() const
{
    const auto state = globalContext() ? globalContext()->playbackState() : nullptr;
    return state ? state->playbackPosition().to_double() : 0.0;
}

double PlaybackApi::cursor() const
{
    return hasProject() ? playbackController()->lastPlaybackSeekTime().to_double() : 0.0;
}

QVariantMap PlaybackApi::loopRegion() const
{
    QVariantMap region;
    if (!hasProject()) {
        return region;
    }

    const PlaybackRegion loop = playbackController()->loopRegion();
    region["start"] = loop.start.to_double();
    region["end"] = loop.end.to_double();
    region["active"] = playbackController()->isLoopRegionActive();
    return region;
}
