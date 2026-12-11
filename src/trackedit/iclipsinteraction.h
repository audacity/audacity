/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "global/types/string.h"
#include "global/types/secs.h"
#include "global/types/ret.h"
#include "global/async/channel.h"
#include "global/progress.h"

#include "trackedittypes.h"
#include "timespan.h"
#include "itrackdata.h"

#include "modularity/imoduleinterface.h"

namespace au::trackedit {
class IClipsInteraction : MODULE_EXPORT_INTERFACE
{
    INTERFACE_ID(IClipsInteraction)

public:
    virtual ~IClipsInteraction() = default;

    virtual secs_t clipStartTime(const ClipKey& clipKey) const = 0;
    virtual secs_t clipEndTime(const trackedit::ClipKey& clipKey) const = 0;
    virtual secs_t clipDuration(const ClipKey& clipKey) const = 0;

    virtual bool changeClipStartTime(const ClipKey& clipKey, secs_t newStartTime, bool completed) = 0;
    virtual bool changeClipsStartTime(const ClipKeyList& clipKeys, secs_t timePositionOffset, bool completed) = 0;
    virtual muse::async::Channel<ClipKey, secs_t /*newStartTime*/, bool /*completed*/> clipStartTimeChanged() const = 0;

    virtual bool changeClipTitle(const ClipKey& clipKey, const muse::String& newTitle) = 0;
    virtual bool changeClipPitch(const ClipKey& clipKey, int pitch) = 0;
    virtual bool resetClipPitch(const ClipKey& clipKey) = 0;
    virtual bool changeClipSpeed(const ClipKey& clipKey, double speed) = 0;
    virtual bool resetClipSpeed(const ClipKey& clipKey) = 0;
    virtual bool changeClipColor(const ClipKey& clipKey, ClipColorIndex colorIndex) = 0;
    virtual bool changeClipFadeIn(const ClipKey& clipKey, secs_t duration) = 0;
    virtual bool changeClipFadeOut(const ClipKey& clipKey, secs_t duration) = 0;
    virtual bool changeClipFadeInType(const ClipKey& clipKey, FadeType type) = 0;
    virtual bool changeClipFadeOutType(const ClipKey& clipKey, FadeType type) = 0;
    virtual bool changeClipOptimizeForVoice(const ClipKey& clipKey, bool optimize) = 0;
    virtual bool renderClipPitchAndSpeed(const ClipKey& clipKey) = 0;

    virtual ITrackDataPtr cutClip(const ClipKey& clipKey) = 0;
    virtual ITrackDataPtr copyClip(const ClipKey& clipKey) = 0;
    virtual std::optional<TimeSpan> removeClip(const ClipKey& clipKey) = 0;
    virtual bool removeClips(const ClipKeyList& clipKeyList, bool moveClips) = 0;
    virtual muse::RetVal<ClipKeyList> moveClips(const ClipKeyList& clipKeyList, secs_t timePositionOffset, int trackPositionOffset) = 0;

    virtual bool splitClipsAtSilences(const ClipKeyList& clipKeyList) = 0;
    virtual bool splitClipsIntoNewTracks(const ClipKeyList& clipKeyList) = 0;

    virtual bool duplicateClip(const ClipKey& clipKey) = 0;
    virtual bool duplicateClips(const ClipKeyList& clipKeyList) = 0;
    virtual ITrackDataPtr clipSplitCut(const ClipKey& clipKey) = 0;
    virtual bool clipSplitDelete(const ClipKey& clipKey) = 0;

    // Each returns how far the edited edge moved in seconds (new time - old time) for the first changed clip, nullopt if no clip changed
    virtual std::optional<secs_t> trimClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration,
                                                bool completed) = 0;
    virtual std::optional<secs_t> trimClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration,
                                                 bool completed) = 0;

    virtual std::optional<secs_t> stretchClipsLeft(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration,
                                                   bool completed) = 0;
    virtual std::optional<secs_t> stretchClipsRight(const ClipKeyList& clipKeyList, secs_t deltaSec, secs_t minClipDuration,
                                                    bool completed) = 0;

    virtual muse::Ret makeRoomForClip(const trackedit::ClipKey& clipKey) = 0;
    virtual muse::Ret makeRoomForClips(const ClipKeyList& clipKeys) = 0;

    virtual ClipKeyList clipsOnTrack(const trackedit::TrackId trackId) = 0;

    virtual bool toggleStretchToMatchProjectTempo(const ClipKey& clipKey) = 0;

    virtual int64_t clipGroupId(const trackedit::ClipKey& clipKey) const = 0;
    virtual void setClipGroupId(const trackedit::ClipKey& clipKey, int64_t id) = 0;
    virtual ClipKeyList clipsInGroup(int64_t id) const = 0;

    virtual muse::Progress progress() const = 0;

    //! TODO
    virtual bool clipTransferNeedsDownmixing(const std::vector<ITrackDataPtr>& srcTracks, const TrackIdList& dstTracks) const = 0;
    virtual bool userIsOkWithDownmixing() const = 0;
};
}
