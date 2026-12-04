/*
 * Audacity: A Digital Audio Editor
 */
#include "legacycompressoreffect.h"

#include "framework/global/types/number.h"

using namespace au::effects;

EffectGroup LegacyCompressorEffect::GetGroup() const
{
    return EffectGroup::VolumeAndCompression;
}

bool operator==(const LegacyCompressorSettings& a, const LegacyCompressorSettings& b)
{
    return muse::is_equal(a.thresholdDb, b.thresholdDb)
           && muse::is_equal(a.noiseFloorDb, b.noiseFloorDb)
           && muse::is_equal(a.ratio, b.ratio)
           && muse::is_equal(a.attackTime, b.attackTime)
           && muse::is_equal(a.releaseTime, b.releaseTime)
           && a.normalize == b.normalize
           && a.usePeak == b.usePeak;
}
