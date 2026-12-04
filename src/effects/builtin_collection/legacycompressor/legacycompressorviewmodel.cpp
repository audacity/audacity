/*
 * Audacity: A Digital Audio Editor
 */
#include "legacycompressorviewmodel.h"
#include "au3-builtin-effects/LegacyCompressorBase.h"

namespace au::effects {
namespace {
double outputDb(double inputDb, double thresholdDb, double ratio)
{
    return inputDb < thresholdDb
           ? inputDb + thresholdDb * (1.0 / ratio - 1.0)
           : inputDb / ratio;
}
}

LegacyCompressorViewModel::LegacyCompressorViewModel(QObject* parent, int instanceId)
    : BuiltinEffectModel{parent, instanceId}
{
}

QList<QVariantMap> LegacyCompressorViewModel::compressionCurve(int from, int to, int count) const
{
    const auto& s = settings<LegacyCompressorSettings>();
    QList<QVariantMap> points;
    points.reserve(count);
    for (int i = 0; i < count; ++i) {
        const double db = from + (to - from) * static_cast<double>(i) / (count - 1);
        points.append({ { "x", db }, { "y", outputDb(db, s.thresholdDb, s.ratio) } });
    }
    return points;
}

void LegacyCompressorViewModel::doReload()
{
    emit compressionCurveChanged();
}
}
