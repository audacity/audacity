/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "effects/builtin/qml/Audacity/BuiltinEffects/builtineffectmodel.h"

namespace au::effects {
class LegacyCompressorViewModel : public BuiltinEffectModel
{
    Q_OBJECT

public:
    LegacyCompressorViewModel(QObject* parent, int instanceId);

    Q_INVOKABLE QList<QVariantMap> compressionCurve(int from, int to, int count) const;

signals:
    void compressionCurveChanged();

private:
    void doReload() override;
};

class LegacyCompressorViewModelFactory : public EffectViewModelFactory<LegacyCompressorViewModel>
{
};
}
