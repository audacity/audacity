/*
 * Audacity: A Digital Audio Editor
 */
#include "distortionviewmodel.h"
#include "distortioneffect.h"
#include "distortionsettingspecs.h"

#include "framework/global/log.h"

#include <algorithm>
#include <iterator>
#include <span>
#include <utility>

using namespace au::effects;

DistortionViewModel::DistortionViewModel(QObject* parent, int instanceId)
    : BuiltinEffectModel(parent, instanceId)
{
}

void DistortionViewModel::doReload()
{
    updateKnobs();
    emit typeChanged();
    emit dcBlockChanged();
}

void DistortionViewModel::updateKnobs()
{
    const int currentType = type();
    if (m_knobsType == currentType) {
        return;
    }
    m_knobsType = currentType;

    const QList<QObject*> oldKnobs = std::exchange(m_knobs, {});
    std::ranges::transform(DistortionSettingSpecs::specs(currentType), std::back_inserter(m_knobs),
                           [this](SettingSpec<EffectDistortionSettings> spec) -> QObject* {
        return new SettingSpecModel<EffectDistortionSettings>(this, m_instanceId, std::move(spec));
    });
    emit knobsChanged();

    std::ranges::for_each(oldKnobs, &QObject::deleteLater);
}

QStringList DistortionViewModel::types() const
{
    QStringList result;
    std::ranges::transform(std::span { DistortionEffect::kTableTypeStrings }, std::back_inserter(result),
                           [](const EnumValueSymbol& symbol) { return symbol.Msgid().translated(); });
    return result;
}

int DistortionViewModel::type() const
{
    return settings<EffectDistortionSettings>().mTableChoiceIndx;
}

void DistortionViewModel::setType(int newType)
{
    IF_ASSERT_FAILED(newType >= DistortionEffect::TableTypeIndx.min && newType <= DistortionEffect::TableTypeIndx.max) {
        return;
    }
    if (type() == newType) {
        return;
    }
    modifySettings<EffectDistortionSettings>([newType](EffectSettings& settings) {
        settings.cast<EffectDistortionSettings>()->mTableChoiceIndx = newType;
    });
    updateKnobs();
    emit typeChanged();
}

QList<QObject*> DistortionViewModel::knobs() const
{
    return m_knobs;
}

bool DistortionViewModel::dcBlockUsed() const
{
    const auto t = static_cast<DistortionEffect::kTableType>(type());
    return t == DistortionEffect::kEvenHarmonics || t == DistortionEffect::kRectifier;
}

bool DistortionViewModel::dcBlock() const
{
    return settings<EffectDistortionSettings>().mDCBlock;
}

void DistortionViewModel::setDcBlock(bool newDcBlock)
{
    if (dcBlock() == newDcBlock) {
        return;
    }
    modifySettings<EffectDistortionSettings>([newDcBlock](EffectSettings& settings) {
        settings.cast<EffectDistortionSettings>()->mDCBlock = newDcBlock;
    });
    emit dcBlockChanged();
}
