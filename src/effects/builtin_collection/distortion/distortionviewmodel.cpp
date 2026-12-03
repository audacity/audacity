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

namespace {
bool usesDcBlock(int type)
{
    const auto t = static_cast<DistortionEffect::kTableType>(type);
    return t == DistortionEffect::kEvenHarmonics || t == DistortionEffect::kRectifier;
}
}

DistortionViewModel::DistortionViewModel(QObject* parent, int instanceId)
    : BuiltinEffectModel(parent, instanceId)
{
}

void DistortionViewModel::doReload()
{
    if (dcBlockUsed()) {
        m_savedDcBlock = dcBlock();
    }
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
    // The processing filters whenever the setting is on, so it is turned off for the types that do not use it
    const bool newDcBlock = usesDcBlock(newType) && m_savedDcBlock;
    modifySettings<EffectDistortionSettings>([newType, newDcBlock](EffectSettings& settings) {
        auto* const s = settings.cast<EffectDistortionSettings>();
        s->mTableChoiceIndx = newType;
        s->mDCBlock = newDcBlock;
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
    return usesDcBlock(type());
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
