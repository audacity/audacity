/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "builtineffectsettingmodel.h"
#include "measureunits.h"
#include "settingaccess.h"

#include "framework/global/log.h"
#include "framework/global/types/number.h"

#include <QString>

#include <algorithm>
#include <functional>
#include <iterator>
#include <utility>
#include <vector>

namespace au::effects {
template<typename Settings>
struct SettingSpec
{
    template<typename Member, typename Type, typename Value>
    SettingSpec(const EffectParameter<Settings, Member, Type, Value>& param, QString title, Unit unit,
                std::function<double(double)> adjust = nullptr)
        : id{QString::fromWCharArray(param.key)}, title{std::move(title)}, unit{std::move(unit)},
        access{makeSettingAccess(param, std::move(adjust))} {}

    QString id;
    QString title;
    Unit unit;
    SettingAccess<Settings> access;
};

template<typename Settings>
class SettingSpecModel : public BuiltinEffectSettingModel
{
public:
    SettingSpecModel(QObject* parent, int instanceId, SettingSpec<Settings> spec)
        : BuiltinEffectSettingModel{parent, instanceId}, m_spec{std::move(spec)}
    {
        m_paramId = m_spec.id;
    }

    double value() const override
    {
        return m_spec.access.get(settings<Settings>());
    }

    void setValue(double newValue) override
    {
        if (muse::is_equal(value(), newValue)) {
            return;
        }
        modifySettings<Settings>([this, newValue](EffectSettings& settings) {
            auto* s = settings.cast<Settings>();
            IF_ASSERT_FAILED(s) {
                return;
            }
            m_spec.access.set(*s, newValue);
        });
        emit valueChanged();
    }

    double min() const override { return m_spec.access.min; }
    double max() const override { return m_spec.access.max; }
    double step() const override { return m_spec.access.step; }
    int decimals() const override { return m_spec.access.decimals; }
    double defaultValue() const override { return m_spec.access.def; }
    QString title() const override { return m_spec.title; }
    QString unit() const override { return m_spec.unit.m_symbol; }

private:
    const SettingSpec<Settings> m_spec;
};

template<typename Specs>
class SettingSpecModelFactory : public AbstractSettingSpecModelFactory
{
    using Settings = typename Specs::Settings;
    using Model = SettingSpecModel<Settings>;

    BuiltinEffectSettingModel* doCreateModel(QObject* parent, int instanceId, const QString& paramId) const override
    {
        const std::vector<SettingSpec<Settings> > specs = Specs::specs();
        const auto it = std::ranges::find(specs, paramId, &SettingSpec<Settings>::id);
        IF_ASSERT_FAILED(it != specs.end()) {
            return nullptr;
        }
        return new Model(parent, instanceId, *it);
    }

    QList<QObject*> doCreateModels(QObject* parent, int instanceId) const override
    {
        QList<QObject*> models;
        std::ranges::transform(Specs::specs(), std::back_inserter(models), [parent, instanceId](SettingSpec<Settings> spec) {
            return new Model(parent, instanceId, std::move(spec));
        });
        return models;
    }
};
}
