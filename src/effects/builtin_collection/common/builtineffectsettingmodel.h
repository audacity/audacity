/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "effects/builtin/qml/Audacity/BuiltinEffects/builtineffectinstanceaccess.h"
#include "effects/effects_base/irealtimeeffectservice.h"
#include "framework/global/async/asyncable.h"
#include "framework/global/modularity/ioc.h"
#include "trackedit/iprojecthistory.h"

#include <QObject>

namespace au::effects {
class BuiltinEffectSettingModel : public QObject, public muse::async::Asyncable, public muse::Contextable,
    public BuiltinEffectInstanceAccess
{
    Q_OBJECT
    Q_PROPERTY(EffectInstanceId instanceId READ instanceId CONSTANT FINAL)
    Q_PROPERTY(QString paramId READ paramId WRITE setParamId NOTIFY paramIdChanged FINAL)
    Q_PROPERTY(double value READ value WRITE setValue NOTIFY valueChanged FINAL)

    Q_PROPERTY(double min READ min CONSTANT FINAL)
    Q_PROPERTY(double max READ max CONSTANT FINAL)
    Q_PROPERTY(double step READ step CONSTANT FINAL)
    Q_PROPERTY(int decimals READ decimals CONSTANT FINAL)
    Q_PROPERTY(double defaultValue READ defaultValue CONSTANT FINAL)
    Q_PROPERTY(QString title READ title CONSTANT FINAL)
    Q_PROPERTY(QString unit READ unit CONSTANT FINAL)

    muse::ContextInject<IRealtimeEffectService> realtimeEffectService{ this };
    muse::ContextInject<trackedit::IProjectHistory> projectHistory{ this };

public:
    BuiltinEffectSettingModel(QObject* parent, int instanceId);
    ~BuiltinEffectSettingModel() override = default;

    Q_INVOKABLE void init();
    Q_INVOKABLE void commitSettings();

    EffectInstanceId instanceId() const { return m_accessInstanceId; }

    QString paramId() const;
    void setParamId(const QString& newParamId);

    virtual double value() const = 0;
    virtual void setValue(double newValue) = 0;

    virtual double min() const = 0;
    virtual double max() const = 0;
    virtual double step() const = 0;
    virtual int decimals() const = 0;
    virtual double defaultValue() const = 0;
    virtual QString title() const = 0;
    virtual QString unit() const = 0;

signals:
    void paramIdChanged();
    void valueChanged();

protected:
    QString m_paramId;
};

class AbstractBuiltinEffectSettingModelFactory : public QObject
{
    Q_OBJECT
public:
    virtual ~AbstractBuiltinEffectSettingModelFactory() = default;

    Q_INVOKABLE BuiltinEffectSettingModel* createModel(QObject* parent, int instanceId, const QString& paramId) const
    {
        BuiltinEffectSettingModel* model = doCreateModel(parent, instanceId);
        model->setParamId(paramId);
        return model;
    }

private:
    virtual BuiltinEffectSettingModel* doCreateModel(QObject* parent, int instanceId) const = 0;
};

template<typename T>
class BuiltinEffectSettingModelFactory : public AbstractBuiltinEffectSettingModelFactory
{
public:
    ~BuiltinEffectSettingModelFactory() override = default;

    BuiltinEffectSettingModel* doCreateModel(QObject* parent, int instanceId) const override
    {
        return new T(parent, instanceId);
    }
};

class AbstractSettingSpecModelFactory : public QObject
{
    Q_OBJECT
public:
    virtual ~AbstractSettingSpecModelFactory() = default;

    Q_INVOKABLE BuiltinEffectSettingModel* createModel(QObject* parent, int instanceId, const QString& paramId) const
    {
        return doCreateModel(parent, instanceId, paramId);
    }

    Q_INVOKABLE QList<QObject*> createModels(QObject* parent, int instanceId) const
    {
        return doCreateModels(parent, instanceId);
    }

private:
    virtual BuiltinEffectSettingModel* doCreateModel(QObject* parent, int instanceId, const QString& paramId) const = 0;
    virtual QList<QObject*> doCreateModels(QObject* parent, int instanceId) const = 0;
};
}
