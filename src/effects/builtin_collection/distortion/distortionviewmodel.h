/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "effects/builtin/qml/Audacity/BuiltinEffects/builtineffectmodel.h"

#include <QList>
#include <QStringList>

#include <optional>

namespace au::effects {
class DistortionViewModel : public BuiltinEffectModel
{
    Q_OBJECT

    Q_PROPERTY(QStringList types READ types CONSTANT FINAL)
    Q_PROPERTY(int type READ type WRITE setType NOTIFY typeChanged FINAL)
    Q_PROPERTY(QList<QObject*> knobs READ knobs NOTIFY knobsChanged FINAL)
    Q_PROPERTY(bool dcBlockUsed READ dcBlockUsed NOTIFY typeChanged FINAL)
    Q_PROPERTY(bool dcBlock READ dcBlock WRITE setDcBlock NOTIFY dcBlockChanged FINAL)

public:
    DistortionViewModel(QObject* parent, int instanceId);

    QStringList types() const;

    int type() const;
    void setType(int newType);

    QList<QObject*> knobs() const;
    bool dcBlockUsed() const;

    bool dcBlock() const;
    void setDcBlock(bool newDcBlock);

signals:
    void typeChanged();
    void knobsChanged();
    void dcBlockChanged();

private:
    void doReload() override;
    void updateKnobs();

    QList<QObject*> m_knobs;
    std::optional<int> m_knobsType;
    //! What the user chose for a type that uses the DC blocking filter, to restore it when coming back to one
    bool m_savedDcBlock = false;
};

class DistortionViewModelFactory : public EffectViewModelFactory<DistortionViewModel>
{
};
}
