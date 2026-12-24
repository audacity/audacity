/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <QColor>
#include <QObject>

#include "modularity/ioc.h"
#include "trackedit/dom/instrument.h"
#include "trackedit/itrackeditinteraction.h"
#include "au3-midi-track/MidiInstrumentSpec.h"

namespace au::projectscene {
class CustomToneModel : public QObject, public muse::Contextable
{
    Q_OBJECT

    Q_PROPERTY(QString name READ name WRITE setName NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double harmonic2 READ harmonic2 WRITE setHarmonic2 NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double harmonic3 READ harmonic3 WRITE setHarmonic3 NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double harmonic4 READ harmonic4 WRITE setHarmonic4 NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double attack READ attack WRITE setAttack NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double decay READ decay WRITE setDecay NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double sustain READ sustain WRITE setSustain NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double release READ release WRITE setRelease NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double vibrato READ vibrato WRITE setVibrato NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double unison READ unison WRITE setUnison NOTIFY paramsChanged FINAL)
    Q_PROPERTY(QColor colorHex READ colorHex WRITE setColorHex NOTIFY paramsChanged FINAL)

public:
    explicit CustomToneModel(QObject* parent = nullptr);

    QString name() const { return m_name; }
    void setName(const QString& v) { if (m_name != v) { m_name = v; emit paramsChanged(); } }

    double harmonic2() const { return m_params.harmonics[1]; }
    void setHarmonic2(double v);
    double harmonic3() const { return m_params.harmonics[2]; }
    void setHarmonic3(double v);
    double harmonic4() const { return m_params.harmonics[3]; }
    void setHarmonic4(double v);

    double attack() const { return m_params.attack; }
    void setAttack(double v);
    double decay() const { return m_params.decay; }
    void setDecay(double v);
    double sustain() const { return m_params.sustain; }
    void setSustain(double v);
    double release() const { return m_params.release; }
    void setRelease(double v);
    double vibrato() const;
    void setVibrato(double v);
    double unison() const { return m_params.unison; }
    void setUnison(double v);

    QColor colorHex() const { return QColor(QString::fromStdString(m_colorHex)); }
    void setColorHex(const QColor& c);

    Q_INVOKABLE void randomize();
    Q_INVOKABLE void audition();
    Q_INVOKABLE bool saveAndApply(qint64 trackId);

signals:
    void paramsChanged();
    void saved();

private:
    MidiInstrumentSpec toSpec() const;
    void setParam(double& field, double value);
    void setParam(float& field, double value);

    trackedit::CustomToneParams m_params;
    QString m_name;
    std::string m_colorHex = "#61d9a4";

    muse::ContextInject<trackedit::ITrackeditInteraction> trackeditInteraction { this };
};
}