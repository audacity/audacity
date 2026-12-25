/*
 * Audacity: A Digital Audio Editor
 */
#include "customtonemodel.h"

#include <QColor>
#include <algorithm>
#include <chrono>
#include <random>

#include "au3-midi-track/NoteAuditioner.h"

using namespace au::projectscene;

namespace {
template<typename T>
T clampVal(T v, T lo, T hi) { return std::clamp(v, lo, hi); }
}

CustomToneModel::CustomToneModel(QObject* parent)
    : QObject(parent)
    , muse::Contextable(muse::iocCtxForQmlObject(this))
{
    m_name = QStringLiteral("Custom Tone 1");
}

void CustomToneModel::setParam(double& field, double value)
{
    if (!qFuzzyCompare(field, value)) {
        field = value;
        emit paramsChanged();
    }
}

void CustomToneModel::setParam(float& field, double value)
{
    const float fv = static_cast<float>(value);
    if (field != fv) {
        field = fv;
        emit paramsChanged();
    }
}

void CustomToneModel::setHarmonic2(double v) { setParam(m_params.harmonics[1], v); }
void CustomToneModel::setHarmonic3(double v) { setParam(m_params.harmonics[2], v); }
void CustomToneModel::setHarmonic4(double v) { setParam(m_params.harmonics[3], v); }
void CustomToneModel::setAttack(double v) { setParam(m_params.attack, clampVal(v, 0.001, 0.5)); }
void CustomToneModel::setDecay(double v) { setParam(m_params.decay, clampVal(v, 0.0, 20.0)); }
void CustomToneModel::setSustain(double v) { setParam(m_params.sustain, clampVal(v, 0.02, 1.0)); }
void CustomToneModel::setRelease(double v) { setParam(m_params.release, clampVal(v, 0.005, 0.6)); }

double CustomToneModel::vibrato() const
{
    return m_params.vibratoDepth / 0.01;
}

void CustomToneModel::setVibrato(double v)
{
    const double depth = clampVal(v, 0.0, 1.0) * 0.01;
    setParam(m_params.vibratoDepth, depth);
    m_params.vibratoRate = 5.0;
}

void CustomToneModel::setUnison(double v)
{
    const float u = static_cast<float>(clampVal(v, 0.0, 1.0));
    if (m_params.unison != u) {
        m_params.unison = u;
        m_params.detune = 1.0 + 0.004 * u;
        emit paramsChanged();
    }
}

void CustomToneModel::setColorHex(const QColor& c)
{
    const std::string hex = c.name().toStdString();
    if (m_colorHex != hex) {
        m_colorHex = hex;
        emit paramsChanged();
    }
}

void CustomToneModel::randomize()
{
    static std::mt19937 rng(static_cast<unsigned>(std::chrono::steady_clock::now().time_since_epoch().count()));
    std::uniform_real_distribution<double> unit(0.0, 1.0);

    m_params.harmonics[0] = 1.0f;
    m_params.harmonics[1] = static_cast<float>(unit(rng) * 0.95);
    m_params.harmonics[2] = static_cast<float>(unit(rng) * 0.85);
    m_params.harmonics[3] = static_cast<float>(unit(rng) * 0.6);
    m_params.harmonics[4] = static_cast<float>(m_params.harmonics[2] * 0.4);
    m_params.harmonics[5] = static_cast<float>(m_params.harmonics[3] * 0.3);

    m_params.attack = 0.003 + unit(rng) * 0.16;
    m_params.decay = 0.5 + unit(rng) * 7.0;
    m_params.sustain = 0.15 + unit(rng) * 0.8;
    m_params.release = 0.03 + unit(rng) * 0.18;
    m_params.vibratoDepth = unit(rng) * 0.007;
    m_params.vibratoRate = 3.5 + unit(rng) * 3.0;
    m_params.unison = static_cast<float>(unit(rng) * 0.6);
    m_params.detune = 1.0 + 0.004 * m_params.unison;

    static const char* const PALETTE[] = {
        "#5b8ff9", "#61d9a4", "#f6bd16", "#7262fd", "#e8684a", "#6dc8ec", "#f08bb4", "#ff9d4d", "#9270ca"
    };
    m_colorHex = PALETTE[static_cast<int>(unit(rng) * 9.0) % 9];

    emit paramsChanged();
}

MidiInstrumentSpec CustomToneModel::toSpec() const
{
    MidiInstrumentSpec spec;
    for (int i = 0; i < 6; ++i) {
        spec.harmonics[i] = m_params.harmonics[i];
    }
    spec.attackSec = m_params.attack;
    spec.decayRate = m_params.decay;
    spec.sustain = m_params.sustain;
    spec.releaseSec = m_params.release;
    spec.vibratoRate = m_params.vibratoRate > 0.0 ? m_params.vibratoRate : 5.0;
    spec.vibratoDepth = m_params.vibratoDepth;
    spec.detuneRatio = m_params.detune;
    spec.unisonMix = m_params.unison;
    return spec;
}

void CustomToneModel::audition()
{
    NoteAuditioner::instance().auditionProceduralSpec(toSpec(), { 60, 64, 67 }, 105, 0.6);
}

bool CustomToneModel::saveAndApply(qint64 trackId)
{
    if (!trackeditInteraction() || trackId < 0) {
        return false;
    }
    const std::string name = m_name.trimmed().toStdString();
    const auto ret = trackeditInteraction()->createCustomTone(name, m_params, m_colorHex);
    if (!ret.ret.success()) {
        return false;
    }
    const bool applied = trackeditInteraction()->setTrackInstrument(trackId, ret.val);
    if (applied) {
        emit saved();
    }
    return applied;
}