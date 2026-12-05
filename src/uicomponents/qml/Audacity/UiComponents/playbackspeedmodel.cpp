/*
* Audacity: A Digital Audio Editor
*/
#include "playbackspeedmodel.h"

#include <algorithm>

#include "numericformatter.h"

using namespace au::uicomponents;

PlaybackSpeedModel::PlaybackSpeedModel(QObject* parent)
    : NumericViewModel(parent)
{
    reloadFormatter();

    setValue(100.0);
}

int PlaybackSpeedModel::minValue() const
{
    return m_minValue;
}

void PlaybackSpeedModel::setMinValue(int value)
{
    if (m_minValue == value) {
        return;
    }

    m_minValue = value;
    emit rangeChanged();

    setValue(m_value);
}

int PlaybackSpeedModel::maxValue() const
{
    return m_maxValue;
}

void PlaybackSpeedModel::setMaxValue(int value)
{
    if (m_maxValue == value) {
        return;
    }

    m_maxValue = value;
    emit rangeChanged();

    setValue(m_value);
}

void PlaybackSpeedModel::setValue(double value)
{
    const double max = std::max(m_minValue, m_maxValue);
    NumericViewModel::setValue(std::clamp(value, static_cast<double>(m_minValue), max));
}

void PlaybackSpeedModel::reloadFormatter()
{
    static const QString FORMAT = "1000%";

    m_formatter = std::make_shared<NumericFormatter>(FORMAT);

    initFormatter();

    m_fieldsInteractionController->setFormatter(m_formatter);
}
