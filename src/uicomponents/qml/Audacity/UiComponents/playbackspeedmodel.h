/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <QtQml/qqmlregistration.h>

#include "numericviewmodel.h"

namespace au::uicomponents {
//! The value is a percentage of the normal speed
class PlaybackSpeedModel : public NumericViewModel
{
    Q_OBJECT
    QML_ELEMENT

    Q_PROPERTY(int minValue READ minValue WRITE setMinValue NOTIFY rangeChanged FINAL)
    Q_PROPERTY(int maxValue READ maxValue WRITE setMaxValue NOTIFY rangeChanged FINAL)

public:
    explicit PlaybackSpeedModel(QObject* parent = nullptr);

    int minValue() const;
    void setMinValue(int value);

    int maxValue() const;
    void setMaxValue(int value);

    void setValue(double value) override;

signals:
    void rangeChanged();

private:
    void reloadFormatter() override;

    //! NOTE Until the range is set: what the digits can show
    int m_minValue = 0;
    int m_maxValue = 999;
};
}
