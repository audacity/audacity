/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "abstractsectionparameterslistmodel.h"
#include "abstractspectrogramsettingsmodel.h"

namespace au::spectrogram {
class AlgorithmSectionParameterListModel : public AbstractSectionParametersListModel
{
public:
    explicit AlgorithmSectionParameterListModel(QObject* parent = nullptr);
    ~AlgorithmSectionParameterListModel() override = default;

private:
    enum Control {
        BandwidthSelection = 0,
        Algorithm_or_AlgorithmQ,
        WindowSize_or_BandwidthQ,
        WindowType,
        ZeroPaddingFactor,
        _count,         // Will be equal to number of Constant Bandwith elements
        BandwidthQ = 2, // Deliberate overlap with WindowSize. Here just a placeholder to allow for _countQ being correct
        _countQ         // Will be equal to number of ConstantQ Bandwidth elements
     };

    int rowCount(const QModelIndex&) const override;
    QVariant data(const QModelIndex& index, int role) const override;
    QHash<int, QByteArray> roleNames() const override;
    bool setData(const QModelIndex& index, const QVariant& value, int role) override;

    void onSettingsModelSet(AbstractSpectrogramSettingsModel& model) override;

    enum Roles {
        ControlLabelRole = Qt::UserRole + 1,
        ControlWidthRole,
        ControlPossibleValuesRole,
        ControlCurrentIndexRole,
        ControlCurrentValueRole,
    };

    QString controlLabel(Control) const;
    int controlWidth(Control) const;
    QVariantList controlPossibleValues(Control) const;
    int controlCurrentIndex(Control) const;
    int controlCurrentValue(Control) const;

    bool isConstantQ() const;
};
}
