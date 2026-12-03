/*
 * Audacity: A Digital Audio Editor
 */
#include "algorithmsectionparameterlistmodel.h"

#include "abstractspectrogramsettingsmodel.h"
#include "./spectrogramviewutils.h"
#include "../spectrogramtypes.h"

#include "framework/global/translation.h"
#include "framework/global/log.h"

namespace au::spectrogram {
namespace {
const Table<SpectrogramBandwidthMode> bandwidthModeSelectionTable {
    { 0, SpectrogramBandwidthMode::Constant, muse::qtrc("spectrogram/preferences", "Constant") },
    { 1, SpectrogramBandwidthMode::ConstantQ, muse::qtrc("spectrogram/preferences", "Constant-Q") },
};

const Table<SpectrogramAlgorithm> algorithmTable {
    { 0, SpectrogramAlgorithm::Frequencies, muse::qtrc("spectrogram/preferences", "Frequencies") },
    { 1, SpectrogramAlgorithm::Reassignment, muse::qtrc("spectrogram/preferences", "Reassignment") },
    { 2, SpectrogramAlgorithm::Pitch, muse::qtrc("spectrogram/preferences", "Pitch") },
};

const Table<SpectrogramAlgorithm> algorithmTableQ {
    { 0, SpectrogramAlgorithm::Frequencies, muse::qtrc("spectrogram/preferences", "Frequencies") },
};

const Table<SpectrogramWindowType> windowTypeTable {
    { 0, SpectrogramWindowType::Rectangular, muse::qtrc("spectrogram/preferences", "Rectangular") },
    { 1, SpectrogramWindowType::Bartlett, muse::qtrc("spectrogram/preferences", "Bartlett") },
    { 2, SpectrogramWindowType::Hamming, muse::qtrc("spectrogram/preferences", "Hamming") },
    { 3, SpectrogramWindowType::Hann, muse::qtrc("spectrogram/preferences", "Hann") },
    { 4, SpectrogramWindowType::Blackman, muse::qtrc("spectrogram/preferences", "Blackman") },
    { 5, SpectrogramWindowType::BlackmanHarris, muse::qtrc("spectrogram/preferences", "Blackman-Harris") },
    { 6, SpectrogramWindowType::Welch, muse::qtrc("spectrogram/preferences", "Welch") },
    { 7, SpectrogramWindowType::Gaussian25, muse::qtrc("spectrogram/preferences", "Gaussian (a=0.25)") },
    { 8, SpectrogramWindowType::Gaussian35, muse::qtrc("spectrogram/preferences", "Gaussian (a=0.35)") },
    { 9, SpectrogramWindowType::Gaussian45, muse::qtrc("spectrogram/preferences", "Gaussian (a=0.45)") },
};

const Table<int> windowSizeTable {
    { 0, 8, muse::qtrc("spectrogram/preferences", "8 - most wideband") },
    { 1, 16, "16" },
    { 2, 32, "32" },
    { 3, 64, "64" },
    { 4, 128, "128" },
    { 5, 256, "256" },
    { 6, 512, "512" },
    { 7, 1024, "1024" },
    { 8, 2048, "2048" },
    { 9, 4096, "4096" },
    { 10, 8192, "8192" },
    { 11, 16384, "16384" },
    { 12, 32768, muse::qtrc("spectrogram/preferences", "32768 - most narrowband") },
};

const Table<int> zeroPaddingFactorTable {
    { 0, 1, "1" },
    { 1, 2, "2" },
    { 2, 4, "4" },
    { 3, 8, "8" },
    { 4, 16, "16" },
};

const Table<SpectrogramQfactor> bandwidthQTable {
    { 0, SpectrogramQfactor::Cpb_6, muse::qtrc("spectrogram/preferences", "1/6 octave") },
    { 1, SpectrogramQfactor::Cpb_12, muse::qtrc("spectrogram/preferences", "1/12 octave") },
    { 2, SpectrogramQfactor::Cpb_24, muse::qtrc("spectrogram/preferences", "1/24 octave") },
    { 3, SpectrogramQfactor::Cpb_48, muse::qtrc("spectrogram/preferences", "1/48 octave") },
};
} // namespace

AlgorithmSectionParameterListModel::AlgorithmSectionParameterListModel(QObject* parent)
    : AbstractSectionParametersListModel(parent) {}

void AlgorithmSectionParameterListModel::onSettingsModelSet(AbstractSpectrogramSettingsModel&)
{
    const QList<int> roles { ControlCurrentIndexRole, ControlCurrentValueRole };
    CONNECT_SETTING_CHANGED(algorithmChanged, Control::Algorithm_or_AlgorithmQ, roles);
    CONNECT_SETTING_CHANGED(windowSizeChanged, Control::WindowSize_or_BandwidthQ, roles);
    CONNECT_SETTING_CHANGED(qfactorChanged, Control::WindowSize_or_BandwidthQ, roles); // Overlaps with windowSizeChanged - but that is ok
    CONNECT_SETTING_CHANGED(windowTypeChanged, Control::WindowType, roles);
    CONNECT_SETTING_CHANGED(zeroPaddingFactorChanged, Control::ZeroPaddingFactor, roles);
    // Change of the bandwidth mode  changes the number and meaning of the rows, so the model must be reset completely (which in turn leads to calling dataChanged() as for above CONNECT_SETTING_CHANGED macro)
    QObject::connect(m_settingsModel, &AbstractSpectrogramSettingsModel::bandwidthModeChanged, this, [this]() {
        // Because there is only one single option; do this before the reset so that the
        // algorithmChanged handler does not emit dataChanged while the model is in reset state
        if (isConstantQ()) {
            m_settingsModel->setAlgorithm(0);
        }

        beginResetModel();
        endResetModel();
    });


    // In case our model has a signal for signalling a global change of settings, we will listen to that and request a complete model reset
    // A model reset is provoked by setting bandwidth selection (Constant/ConstantQ) since this will reset all GUI element
    QObject::connect(m_settingsModel, &AbstractSpectrogramSettingsModel::useGlobalSettingsChanged, this, [this]() {
        setData(createIndex(static_cast<int>(BandwidthSelection), 0) , m_settingsModel->bandwidthMode(), ControlCurrentIndexRole);
    });
}

QVariant AlgorithmSectionParameterListModel::data(const QModelIndex& index, int role) const
{
    if (!m_settingsModel) {
        return QVariant{};
    }

    const auto control = static_cast<Control>(index.row());
    switch (role) {
    case ControlLabelRole: return controlLabel(control);
    case ControlWidthRole: return controlWidth(control);
    case ControlPossibleValuesRole: return controlPossibleValues(control);
    case ControlCurrentIndexRole: return controlCurrentIndex(control);
    case ControlCurrentValueRole: return controlCurrentValue(control);
    default:
        assert(false);
        return QVariant{};
    }
}

QHash<int, QByteArray> AlgorithmSectionParameterListModel::roleNames() const
{
    return {
        { ControlLabelRole, "controlLabel" },
        { ControlWidthRole, "controlWidth" },
        { ControlPossibleValuesRole, "controlPossibleValues" },
        { ControlCurrentIndexRole, "controlCurrentIndex" },
        { ControlCurrentValueRole, "controlCurrentValue" }
    };
}

QString AlgorithmSectionParameterListModel::controlLabel(Control control) const
{
    switch (control) {
    case Algorithm_or_AlgorithmQ:
        return muse::qtrc("spectrogram/preferences", "Algorithm");
    case WindowSize_or_BandwidthQ:
        return isConstantQ() ? muse::qtrc("spectrogram/preferences", "Relative bandwidth")
                             : muse::qtrc("spectrogram/preferences", "Window size");
    case WindowType:
        return muse::qtrc("spectrogram/preferences", "Window type");
    case ZeroPaddingFactor:
        return muse::qtrc("spectrogram/preferences", "Zero padding factor");
    case BandwidthSelection:
        return muse::qtrc("spectrogram/preferences", "Bandwidth mode");
    default:
        assert(false);
        return QString{};
    }
}

int AlgorithmSectionParameterListModel::rowCount(const QModelIndex&) const
{
    return static_cast<int>(isConstantQ() ? Control::_countQ : Control::_count);
}

int AlgorithmSectionParameterListModel::controlWidth(Control control) const
{
    switch (control) {
    case Algorithm_or_AlgorithmQ: return controlWidthL();
    case WindowSize_or_BandwidthQ: return controlWidthL();
    case WindowType: return controlWidthL();
    case ZeroPaddingFactor: return controlWidthS();
    case BandwidthSelection: return controlWidthL();
    default:
        assert(false);
        return 0;
    }
}

namespace {
template<typename T>
QVariantList toQVariantList(const QList<T>& list)
{
    QVariantList variantList;
    variantList.reserve(list.size());
    for (const T& item : list) {
        variantList.push_back(QVariant::fromValue(item));
    }
    return variantList;
}
}

QVariantList AlgorithmSectionParameterListModel::controlPossibleValues(Control control) const
{
    switch (control) {
    case Algorithm_or_AlgorithmQ: return isConstantQ() ? toQVariantList(propertyNames(algorithmTableQ))
                                                       : toQVariantList(propertyNames(algorithmTable));
    case WindowSize_or_BandwidthQ: return isConstantQ() ? toQVariantList(propertyNames(bandwidthQTable))
                                                        : toQVariantList(propertyNames(windowSizeTable));
    case WindowType: return toQVariantList(propertyNames(windowTypeTable));
    case ZeroPaddingFactor: return toQVariantList(propertyNames(zeroPaddingFactorTable));
    case BandwidthSelection: return toQVariantList(propertyNames(bandwidthModeSelectionTable));
    default:
        assert(false);
        return {};
    }
}

int AlgorithmSectionParameterListModel::controlCurrentValue(Control control) const
{
    switch (control) {
    case Algorithm_or_AlgorithmQ: {
        return m_settingsModel->algorithm();
    }
    case WindowSize_or_BandwidthQ: {
        return isConstantQ() ? m_settingsModel->qfactor() : m_settingsModel->windowSize();
    }
    case WindowType: {
        return m_settingsModel->windowType();
    }
    case ZeroPaddingFactor: {
        return m_settingsModel->zeroPaddingFactor();
    }
    case BandwidthSelection: {
        return m_settingsModel->bandwidthMode();
    }
    default:
        assert(false);
        return {};
    }
}

int AlgorithmSectionParameterListModel::controlCurrentIndex(Control control) const
{
    switch (control) {
    case Algorithm_or_AlgorithmQ:
        return isConstantQ() ? propertyIndex(algorithmTableQ,
                                             static_cast<SpectrogramAlgorithm>(m_settingsModel->algorithm()))
                             : propertyIndex(algorithmTable,
                                             static_cast<SpectrogramAlgorithm>(m_settingsModel->algorithm()));
    case WindowSize_or_BandwidthQ:
        return isConstantQ() ? propertyIndex(bandwidthQTable,
                                             static_cast<SpectrogramQfactor>(m_settingsModel->qfactor()))
                             :  propertyIndex(windowSizeTable, m_settingsModel->windowSize());
    case WindowType:
        return propertyIndex(windowTypeTable, static_cast<SpectrogramWindowType>(m_settingsModel->windowType()));
    case ZeroPaddingFactor:
        return propertyIndex(zeroPaddingFactorTable, m_settingsModel->zeroPaddingFactor());
    case BandwidthSelection:
        return propertyIndex(bandwidthModeSelectionTable, static_cast<SpectrogramBandwidthMode>(m_settingsModel->bandwidthMode()));
    default:
        assert(false);
        return 0;
    }
}

bool AlgorithmSectionParameterListModel::setData(const QModelIndex& _index, const QVariant& value, int role)
{
    if (role != ControlCurrentIndexRole) {
        return false;
    }

    IF_ASSERT_FAILED(m_settingsModel) {
        return false;
    }

    const auto control = static_cast<Control>(_index.row());

    const auto currentIndex = value.toInt();

    switch (control) {
    case Algorithm_or_AlgorithmQ:
        if (isConstantQ()) {
            m_settingsModel->setAlgorithm(static_cast<int>(propertyValue(algorithmTableQ, currentIndex)));
        } else {
            m_settingsModel->setAlgorithm(static_cast<int>(propertyValue(algorithmTable, currentIndex)));
        }
        break;
    case WindowSize_or_BandwidthQ:
    {
        if (isConstantQ()) {
            m_settingsModel->setQfactor(static_cast<int>(propertyValue(bandwidthQTable, currentIndex)));
        } else {
            m_settingsModel->setWindowSize(propertyValue(windowSizeTable, currentIndex));
        }
        break;
    }
    case WindowType:
        m_settingsModel->setWindowType(static_cast<int>(propertyValue(windowTypeTable, currentIndex)));
        break;
    case ZeroPaddingFactor:
        m_settingsModel->setZeroPaddingFactor(static_cast<int>(propertyValue(zeroPaddingFactorTable, currentIndex)));
        break;
    case BandwidthSelection:
    {
        // Setting this involves a complete change of data model
        m_settingsModel->setBandwidthMode(static_cast<int>(propertyValue(bandwidthModeSelectionTable, currentIndex)));
        break;
    }
    default:
        assert(false);
        return false;
    }

    return true;
}

bool AlgorithmSectionParameterListModel::isConstantQ() const
{
    return m_settingsModel
           && m_settingsModel->bandwidthMode() == static_cast<int>(SpectrogramBandwidthMode::ConstantQ);
}

}
