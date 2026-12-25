/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include "uicomponents/qml/Muse/UiComponents/abstractmenumodel.h"

namespace au::projectscene {
class InstrumentMenuModel : public muse::uicomponents::AbstractMenuModel
{
    Q_OBJECT

    Q_PROPERTY(QObject* trackItem READ trackItem WRITE setTrackItem NOTIFY trackItemChanged FINAL)

public:
    explicit InstrumentMenuModel(QObject* parent = nullptr);
    ~InstrumentMenuModel() override;

    QObject* trackItem() const { return m_trackItem; }
    void setTrackItem(QObject* item);

    Q_INVOKABLE void load() override;
    Q_INVOKABLE void handleMenuItem(const QString& itemId) override;

signals:
    void trackItemChanged();

private:
    muse::uicomponents::MenuItem* presetItem(const std::string& ref, const std::string& name, const std::string& colorHex, const std::string& currentRef);
    QObject* m_trackItem = nullptr;
};
}
