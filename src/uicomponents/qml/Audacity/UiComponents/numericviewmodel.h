/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <QAbstractListModel>
#include <QQuickItem>

#include "framework/global/types/translatablestring.h"
#include "framework/uicomponents/qml/Muse/UiComponents/menuitem.h"

#include "uicomponents/types/numerictypes.h"

#include "timecodeformatter.h"
#include "fieldsinteractioncontroller.h"

namespace au::uicomponents {
struct NumericViewFormat {
    NumericViewFormatType type = NumericViewFormatType::Undefined;
    muse::TranslatableString title;
    QString formatStr;

    bool isValid() const
    {
        return type != NumericViewFormatType::Undefined;
    }
};

class NumericViewModel : public QAbstractListModel
{
    Q_OBJECT

    Q_PROPERTY(double value READ value WRITE setValue NOTIFY valueChanged FINAL)
    Q_PROPERTY(QString valueString READ valueString NOTIFY valueStringChanged FINAL)
    Q_PROPERTY(QString unit READ unit NOTIFY valueStringChanged FINAL)
    Q_PROPERTY(QString unitAtZero READ unitAtZero NOTIFY currentFormatChanged FINAL)

    Q_PROPERTY(double sampleRate READ sampleRate WRITE setSampleRate FINAL)
    Q_PROPERTY(double tempo READ tempo WRITE setTempo FINAL)
    Q_PROPERTY(int upperTimeSignature READ upperTimeSignature WRITE setUpperTimeSignature FINAL)
    Q_PROPERTY(int lowerTimeSignature READ lowerTimeSignature WRITE setLowerTimeSignature FINAL)

    Q_PROPERTY(QVariantList availableFormats READ availableFormats_property NOTIFY availableFormatsChanged)
    Q_PROPERTY(int currentFormat READ currentFormat WRITE setCurrentFormat NOTIFY currentFormatChanged FINAL)
    Q_PROPERTY(QString currentFormatStr READ currentFormatStr WRITE setCurrentFormatStr NOTIFY currentFormatChanged FINAL)

    Q_PROPERTY(int currentEditedFieldIndex READ currentEditedFieldIndex
               WRITE setCurrentEditedFieldIndex NOTIFY currentEditedFieldIndexChanged FINAL)

    Q_PROPERTY(QQuickItem * visualItem READ visualItem WRITE setVisualItem)

public:
    explicit NumericViewModel(QObject* parent = nullptr, QList<NumericViewFormat> availableViewFormats = {});

    int rowCount(const QModelIndex& parent = QModelIndex()) const override;
    QVariant data(const QModelIndex& index, int role) const override;
    QHash<int, QByteArray> roleNames() const override;
    QString valueString() const;
    QString unit() const { return m_unit; }
    QString unitAtZero() const;

    double value() const;
    virtual void setValue(double value);

    double sampleRate() const;
    void setSampleRate(double sampleRate);

    double tempo() const;
    void setTempo(double tempo);

    int upperTimeSignature() const;
    void setUpperTimeSignature(int timeSignature);

    int lowerTimeSignature() const;
    void setLowerTimeSignature(int timeSignature);

    int currentFormat() const;
    void setCurrentFormat(int format);

    QString currentFormatStr() const;
    void setCurrentFormatStr(const QString& formatId);

    muse::uicomponents::MenuItemList availableFormats();
    QVariantList availableFormats_property();

    int currentEditedFieldIndex() const;
    void setCurrentEditedFieldIndex(int index);

    QQuickItem* visualItem() const;
    void setVisualItem(QQuickItem* item);

signals:
    void valueChanged();
    void valueStringChanged();
    void availableFormatsChanged();
    void currentFormatChanged();
    void currentEditedFieldIndexChanged();
    void visualItemChanged();
    void editingFinished();

protected:
    void initFormatter();
    void updateValueString(bool toNearest = true);
    const NumericViewFormat& currentViewFormat() const;

    double m_value = -1.0;
    QString m_valueString;
    QString m_unit;
    NumericViewFormatType m_currentFormat = NumericViewFormatType::Undefined;

    std::shared_ptr<TimecodeFormatter> m_formatter;
    const std::shared_ptr<FieldsInteractionController> m_fieldsInteractionController;

private:
    enum Roles {
        rSymbol = Qt::UserRole + 1,
        rIsEditable
    };

    virtual void reloadFormatter() = 0;

    void updateAvailableFormatsCheckedState();
    const QList<NumericViewFormat> m_availableViewFormats;
    const muse::uicomponents::MenuItemList m_availableFormatsCache;

    double m_sampleRate = 1.0;
    double m_tempo = 120;
    int m_upperTimeSignature = 4;
    int m_lowerTimeSignature = 4;
};
}
