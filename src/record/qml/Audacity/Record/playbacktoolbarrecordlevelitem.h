/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <QString>
#include <QtQml/qqmlregistration.h>

#include "framework/global/modularity/ioc.h"

#include "audio/driver/iaudiodrivercontroller.h"
#include "playback/iplaybackconfiguration.h"
#include "record/irecord.h"
#include "record/irecordconfiguration.h"
#include "record/irecordcontroller.h"
#include "record/irecordmetercontroller.h"

#include "uicomponents/qml/Muse/UiComponents/toolbaritem.h"

namespace au::record {
class PlaybackToolBarRecordLevelItem : public muse::uicomponents::ToolBarItem
{
    Q_OBJECT
    QML_ELEMENT;
    QML_UNCREATABLE("Must be created in C++ only");

    Q_PROPERTY(float level READ level WRITE setLevel NOTIFY levelChanged FINAL)

    Q_PROPERTY(float leftChannelPressure READ leftChannelPressure NOTIFY leftChannelPressureChanged)
    Q_PROPERTY(float leftChannelRMS READ leftChannelRMS NOTIFY leftChannelRMSChanged FINAL)
    Q_PROPERTY(float leftRecentPeak READ leftRecentPeak NOTIFY leftRecentPeakChanged FINAL)
    Q_PROPERTY(float leftMaxPeak READ leftMaxPeak NOTIFY leftMaxPeakChanged FINAL)

    Q_PROPERTY(float rightChannelPressure READ rightChannelPressure NOTIFY rightChannelPressureChanged)
    Q_PROPERTY(float rightChannelRMS READ rightChannelRMS NOTIFY rightChannelRMSChanged FINAL)
    Q_PROPERTY(float rightRecentPeak READ rightRecentPeak NOTIFY rightRecentPeakChanged FINAL)
    Q_PROPERTY(float rightMaxPeak READ rightMaxPeak NOTIFY rightMaxPeakChanged FINAL)

    Q_PROPERTY(int recordingChannelsCount READ recordingChannelsCount NOTIFY recordingChannelsCountChanged FINAL)

    Q_PROPERTY(
        bool isInputMonitoringOn READ isInputMonitoringOn WRITE setIsInputMonitoringOn NOTIFY isInputMonitoringOnChanged FINAL)
    Q_PROPERTY(bool isMicMeteringOn READ isMicMeteringOn WRITE setIsMicMeteringOn NOTIFY isMicMeteringOnChanged FINAL)

    Q_PROPERTY(playback::PlaybackMeterStyle::MeterStyle meterStyle READ meterStyle NOTIFY meterStyleChanged FINAL)

    muse::GlobalInject<playback::IPlaybackConfiguration> playbackConfiguration;
    muse::GlobalInject<record::IRecordConfiguration> recordConfiguration;
    muse::GlobalInject<record::IRecordMeterController> recordMeterController;
    muse::GlobalInject<audio::IAudioDriverController> audioDriverController;

    muse::ContextInject<record::IRecord> record{ this };
    muse::ContextInject<record::IRecordController> recordController{ this };

public:
    explicit PlaybackToolBarRecordLevelItem(const muse::rcommand::CommandInfo& info, muse::uicomponents::ToolBarItemType::Type type,
                                            QObject* parent = nullptr);

    float level() const;
    void setLevel(float newLevel);

    float leftChannelPressure() const;
    float leftChannelRMS() const;
    float leftRecentPeak() const;
    float leftMaxPeak() const;

    float rightChannelPressure() const;
    float rightChannelRMS() const;
    float rightRecentPeak() const;
    float rightMaxPeak() const;

    int recordingChannelsCount() const;

    bool isInputMonitoringOn() const;
    bool isMicMeteringOn() const;

    playback::PlaybackMeterStyle::MeterStyle meterStyle() const;

    Q_INVOKABLE void listenMainAudioInput(bool listen);

public slots:
    void setLeftChannelPressure(float leftChannelPressure);
    void setLeftRecentPeak(float newLeftRecentPeak);
    void setLeftMaxPeak(float newLeftMaxPeak);

    void setRightChannelPressure(float rightChannelPressure);
    void setRightRecentPeak(float newRightRecentPeak);
    void setRightMaxPeak(float newRightMaxPeak);

    void setIsInputMonitoringOn(bool enable);
    void setIsMicMeteringOn(bool enable);

signals:
    void levelChanged();

    void leftChannelPressureChanged(float leftChannelPressure);
    void leftChannelRMSChanged();
    void leftRecentPeakChanged();
    void leftMaxPeakChanged();

    void rightChannelPressureChanged(float rightChannelPressure);
    void rightChannelRMSChanged();
    void rightRecentPeakChanged();
    void rightMaxPeakChanged();

    void recordingChannelsCountChanged();

    void isInputMonitoringOnChanged();
    void isMicMeteringOnChanged();

    void meterStyleChanged();

private:
    void setAudioChannelVolumePressure(const audio::audioch_t chNum, const float newValue);
    void setAudioChannelRMS(const audio::audioch_t chNum, const float newValue);
    void resetAudioChannelsVolumePressure();

    int m_level = 0;

    float m_leftChannelPressure = 0.0;
    float m_leftChannelRMS = 0.0;
    float m_leftRecentPeak = 0.0;
    float m_leftMaxPeak = 0.0;

    float m_rightChannelPressure = 0.0;
    float m_rightChannelRMS = 0.0;
    float m_rightRecentPeak = 0.0;
    float m_rightMaxPeak = 0.0;
};
}
