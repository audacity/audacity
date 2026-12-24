/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <array>

#include <QVariantList>

#include "framework/global/iapplication.h"

#include "context/iglobalcontext.h"

#include "playback/iplayback.h"
#include "playback/itrackplaybackcontrol.h"
#include "record/irecord.h"

#include "trackitem.h"

namespace au::projectscene {
class WaveTrackItem : public TrackItem
{
    Q_OBJECT

    Q_PROPERTY(bool outputOnly READ outputOnly CONSTANT)
    Q_PROPERTY(int channelCount READ channelCount NOTIFY channelCountChanged)

    Q_PROPERTY(float leftChannelPressure READ leftChannelPressure NOTIFY leftChannelPressureChanged)
    Q_PROPERTY(float rightChannelPressure READ rightChannelPressure NOTIFY rightChannelPressureChanged)
    Q_PROPERTY(float leftChannelRMS READ leftChannelRMS NOTIFY leftChannelRMSChanged)
    Q_PROPERTY(float rightChannelRMS READ rightChannelRMS NOTIFY rightChannelRMSChanged)

    Q_PROPERTY(float volumeLevel READ volumeLevel NOTIFY volumeLevelChanged)
    Q_PROPERTY(int pan READ pan NOTIFY panChanged)
    Q_PROPERTY(bool solo READ solo WRITE setSolo NOTIFY soloChanged)
    Q_PROPERTY(bool muted READ muted WRITE setMuted NOTIFY mutedChanged)

    //! Where it goes, if the project has busses: the master or a bus
    Q_PROPERTY(bool hasOutputChoice READ hasOutputChoice NOTIFY outputChanged)
    Q_PROPERTY(QString outputTitle READ outputTitle NOTIFY outputChanged)

    muse::GlobalInject<muse::IApplication> application;

    muse::ContextInject<playback::ITrackPlaybackControl> trackPlaybackControl{ this };
    muse::ContextInject<playback::IPlayback> playback{ this };
    muse::ContextInject<record::IRecord> record{ this };
    muse::ContextInject<context::IGlobalContext> globalContext{ this };
    muse::ContextInject<trackedit::ITrackeditInteraction> trackeditInteraction{ this };

public:
    explicit WaveTrackItem(QObject* parent = nullptr);

    void init(const trackedit::Track& track) override;

    bool outputOnly() const;
    int channelCount() const;

    float leftChannelPressure() const;
    float rightChannelPressure() const;
    float leftChannelRMS() const;
    float rightChannelRMS() const;

    float volumeLevel() const;
    Q_INVOKABLE void setVolumeLevel(float volumeLevel, bool completed);

    int pan() const;
    Q_INVOKABLE void setPan(int pan, bool completed);

    bool solo() const;
    bool muted() const;

    bool hasOutputChoice() const;
    QString outputTitle() const;
    //! The master and the busses, those it can't go to disabled: they would feed back
    Q_INVOKABLE QVariantList outputMenu() const;
    //! @param id of the bus, or of the master, as `outputMenu` gives them
    Q_INVOKABLE void setOutput(const QString& id);

    void loadOutputParams(const audio::AudioOutputParams& newParams);

    const audio::AudioOutputParams& outputParams() const;

public slots:
    void setLeftChannelPressure(float leftChannelPressure);
    void setRightChannelPressure(float rightChannelPressure);
    void setLeftChannelRMS(float leftChannelRMS);
    void setRightChannelRMS(float rightChannelRMS);

    void setSolo(bool solo);
    void setMuted(bool mute);

signals:
    void channelCountChanged();

    void leftChannelPressureChanged(float leftChannelPressure);
    void rightChannelPressureChanged(float rightChannelPressure);
    void leftChannelRMSChanged(float leftChannelRMS);
    void rightChannelRMSChanged(float rightChannelRMS);

    void volumeLevelChanged(float volumeLevel);
    void panChanged(int pan);
    void soloChanged();
    void mutedChanged();
    void outputChanged();

    void outputParamsChanged(const audio::AudioOutputParams& params);

protected:
    void setAudioChannelVolumePressure(const trackedit::audioch_t chNum, const float newValue);
    void setAudioChannelRMS(const trackedit::audioch_t chNum, const float newValue);
    void resetAudioChannelsVolumePressure();
    void muteOrSoloChanged();

    bool isAudible() const override;

private:
    audio::AudioOutputParams m_outParams;

    float m_leftChannelPressure = playback::MIN_DISPLAYED_DBFS;
    float m_rightChannelPressure = playback::MIN_DISPLAYED_DBFS;
    float m_leftChannelRMS = playback::MIN_DISPLAYED_DBFS;
    float m_rightChannelRMS = playback::MIN_DISPLAYED_DBFS;

    bool m_outputOnly = false;

    struct ChannelLevels {
        float pressure = playback::MIN_DISPLAYED_DBFS;
        float rms = playback::MIN_DISPLAYED_DBFS;
    };
    using TrackLevels = std::array<ChannelLevels, 2>;

    //! Playback and input can both reach a track's meter: the louder one is shown
    void showSignal(TrackLevels& levels, const trackedit::audioch_t chNum, const audio::MeterSignal& meterSignal);

    TrackLevels m_playbackLevels;
    TrackLevels m_inputLevels;
};
}
