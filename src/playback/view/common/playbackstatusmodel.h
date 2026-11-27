/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <QObject>

#include "async/asyncable.h"
#include "modularity/ioc.h"

#include "iplaybackconfiguration.h"
#include "iplaybackcontroller.h"
#include "record/irecordcontroller.h"

namespace au::playback {
class PlaybackStatusModel : public QObject, public muse::async::Asyncable, public muse::Contextable
{
    Q_OBJECT
    Q_PROPERTY(QString status READ status NOTIFY statusChanged FINAL)
    Q_PROPERTY(QString speed READ speed NOTIFY statusChanged FINAL)

    muse::GlobalInject<IPlaybackConfiguration> configuration;
    muse::ContextInject<IPlaybackController> playbackController{ this };
    muse::ContextInject<record::IRecordController> recordController{ this };

public:
    explicit PlaybackStatusModel(QObject* parent = nullptr);

    Q_INVOKABLE void init();

    QString status() const;
    //! The speed to show next to the status, empty if the status tells it or it is the normal one
    QString speed() const;

signals:
    void statusChanged();

private:
    int speedPercent() const;
};
}
