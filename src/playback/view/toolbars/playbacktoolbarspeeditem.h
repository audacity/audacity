/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "modularity/ioc.h"
#include "playback/iplaybackconfiguration.h"
#include "rcommand/icommanddispatcher.h"
#include "record/irecordcontroller.h"

#include "uicomponents/qml/Muse/UiComponents/toolbaritem.h"

namespace au::playback {
class PlaybackToolBarSpeedItem : public muse::uicomponents::ToolBarItem
{
    Q_OBJECT

    Q_PROPERTY(int percent READ percent WRITE setPercent NOTIFY percentChanged FINAL)
    Q_PROPERTY(int minPercent READ minPercent CONSTANT FINAL)
    Q_PROPERTY(int maxPercent READ maxPercent CONSTANT FINAL)
    Q_PROPERTY(bool preservePitch READ preservePitch WRITE setPreservePitch NOTIFY preservePitchChanged FINAL)

    muse::GlobalInject<IPlaybackConfiguration> configuration;

    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher{ this };
    muse::ContextInject<record::IRecordController> recordController{ this };

public:
    explicit PlaybackToolBarSpeedItem(const muse::rcommand::CommandInfo& info, muse::uicomponents::ToolBarItemType::Type type,
                                      QObject* parent = nullptr);

    int percent() const;
    void setPercent(int percent);

    int minPercent() const;
    int maxPercent() const;

    bool preservePitch() const;
    void setPreservePitch(bool preserve);

    Q_INVOKABLE void stepUp();
    Q_INVOKABLE void stepDown();

signals:
    void percentChanged();
    void preservePitchChanged();

private:
    void updateState();
};
}
