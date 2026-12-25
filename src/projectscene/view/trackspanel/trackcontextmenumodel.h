/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include "uicomponents/qml/Muse/UiComponents/abstractmenumodel.h"

#include "audio/driver/iaudiodrivercontroller.h"
#include "context/iglobalcontext.h"
#include "iprojectsceneconfiguration.h"
#include "trackedit/iprojecthistory.h"
#include "trackedit/iselectioncontroller.h"
#include "trackedit/internal/itracknavigationcontroller.h"

namespace au::projectscene {
class TrackContextMenuModel : public muse::uicomponents::AbstractMenuModel
{
    Q_OBJECT

    muse::GlobalInject<projectscene::IProjectSceneConfiguration> projectSceneConfiguration;
    muse::GlobalInject<audio::IAudioDriverController> audioDriverController;

    muse::ContextInject<context::IGlobalContext> globalContext{ this };
    muse::ContextInject<trackedit::IProjectHistory> projectHistory{ this };
    muse::ContextInject<trackedit::ISelectionController> selectionController{ this };
    muse::ContextInject<trackedit::ITrackNavigationController> trackNavigationController{ this };

    Q_PROPERTY(trackedit::TrackId trackId READ trackId WRITE setTrackId NOTIFY trackIdChanged FINAL)

public:
    TrackContextMenuModel() = default;

    Q_INVOKABLE void load() override;

    trackedit::TrackId trackId() const;
    void setTrackId(const trackedit::TrackId& newTrackId);
    void handleMenuItem(const QString& itemId) override;

signals:
    void trackIdChanged();
    void trackRenameRequested();
    void openRequested();

private:
    void onCommandStateChanged(const muse::rcommand::Command& command, const muse::rcommand::CommandState& state) override;

    muse::uicomponents::MenuItem* makeRenameItem();

    muse::uicomponents::MenuItemList makeMonoTrackItems();
    muse::uicomponents::MenuItemList makeStereoTrackItems();
    muse::uicomponents::MenuItemList makeLabelTrackItems();
    muse::uicomponents::MenuItemList makeMidiTrackItems();

    muse::uicomponents::MenuItemList makeTrackColorItems();
    muse::uicomponents::MenuItemList makeTrackHeightItems();
    muse::uicomponents::MenuItemList makeTrackFormatItems();
    muse::uicomponents::MenuItemList makeTrackRateItems();
    muse::uicomponents::MenuItemList makeTrackMoveItems();
    muse::uicomponents::MenuItemList makeTrackVisualizationItems();
    muse::uicomponents::MenuItemList makeMeterMonitoringItems();

    void updateColorCheckedState();
    void updateTrackFormatState();
    void updateTrackRateState();
    void updateTrackMonoState();
    void updateTrackViewCheckedState();
    void updateTrackHalfWaveCheckedState();
    void updateTrackHeightState();
    void updateRecordingState();

    trackedit::TrackId m_trackId;
};
}
