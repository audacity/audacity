/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <functional>
#include <memory>
#include <optional>
#include <set>

#include <QTimer>

#include "framework/global/modularity/ioc.h"

#include "ui/iuiconfiguration.h"
#include "ui/inavigationcontroller.h"
#include "workspace/iworkspacemanager.h"
#include "iprojectsceneconfiguration.h"
#include "context/iglobalcontext.h"
#include "record/irecordcontroller.h"
#include "trackedit/itracksviewrequestsservice.h"

#include "trackitemslistmodel.h"
#include "trackclipitem.h"
#include "trackedit/iclipfades.h"

namespace au::projectscene {
class TrackClipsListModel : public TrackItemsListModel
{
    Q_OBJECT

    Q_PROPERTY(bool isStereo READ isStereo NOTIFY isStereoChanged FINAL)
    Q_PROPERTY(ClipStyles::Style clipStyle READ clipStyle NOTIFY clipStyleChanged FINAL)
    Q_PROPERTY(
        bool asymmetricStereoHeightsPossible READ asymmetricStereoHeightsPossible NOTIFY asymmetricStereoHeightsPossibleChanged)
    Q_PROPERTY(bool isContrastFocusBorderEnabled READ isContrastFocusBorderEnabled NOTIFY isContrastFocusBorderEnabledChanged FINAL)
    //! While navigating with the keyboard, the clips in view need their full ClipItems to be reachable
    Q_PROPERTY(bool keyboardNavigation READ keyboardNavigation NOTIFY keyboardNavigationChanged FINAL)
    //! The keyboard navigation is in the clips of this track
    Q_PROPERTY(
        bool navigationPanelActive READ navigationPanelActive WRITE setNavigationPanelActive NOTIFY navigationPanelActiveChanged FINAL)

    muse::GlobalInject<projectscene::IProjectSceneConfiguration> projectSceneConfiguration;
    muse::GlobalInject<muse::ui::IUiConfiguration> uiConfiguration;

    muse::ContextInject<context::IGlobalContext> globalContext { this };
    muse::ContextInject<au::record::IRecordController> recordController { this };
    muse::ContextInject<muse::workspace::IWorkspaceManager> workspacesManager{ this };
    muse::ContextInject<trackedit::ITracksViewRequestsService> tracksViewRequestsService { this };
    muse::ContextInject<trackedit::IClipFades> clipFades { this };
    muse::ContextInject<muse::ui::INavigationController> navigationController { this };

    friend class TrackClipsFadeEditTests;
    friend class TrackClipsBoundaryEditTests;
    friend class TrackClipsNavigationEntryTests;
    friend class TrackClipsClipItemWantedTests;

public:
    explicit TrackClipsListModel(QObject* parent = nullptr);

    bool isStereo() const;
    ClipStyles::Style clipStyle() const;

    void endEditItem(const TrackItemKey& key) override;
    Q_INVOKABLE bool trimLeftClip(const ClipKey& key, bool completed, ClipBoundary::Action action = ClipBoundary::Action::Shrink);
    Q_INVOKABLE bool trimRightClip(const ClipKey& key, bool completed, ClipBoundary::Action action = ClipBoundary::Action::Shrink);
    Q_INVOKABLE bool stretchLeftClip(const ClipKey& key, bool completed, ClipBoundary::Action action = ClipBoundary::Action::Shrink);
    Q_INVOKABLE bool stretchRightClip(const ClipKey& key, bool completed, ClipBoundary::Action action = ClipBoundary::Action::Shrink);

    Q_INVOKABLE void selectClip(const ClipKey& key);
    Q_INVOKABLE void handleClipRelease(const ClipKey& key);
    Q_INVOKABLE void resetSelectedClips();
    Q_INVOKABLE bool changeClipTitle(const ClipKey& key, const QString& newTitle);
    Q_INVOKABLE void titleEditRequestHandled(const ClipKey& key);

    Q_INVOKABLE void startClipFadeEdit(const ClipKey& key, ClipSides::Side side);
    Q_INVOKABLE bool changeClipFade(const ClipKey& key, double duration, bool completed);
    Q_INVOKABLE void cancelClipFadeEdit();
    Q_INVOKABLE double findFadeGuideline(const ClipKey& key) const;
    Q_INVOKABLE bool changeClipFadeInType(const ClipKey& key, FadeTypes::Type type);
    Q_INVOKABLE bool changeClipFadeOutType(const ClipKey& key, FadeTypes::Type type);
    Q_INVOKABLE void openClipFadeInLengthEdit(const ClipKey& key);
    Q_INVOKABLE void openClipFadeOutLengthEdit(const ClipKey& key);
    Q_INVOKABLE bool removeClipFadeIn(const ClipKey& key);
    Q_INVOKABLE bool removeClipFadeOut(const ClipKey& key);

    Q_INVOKABLE void openClipPitchEdit(const ClipKey& key);
    Q_INVOKABLE void resetClipPitch(const ClipKey& key);

    Q_INVOKABLE void openClipSpeedEdit(const ClipKey& key);
    Q_INVOKABLE void resetClipSpeed(const ClipKey& key);

    bool asymmetricStereoHeightsPossible() const;
    bool isContrastFocusBorderEnabled() const;
    bool keyboardNavigation() const;
    bool navigationPanelActive() const;
    void setNavigationPanelActive(bool active);

    //! The clip under the mouse gets a full ClipItem; the others the mouse left lose theirs after a moment
    Q_INVOKABLE void requestDelegateAt(double x);
    // Process a clip header click when no ClipItem exists yet
    // This solves a problem when a user clicks on a clip header before m_hoverRestTimer elapsed
    Q_INVOKABLE QVariantMap pressHeaderWithoutClipItem(double x, bool isDataSelected);
    Q_INVOKABLE void releaseHoverDelegates();
    //! A full ClipItem in use, e.g. hovered or editing its title, is kept until released
    Q_INVOKABLE void holdDelegate(const ClipKey& key);
    Q_INVOKABLE void releaseDelegate(const ClipKey& key);

signals:
    void selectedClipIdxChanged();
    void isStereoChanged();
    void clipStyleChanged();
    void asymmetricStereoHeightsPossibleChanged();
    void isContrastFocusBorderEnabledChanged();
    void keyboardNavigationChanged();
    void navigationPanelActiveChanged();
    //! The clips, or where they are, have changed
    void clipsChanged();

    void requestClipTitleEdit(int index);

    void contentXChanged();

private:
    void openClipFadesEdit(const ClipKey& key, ClipSides::Side focusedFade);
    void onInit() override;
    void onReload() override;

    void update();
    void updatePendingTitleEdit();
    void onSelectionTimeChanged();
    void onMoveActiveChanged() override;
    void updateItemMetrics(ViewTrackItem* item) override;
    void onItemsMetricsUpdated() override;
    void updateNeighborDistances();
    void updateNavigationEntries();
    void updateReachableByKeyboard();
    ViewTrackItem* createDragGhost(const trackedit::TrackItemKey& key) override;
    trackedit::TrackItemKeyList getSelectedItemKeys() const override;
    trackedit::ClipKeyList clipsForInteraction(const ClipKey& key) const;
    trackedit::ClipKeyList clipsForFadeEdit(const ClipKey& key) const;
    std::optional<trackedit::IClipFades::DraggedFade> fadeDragOf(const ClipKey& key) const;

    TrackClipItem* clipItemByKey(const trackedit::ClipKey& k) const;
    std::optional<trackedit::Clip> currentClip(const trackedit::ClipKey& key) const;

    bool isKeyboardTriggered() const;

    bool removeClipFades(const ClipKey& key, trackedit::ClipSide side);
    //! Returns whether any clip changed
    bool changeClipsForFadeEdit(const ClipKey& key, const std::function<bool(const trackedit::ClipKey&, bool completed)>& change,
                                const std::function<bool(const trackedit::Clip&)>& needsChange = {});

    muse::async::NotifyList<au::trackedit::Clip> m_allClipList;
    ClipStyles::Style m_clipStyle = ClipStyles::Style::COLORFUL;
    bool m_isStereo = false;
    bool m_keyboardNavigation = false;
    bool m_navigationPanelActive = false;
    trackedit::ClipKeyList m_clipsMovingWithSelection;
    double m_selectionStartTime = 0.0;
    double m_selectionEndTime = 0.0;

    void startDelegateRelease(bool restart);
    void releaseUnusedDelegates();
    void requestDelegateForHoveredClip();
    std::set<trackedit::ClipId> m_heldDelegates;
    trackedit::ClipId m_hoveredClip = -1;
    QTimer m_delegateReleaseTimer;
    QTimer m_hoverRestTimer;
};
}
