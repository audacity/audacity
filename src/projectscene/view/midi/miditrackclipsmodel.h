/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <QAbstractListModel>
#include <QVariantList>
#include <QVariantMap>

#include "uicomponents/qml/Muse/UiComponents/abstractmenumodel.h"
#include "clipmovesnap.h"
#include "modularity/ioc.h"
#include "async/asyncable.h"
#include "async/notifylist.h"
#include "context/iglobalcontext.h"
#include "trackedit/iselectioncontroller.h"
#include "trackedit/itrackeditinteraction.h"
#include "trackedit/internal/itracknavigationcontroller.h"

namespace au::projectscene {
//! List model of MIDI clips on a track lane. Uses dataChanged for in-place updates so delegates
//! (and their active mouse drags) are never destroyed mid-interaction.
class MidiTrackClipsModel : public QAbstractListModel, public muse::Contextable, public muse::async::Asyncable
{
    Q_OBJECT

    Q_PROPERTY(qint64 trackId READ trackId WRITE setTrackId NOTIFY trackIdChanged FINAL)

public:
    enum Roles {
        ClipIdRole = Qt::UserRole + 1,
        StartTimeRole,
        EndTimeRole,
        TitleRole,
        SelectedRole,
        NotesRole
    };

    explicit MidiTrackClipsModel(QObject* parent = nullptr);

    qint64 trackId() const { return m_trackId; }
    void setTrackId(qint64 trackId);

    int rowCount(const QModelIndex& parent = QModelIndex()) const override;
    QVariant data(const QModelIndex& index, int role) const override;
    QHash<int, QByteArray> roleNames() const override;

    Q_INVOKABLE void init();
    Q_INVOKABLE void selectClip(qint64 clipId, bool additive);
    Q_INVOKABLE void focusTrack();
    Q_INVOKABLE void resetMovePreview();
    Q_INVOKABLE QVariantMap previewMove(qint64 draggedClipId, qreal dxPixels, qreal pixelsPerSecond, bool snapToGrid);
    Q_INVOKABLE void commitMove(qint64 draggedClipId, qreal dtSeconds, qreal pixelsPerSecond);
    Q_INVOKABLE void createMidiRegionAt(qreal beginTime);
    Q_INVOKABLE void copySelected();
    Q_INVOKABLE void cutSelected();
    Q_INVOKABLE void deleteSelected();
    Q_INVOKABLE void pasteAtTime(qreal beginTime);

signals:
    void trackIdChanged();

private:
    void subscribe();
    void reload();
    trackedit::ClipKeyList selectedKeysForTrack() const;
    bool resolveMoveSet(qint64 draggedClipId, trackedit::ClipKeyList& keysOut, double& minStartOut, double& maxEndOut) const;

    muse::ContextInject<au::context::IGlobalContext> globalContext { this };
    muse::ContextInject<trackedit::ISelectionController> selectionController { this };
    muse::ContextInject<trackedit::ITrackeditInteraction> trackeditInteraction { this };
    muse::ContextInject<trackedit::ITrackNavigationController> trackNavigationController { this };

    bool m_initialized = false;
    bool m_hasSubscription = false;
    bool m_reloading = false;
    bool m_committingMove = false;
    qint64 m_trackId = -1;
    QList<qint64> m_ids;
    QVector<QVariantMap> m_maps;
    muse::async::NotifyList<trackedit::Clip> m_clipList;

    ClipMoveSnapper m_moveSnapper;
};

class MidiClipContextMenuModel : public muse::uicomponents::AbstractMenuModel
{
    Q_OBJECT

    Q_PROPERTY(QObject* clipsModel READ clipsModel WRITE setClipsModel NOTIFY clipsModelChanged FINAL)
    Q_PROPERTY(qreal contextTime READ contextTime WRITE setContextTime NOTIFY contextTimeChanged FINAL)

public:
    explicit MidiClipContextMenuModel(QObject* parent = nullptr);

    QObject* clipsModel() const { return m_clipsModel; }
    void setClipsModel(QObject* model);

    qreal contextTime() const { return m_contextTime; }
    void setContextTime(qreal t);

    Q_INVOKABLE void load() override;
    Q_INVOKABLE void handleMenuItem(const QString& itemId) override;

signals:
    void clipsModelChanged();
    void contextTimeChanged();

private:
    muse::uicomponents::MenuItem* actionItem(const QString& id, const muse::TranslatableString& title, bool enabled);

    QObject* m_clipsModel = nullptr;
    qreal m_contextTime = 0.0;
};
}