/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <QQuickItem>
#include <QQuickPaintedItem>

#include "modularity/ioc.h"
#include "context/iglobalcontext.h"
#include "trackedit/iprojecthistory.h"
#include "global/async/asyncable.h"

#include "iwavepainter.h"
#include "au3/iminmaxrmspainter.h"
#include "wavescenegraph.h"
#include "../timeline/timelinecontext.h"
#include "types/projectscenetypes.h"

class WaveClipItem;
namespace au::projectscene {
class WaveView : public QQuickItem, public muse::async::Asyncable, public muse::Contextable
{
    Q_OBJECT
    Q_PROPERTY(TimelineContext * context READ timelineContext WRITE setTimelineContext NOTIFY timelineContextChanged FINAL)
    Q_PROPERTY(ClipKey clipKey READ clipKey WRITE setClipKey NOTIFY clipKeyChanged FINAL)
    Q_PROPERTY(QColor clipColor READ clipColor WRITE setClipColor NOTIFY clipColorChanged FINAL)
    Q_PROPERTY(QColor clipSelectedColor READ clipSelectedColor WRITE setClipSelectedColor NOTIFY clipSelectedColorChanged FINAL)
    Q_PROPERTY(bool clipSelected READ clipSelected WRITE setClipSelected NOTIFY clipSelectedChanged FINAL)
    Q_PROPERTY(QColor backgroundColor READ backgroundColor NOTIFY backgroundColorChanged FINAL)
    Q_PROPERTY(double channelHeightRatio READ channelHeightRatio WRITE setChannelHeightRatio NOTIFY channelHeightRatioChanged FINAL)

    Q_PROPERTY(double startTime READ startTime NOTIFY clipTimeChanged)
    Q_PROPERTY(double endTime READ endTime NOTIFY clipTimeChanged)
    Q_PROPERTY(double itemStartTime READ itemStartTime NOTIFY clipTimeChanged)
    Q_PROPERTY(double itemEndTime READ itemEndTime NOTIFY clipTimeChanged)
    Q_PROPERTY(ClipTime clipTime READ clipTime WRITE setClipTime NOTIFY clipTimeChanged FINAL)

    Q_PROPERTY(bool isNearSample READ isNearSample WRITE setIsNearSample NOTIFY isNearSampleChanged FINAL)
    Q_PROPERTY(bool isStemPlot READ isStemPlot WRITE setIsStemPlot NOTIFY isStemPlotChanged FINAL)
    Q_PROPERTY(int currentChannel READ currentChannel WRITE setCurrentChannel FINAL)
    Q_PROPERTY(bool isIsolationMode READ isIsolationMode WRITE setIsIsolationMode NOTIFY isIsolationModeChanged FINAL)
    Q_PROPERTY(bool multiSampleEdit READ multiSampleEdit WRITE setMultiSampleEdit NOTIFY multiSampleEditChanged FINAL)
    Q_PROPERTY(bool isBrush READ isBrush WRITE setIsBrush NOTIFY isBrushChanged FINAL)
    Q_PROPERTY(bool isLinear READ isLinear WRITE setIsLinear FINAL)
    Q_PROPERTY(double dbRange READ dbRange WRITE setDbRange FINAL)
    Q_PROPERTY(QVariant displayBounds READ displayBounds WRITE setDisplayBounds FINAL)
    //! Rounded clip corners are drawn here rather than masked by a layer: a
    //! layer renders every clip offscreen again whenever it changes
    Q_PROPERTY(qreal cornerRadius READ cornerRadius WRITE setCornerRadius NOTIFY cornerRadiusChanged FINAL)
    //! The bottom corners are always rounded; the top ones only when no header is above
    Q_PROPERTY(bool roundTopCorners READ roundTopCorners WRITE setRoundTopCorners NOTIFY roundTopCornersChanged FINAL)
    Q_PROPERTY(bool dragGhost READ dragGhost WRITE setDragGhost NOTIFY dragGhostChanged FINAL)
    //! Where the selection is drawn when it snaps to samples; otherwise not valid
    Q_PROPERTY(bool drawnSelectionValid READ drawnSelectionValid NOTIFY drawnSelectionChanged FINAL)
    Q_PROPERTY(double drawnSelectionStart READ drawnSelectionStart NOTIFY drawnSelectionChanged FINAL)
    Q_PROPERTY(double drawnSelectionEnd READ drawnSelectionEnd NOTIFY drawnSelectionChanged FINAL)

    muse::GlobalInject<IProjectSceneConfiguration> configuration;

    muse::ContextInject<au::context::IGlobalContext> globalContext{ this };
    muse::ContextInject<au::projectscene::IWavePainter> wavePainter{ this };
    muse::ContextInject<IMinMaxRMSPainter> minMaxRMSPainter{ this };
    muse::ContextInject<au::trackedit::IProjectHistory> projectHistory{ this };

public:
    WaveView(QQuickItem* parent = nullptr);
    ~WaveView() override;

    TimelineContext* timelineContext() const;
    void setTimelineContext(TimelineContext* newContext);
    ClipKey clipKey() const;
    void setClipKey(const ClipKey& newClipKey);
    QColor clipColor() const;
    void setClipColor(const QColor& newClipColor);
    QColor clipSelectedColor() const;
    void setClipSelectedColor(const QColor& newClipSelectedColor);
    bool clipSelected() const;
    void setClipSelected(bool newClipSelected);
    QColor backgroundColor() const;
    double startTime() const { return m_clipTime.startTime; }
    double endTime()   const { return m_clipTime.endTime; }
    double itemStartTime() const { return m_clipTime.itemStartTime; }
    double itemEndTime()   const { return m_clipTime.itemEndTime; }
    ClipTime clipTime() const;
    void setClipTime(const ClipTime& newClipTime);
    double channelHeightRatio() const;
    void setChannelHeightRatio(double channelHeightRatio);
    bool isNearSample() const;
    void setIsNearSample(bool isNearSample);
    bool isStemPlot() const;
    void setIsStemPlot(bool isStemPlot);
    int currentChannel() const;
    void setCurrentChannel(int currentChannel);
    bool isIsolationMode() const;
    void setIsIsolationMode(bool isIsolationMode);
    bool multiSampleEdit() const;
    void setMultiSampleEdit(bool multiSampleEdit);
    bool isBrush() const;
    void setIsBrush(bool isBrush);
    bool isLinear() const;
    void setIsLinear(bool isLinear);
    double dbRange() const;
    void setDbRange(double dbRange);
    QVariant displayBounds() const;
    void setDisplayBounds(const QVariant& displayBounds);
    qreal cornerRadius() const;
    void setCornerRadius(qreal cornerRadius);
    bool roundTopCorners() const;
    void setRoundTopCorners(bool roundTopCorners);
    bool dragGhost() const;
    void setDragGhost(bool dragGhost);
    bool drawnSelectionValid() const;
    double drawnSelectionStart() const;
    double drawnSelectionEnd() const;

    Q_INVOKABLE void setLastMousePos(const unsigned int x, const unsigned int y);
    Q_INVOKABLE void setLastClickPos(unsigned lastX, unsigned lastY, unsigned int x, const unsigned int y);
    Q_INVOKABLE void smoothLastClickPos(unsigned int x, const unsigned int y);
    Q_INVOKABLE void setIsolatedPoint(unsigned int x, unsigned int y);

    //! Called from QML instead of update() to repaint the waveform
    Q_INVOKABLE void scheduleRepaint();

    void paintFallback(QPainter* painter);

    static void applyColorfulStyle(IWavePainter::Params& params, const QColor& clipColor, const QColor& clipSelectedColor, bool selected);
    static void applyClassicStyle(IWavePainter::Params& params, bool selected);

    QSGNode* updatePaintNode(QSGNode* oldNode, UpdatePaintNodeData*) override;

signals:
    void timelineContextChanged();
    void clipKeyChanged();
    void clipColorChanged();
    void clipSelectedColorChanged();
    void clipTimeChanged();
    void clipSelectedChanged();
    void backgroundColorChanged();
    void channelHeightRatioChanged();
    void isNearSampleChanged();
    void isStemPlotChanged();
    void isIsolationModeChanged();
    void multiSampleEditChanged();
    void isBrushChanged();
    void cornerRadiusChanged();
    void roundTopCornersChanged();
    void dragGhostChanged();
    void drawnSelectionChanged();

private:

    bool releaseIfOffscreen();
    void prepareSceneGraphData();
    void storePreparedData();
    void setPlotType(IWavePainter::PlotType plotType);
    void paintRecordingPlaceholder(QPainter& painter, const IWavePainter::Params& params);
    void geometryChange(const QRectF& newGeometry, const QRectF& oldGeometry) override;
    void itemChange(ItemChange change, const ItemChangeData& value) override;
    void updatePolish() override;
    void componentComplete() override;
    void updateDrawnSelection();

    IWavePainter::Params getWavePainterParams() const;
    void pushProjectHistorySampleEdit();

    context::IPlaybackStatePtr playbackState() const;

    TimelineContext* m_context = nullptr;
    ClipKey m_clipKey;
    QColor m_clipColor;
    QColor m_clipSelectedColor;
    double m_clipLeft = 0;
    double m_channelHeightRatio = 0.5;
    bool m_clipSelected = false;
    ClipTime m_clipTime;
    bool m_isNearSample = false;
    bool m_isStemPlot = false;
    bool m_isIsolationMode = false;
    bool m_multiSampleEdit = false;
    bool m_isBrush = false;
    bool m_isLinear = false;
    double m_dbRange = -60.0;
    std::pair<float, float> m_displayBounds = { -1.0f, 1.0f };
    qreal m_cornerRadius = 0.0;
    bool m_roundTopCorners = false;
    bool m_dragGhost = false;
    bool m_drawnSelectionValid = false;
    double m_drawnSelectionStart = 0.0;
    double m_drawnSelectionEnd = 0.0;

    std::optional<int> m_currentChannel;
    std::optional<QPoint> m_lastClickedPoint;

    //! Fallback QPainter-based rendering child (used for ConnectingDots/Samples modes)
    class PaintedFallback;
    PaintedFallback* m_fallback = nullptr;

    WaveSceneGraph m_sceneGraph;
    bool m_retryPending = false;
    IWavePainter::PlotType m_plotType = IWavePainter::PlotType::MinMaxRMS;

    struct StyleKey {
        projectscene::ClipStyles::Style clipStyle = projectscene::ClipStyles::Style::COLORFUL;
        QRgb clipColor = 0;
        QRgb clipSelectedColor = 0;
        bool selected = false;

        bool operator==(const StyleKey&) const = default;
    };
    mutable std::optional<IWavePainter::Style> m_style;
    mutable StyleKey m_styleKey;
};
}
