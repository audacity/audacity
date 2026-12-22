/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <array>
#include <unordered_map>
#include <vector>

#include <QColor>
#include <QFont>
#include <QQuickItem>
#include <QString>
#include <QVariant>

#include "modularity/ioc.h"

#include "iprojectsceneconfiguration.h"
#include "au3/iminmaxrmspainter.h"
#include "iwavepainter.h"
#include "wavescenegraph.h"
#include "trackclipslistmodel.h"
#include "../timeline/timelinecontext.h"

namespace au::projectscene {
//! Draws the clips of a track that nobody interacts with: all of them as a few nodes of the scene graph,
//! so that what a frame costs does not grow with the number of clips
class TrackClipsView : public QQuickItem, public muse::Contextable
{
    Q_OBJECT
    Q_PROPERTY(au::projectscene::TrackClipsListModel * model READ model WRITE setModel NOTIFY modelChanged FINAL)
    Q_PROPERTY(au::projectscene::TimelineContext * context READ timelineContext WRITE setTimelineContext NOTIFY contextChanged FINAL)
    //! 0 when the track is collapsed
    Q_PROPERTY(double headerHeight MEMBER m_headerHeight NOTIFY paramsChanged FINAL)
    Q_PROPERTY(bool showChannelSplitter MEMBER m_showChannelSplitter NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double channelHeightRatio MEMBER m_channelHeightRatio NOTIFY paramsChanged FINAL)
    Q_PROPERTY(bool isLinear MEMBER m_isLinear NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double dbRange MEMBER m_dbRange NOTIFY paramsChanged FINAL)
    Q_PROPERTY(QVariant displayBounds READ displayBounds WRITE setDisplayBounds NOTIFY paramsChanged FINAL)
    Q_PROPERTY(bool isDataSelected MEMBER m_isDataSelected NOTIFY paramsChanged FINAL)
    Q_PROPERTY(QColor classicHeaderColor MEMBER m_classicHeaderColor NOTIFY paramsChanged FINAL)
    Q_PROPERTY(QColor titleColor MEMBER m_titleColor NOTIFY paramsChanged FINAL)
    Q_PROPERTY(QFont titleFont MEMBER m_titleFont NOTIFY paramsChanged FINAL)
    Q_PROPERTY(QFont menuIconFont MEMBER m_menuIconFont NOTIFY paramsChanged FINAL)
    Q_PROPERTY(QColor menuIconColor MEMBER m_menuIconColor NOTIFY paramsChanged FINAL)
    Q_PROPERTY(double defaultButtonSize MEMBER m_defaultButtonSize NOTIFY paramsChanged FINAL)
    Q_PROPERTY(bool audible MEMBER m_audible NOTIFY paramsChanged FINAL)
    Q_PROPERTY(bool moveActive MEMBER m_moveActive NOTIFY paramsChanged FINAL)

    muse::GlobalInject<IProjectSceneConfiguration> configuration;

    muse::ContextInject<IMinMaxRMSPainter> minMaxRMSPainter{ this };

public:
    explicit TrackClipsView(QQuickItem* parent = nullptr);

    TrackClipsListModel* model() const;
    void setModel(TrackClipsListModel* model);
    TimelineContext* timelineContext() const;
    void setTimelineContext(TimelineContext* context);
    QVariant displayBounds() const;
    void setDisplayBounds(const QVariant& displayBounds);

    //! Called when which clips show as a full ClipItem has changed
    Q_INVOKABLE void scheduleUpdate();

signals:
    void modelChanged();
    void contextChanged();
    void paramsChanged();

private:
    using Point = WaveSceneGraph::ColoredPoint;

    enum class TextKind {
        Title, BadgeText, BadgeIcon
    };

    struct Title {
        QString text;
        //! The centre of a badge icon
        double x = 0.0;
        double width = 0.0;
        TextKind kind = TextKind::Title;
    };

    //! What the node is built from, in the order it is drawn
    struct Layers {
        std::vector<Point> backgrounds;
        std::vector<Point> waveforms;
        std::vector<Point> rms;
        std::vector<Point> samples;
        std::vector<Point> lines;
        std::vector<Point> sampleHeads;
        std::vector<Title> titles;
        //! The x of each menu button
        std::vector<double> menuButtons;

        void clear()
        {
            backgrounds.clear();
            waveforms.clear();
            rms.clear();
            samples.clear();
            lines.clear();
            sampleHeads.clear();
            titles.clear();
            menuButtons.clear();
        }
    };

    struct ClipState {
        WaveSceneGraph graph;
        IWavePainter::Style style;
        QRgb styleColor = 0;
        QRgb styleSelectedColor = 0;
        bool styleSelected = false;
        ClipStyles::Style clipStyle = ClipStyles::Style::COLORFUL;
        bool styleValid = false;
        uint64_t pass = 0;
    };

    void componentComplete() override;
    void geometryChange(const QRectF& newGeometry, const QRectF& oldGeometry) override;
    void updatePolish() override;
    QSGNode* updatePaintNode(QSGNode* oldNode, UpdatePaintNodeData*) override;

    void addClip(const TrackClipItem& item, ClipState& state, Layers& layers);
    bool isMoving(const ViewTrackItem& item) const;
    void updateLayersNode(QSGNode* node, const Layers& layers, std::vector<Title>& shownTitles, bool titleStyleChanged,
                          bool menuIconStyleChanged);
    const IWavePainter::Style& style(const TrackClipItem& item, ClipState& state) const;

    TrackClipsListModel* m_model = nullptr;
    TimelineContext* m_context = nullptr;
    double m_headerHeight = 0.0;
    bool m_showChannelSplitter = false;
    double m_channelHeightRatio = 1.0;
    bool m_isLinear = false;
    double m_dbRange = -60.0;
    std::pair<float, float> m_displayBounds = { -1.0f, 1.0f };
    bool m_isDataSelected = false;
    QColor m_classicHeaderColor;
    QColor m_titleColor;
    QFont m_titleFont;
    QFont m_menuIconFont;
    QColor m_menuIconColor;
    double m_defaultButtonSize = 30.0;
    bool m_audible = true;
    bool m_moveActive = false;

    std::unordered_map<trackedit::ClipId, ClipState> m_clips;
    uint64_t m_pass = 0;
    //! Where the next line of a clip without a border may be, in this pass
    double m_nextNarrowBorderX = 0.0;
    //! The clips that stay, then the clips that move with the time selection, drawn above them
    std::array<Layers, 2> m_layers;
    //! What the node shows; only touched while the node is updated
    QFont m_shownTitleFont;
    QColor m_shownTitleColor;
    std::array<std::vector<Title>, 2> m_shownTitles;
    QFont m_shownMenuIconFont;
    QColor m_shownMenuIconColor;
};
}
