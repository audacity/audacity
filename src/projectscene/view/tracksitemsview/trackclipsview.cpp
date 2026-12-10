/*
* Audacity: A Digital Audio Editor
*/
#include "trackclipsview.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <limits>
#include <optional>

#include <QFontMetricsF>
#include <QQuickWindow>
#include <QSGGeometry>
#include <QSGGeometryNode>
#include <QSGOpacityNode>
#include <QSGTextNode>
#include <QSGTransformNode>
#include <QSGVertexColorMaterial>
#include <QTextLayout>

#include "global/types/color.h"
#include "ui/view/iconcodes.h"

#include "au3/wavepainterutils.h"
#include "trackclipitem.h"
#include "waveview.h"
#include "waveviewnotifier.h"

using namespace au::projectscene;

namespace {
using Point = WaveSceneGraph::ColoredPoint;

constexpr double TITLE_MARGIN = 4.0;
//! As the header of ClipItem
constexpr double TITLE_RIGHT_MARGIN = 8.0;
constexpr double BUTTONS_RIGHT_MARGIN = 4.0;
constexpr double MENU_BUTTON_SIZE = 16.0;
constexpr double MENU_BUTTON_MIN_FREE_WIDTH = 60.0;
constexpr double BUTTONS_SPACING = 2.0;
//! As ClipItemPropertyButton: the icon centre, the text between its margins, the icon size
constexpr double BADGE_ICON_CENTER = 8.0;
constexpr double BADGE_TEXT_LEFT = 14.0;
constexpr double BADGE_TEXT_RIGHT = 4.0;
constexpr int BADGE_ICON_PIXEL_SIZE = 12;
constexpr double BORDER_WIDTH = 1.0;
constexpr double MIN_BORDERED_CLIP_WIDTH = 5.0;
//! As ClipItem
constexpr double CORNER_RADIUS = 4.0;
constexpr int ARC_STEPS = 4;
constexpr double MERGED_DASH_LENGTH = 6.0;
constexpr int MERGED_DASH_DARKER = 135;
constexpr int NARROW_LINE_DARKER = 200;
//! As ClipItem: 10 %
constexpr int CHANNEL_SPLITTER_ALPHA = 25;
//! As ClipItem
constexpr float SELECTED_HEADER_COLOR_PART = 0.3f;
//! As ClipItem
constexpr double MUTED_OPACITY = 0.45;
//! As ClipItem while it moves with the time selection
constexpr double MOVING_OPACITY = 0.5;

struct Rgba {
    uint8_t r, g, b, a;
};

//! Vertex colors are premultiplied
//! As Qt Quick centres an item with anchors.alignWhenCentered: an odd size is taken a pixel larger
double alignedCenter(double size)
{
    return static_cast<int>(size) % 2 ? (size + 1.0) / 2.0 : size / 2.0;
}

//! As the pitch button of ClipItem: semitones, and cents where there are any
QString pitchText(int pitch)
{
    const int cents = std::abs(pitch % 100);
    const QString semitones = QString::number(pitch / 100);
    return cents > 0 ? semitones + "." + QString::number(cents).rightJustified(2, '0') : semitones;
}

Rgba toRgba(const QColor& color)
{
    const QRgb rgb = qPremultiply(color.rgba());
    return Rgba { static_cast<uint8_t>(qRed(rgb)), static_cast<uint8_t>(qGreen(rgb)), static_cast<uint8_t>(qBlue(rgb)),
                  static_cast<uint8_t>(qAlpha(rgb)) };
}

void appendRect(std::vector<Point>& out, double left, double top, double right, double bottom, Rgba c)
{
    if (right <= left || bottom <= top) {
        return;
    }

    const auto l = static_cast<float>(left);
    const auto t = static_cast<float>(top);
    const auto r = static_cast<float>(right);
    const auto b = static_cast<float>(bottom);
    out.push_back({ l, t, c.r, c.g, c.b, c.a });
    out.push_back({ r, t, c.r, c.g, c.b, c.a });
    out.push_back({ l, b, c.r, c.g, c.b, c.a });
    out.push_back({ l, b, c.r, c.g, c.b, c.a });
    out.push_back({ r, t, c.r, c.g, c.b, c.a });
    out.push_back({ r, b, c.r, c.g, c.b, c.a });
}

//! How far a rounded corner reaches in from the top or bottom edge, at the given distance from the side edge
double cornerInset(double distanceToSide, double radius)
{
    if (radius <= 0.0 || distanceToSide >= radius) {
        return 0.0;
    }
    const double d = radius - std::max(distanceToSide, 0.0);
    return radius - std::sqrt(std::max(radius * radius - d * d, 0.0));
}

//! What a clip with rounded corners covers
struct ClipShape {
    double left = 0.0;
    double width = 0.0;
    double height = 0.0;
    double radius = 0.0;

    double inset(double x) const
    {
        return std::max(cornerInset(x - left, radius), cornerInset(left + width - x, radius));
    }
};

//! The part of [x0, x1] x [top, bottom] that is inside the shape
void appendSpan(std::vector<Point>& out, const ClipShape& shape, double x0, double x1, double top, double bottom, Rgba c)
{
    x0 = std::max(x0, shape.left);
    x1 = std::min(x1, shape.left + shape.width);
    if (x1 <= x0 || bottom <= top) {
        return;
    }
    if (shape.radius <= 0.0) {
        appendRect(out, x0, top, x1, bottom, c);
        return;
    }

    std::array<double, 2 * ARC_STEPS + 2> xs {};
    size_t count = 0;
    xs[count++] = x0;
    for (int i = 1; i <= ARC_STEPS; ++i) {
        const double x = shape.left + shape.radius * i / ARC_STEPS;
        if (x > x0 && x < x1) {
            xs[count++] = x;
        }
    }
    for (int i = 0; i < ARC_STEPS; ++i) {
        const double x = shape.left + shape.width - shape.radius + shape.radius * i / ARC_STEPS;
        if (x > xs[count - 1] && x < x1) {
            xs[count++] = x;
        }
    }
    xs[count++] = x1;

    const auto point = [&c](double x, double y) {
        return Point { static_cast<float>(x), static_cast<float>(y), c.r, c.g, c.b, c.a };
    };
    for (size_t i = 0; i + 1 < count; ++i) {
        const double insetA = shape.inset(xs[i]);
        const double insetB = shape.inset(xs[i + 1]);
        const double topA = std::max(top, insetA);
        const double topB = std::max(top, insetB);
        const double bottomA = std::min(bottom, shape.height - insetA);
        const double bottomB = std::min(bottom, shape.height - insetB);
        if (bottomA <= topA && bottomB <= topB) {
            continue;
        }
        out.push_back(point(xs[i], topA));
        out.push_back(point(xs[i + 1], topB));
        out.push_back(point(xs[i], bottomA));
        out.push_back(point(xs[i], bottomA));
        out.push_back(point(xs[i + 1], topB));
        out.push_back(point(xs[i + 1], bottomB));
    }
}

//! A border inside the edge of the shape; as in a Rectangle of Qt Quick, each of its edges fades over a device pixel
void appendBorder(std::vector<Point>& out, const ClipShape& shape, Rgba c, double devicePixelRatio)
{
    struct Edge {
        double x, y, nx, ny;
    };

    // The outline, clockwise from the top left corner, with the direction that points out of the shape
    std::vector<Edge> outline;
    const double r = shape.radius;
    const double right = shape.left + shape.width;
    const auto corner = [&](double cx, double cy, double fromAngle) {
        const int steps = r > 0.0 ? ARC_STEPS : 0;
        for (int i = 0; i <= steps; ++i) {
            const double angle = fromAngle + (steps > 0 ? M_PI_2 * i / steps : M_PI_4);
            const double nx = std::cos(angle);
            const double ny = std::sin(angle);
            if (steps > 0) {
                outline.push_back({ cx + r * nx, cy + r * ny, nx, ny });
            } else {
                // A square corner: its point moves along the diagonal
                outline.push_back({ cx, cy, nx * M_SQRT2, ny * M_SQRT2 });
            }
        }
    };
    corner(shape.left + r, r, M_PI);                        // top left
    corner(right - r, r, -M_PI_2);                          // top right
    corner(right - r, shape.height - r, 0.0);               // bottom right
    corner(shape.left + r, shape.height - r, M_PI_2);       // bottom left

    // From outside to inside: clear, the border, the border, clear
    const double fade = 0.5 / devicePixelRatio;
    const std::array<double, 4> offsets { fade, -fade, -BORDER_WIDTH + fade, -BORDER_WIDTH - fade };
    const auto point = [&c, &offsets](const Edge& e, size_t band) {
        const bool clear = band == 0 || band == 3;
        return Point { static_cast<float>(e.x + e.nx * offsets[band]), static_cast<float>(e.y + e.ny * offsets[band]),
                       clear ? uint8_t(0) : c.r, clear ? uint8_t(0) : c.g, clear ? uint8_t(0) : c.b, clear ? uint8_t(0) : c.a };
    };
    for (size_t i = 0; i < outline.size(); ++i) {
        const Edge& a = outline[i];
        const Edge& b = outline[(i + 1) % outline.size()];
        for (size_t band = 0; band + 1 < offsets.size(); ++band) {
            out.push_back(point(a, band));
            out.push_back(point(b, band));
            out.push_back(point(a, band + 1));
            out.push_back(point(a, band + 1));
            out.push_back(point(b, band));
            out.push_back(point(b, band + 1));
        }
    }
}

struct Bounds {
    float left, top, right, bottom;
};

//! The part of a triangle of one color that is inside the bounds
void appendClipped(std::vector<Point>& out, const std::array<Point, 3>& triangle, const Bounds& bounds)
{
    // A triangle cut by four edges has seven corners at most
    std::array<Point, 8> polygon { triangle[0], triangle[1], triangle[2] };
    size_t count = 3;
    const auto cut = [&polygon, &count](float Point::* axis, float limit, bool keepBelow) {
        std::array<Point, 8> kept {};
        size_t keptCount = 0;
        for (size_t i = 0; i < count; ++i) {
            const Point& a = polygon[i];
            const Point& b = polygon[(i + 1) % count];
            const bool aInside = keepBelow ? a.*axis <= limit : a.*axis >= limit;
            const bool bInside = keepBelow ? b.*axis <= limit : b.*axis >= limit;
            if (aInside) {
                kept[keptCount++] = a;
            }
            if (aInside != bInside) {
                const float t = (limit - a.*axis) / (b.*axis - a.*axis);
                Point crossing = a;
                crossing.x = a.x + (b.x - a.x) * t;
                crossing.y = a.y + (b.y - a.y) * t;
                kept[keptCount++] = crossing;
            }
        }
        polygon = kept;
        count = keptCount;
    };
    cut(&Point::x, bounds.left, false);
    cut(&Point::x, bounds.right, true);
    cut(&Point::y, bounds.top, false);
    cut(&Point::y, bounds.bottom, true);

    for (size_t i = 1; i + 1 < count; ++i) {
        out.push_back(polygon[0]);
        out.push_back(polygon[i]);
        out.push_back(polygon[i + 1]);
    }
}

//! One column of a triangle strip. The strips of different clips and channels share one
//! node: the first column of a strip is joined to what is there by triangles of no area.
void appendStripColumn(std::vector<Point>& out, bool firstOfStrip, const Point& top, const Point& bottom)
{
    if (firstOfStrip && !out.empty()) {
        out.push_back(out.back());
        out.push_back(top);
    }
    out.push_back(top);
    out.push_back(bottom);
}

QSGGeometryNode* makeNode(QSGGeometry::DrawingMode mode)
{
    auto* node = new QSGGeometryNode();

    auto* geometry = new QSGGeometry(QSGGeometry::defaultAttributes_ColoredPoint2D(), 0);
    geometry->setDrawingMode(mode);
    node->setGeometry(geometry);
    node->setFlag(QSGNode::OwnsGeometry);

    node->setMaterial(new QSGVertexColorMaterial());
    node->setFlag(QSGNode::OwnsMaterial);

    return node;
}

void fillNode(QSGNode* node, const std::vector<Point>& points)
{
    auto* geometryNode = static_cast<QSGGeometryNode*>(node);
    QSGGeometry* geometry = geometryNode->geometry();
    geometry->allocate(static_cast<int>(points.size()));
    QSGGeometry::ColoredPoint2D* vertices = geometry->vertexDataAsColoredPoint2D();
    for (size_t i = 0; i < points.size(); ++i) {
        const Point& p = points[i];
        vertices[i].set(p.x, p.y, p.r, p.g, p.b, p.a);
    }
    geometryNode->markDirty(QSGNode::DirtyGeometry);
}

enum Layer {
    Backgrounds, Waveforms, Rms, Samples, Lines, SampleHeads, Titles, MenuIcons
};

//! Each layer of the clips under one opacity: as in ClipItem, each part of a clip fades on its own
QSGNode* makeLayersNode()
{
    auto* node = new QSGOpacityNode();
    for (int i = 0; i < Titles; ++i) {
        const bool strip = i == Waveforms || i == Rms;
        node->appendChildNode(makeNode(strip ? QSGGeometry::DrawTriangleStrip : QSGGeometry::DrawTriangles));
    }
    node->appendChildNode(new QSGNode());
    node->appendChildNode(new QSGNode());
    return node;
}
}

TrackClipsView::TrackClipsView(QQuickItem* parent)
    : QQuickItem(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
    setFlag(ItemHasContents, true);

    connect(this, &TrackClipsView::paramsChanged, this, &TrackClipsView::scheduleUpdate);
}

void TrackClipsView::componentComplete()
{
    QQuickItem::componentComplete();

    const WaveViewNotifier* notifier = WaveViewNotifier::forContext(iocContext());
    connect(notifier, &WaveViewNotifier::waveformSettingsChanged, this, &TrackClipsView::scheduleUpdate);
    connect(notifier, &WaveViewNotifier::clipStyleChanged, this, &TrackClipsView::scheduleUpdate);
}

TrackClipsListModel* TrackClipsView::model() const
{
    return m_model;
}

void TrackClipsView::setModel(TrackClipsListModel* model)
{
    if (m_model == model) {
        return;
    }

    if (m_model) {
        disconnect(m_model, nullptr, this, nullptr);
    }

    m_model = model;

    if (m_model) {
        connect(m_model, &TrackClipsListModel::clipsChanged, this, &TrackClipsView::scheduleUpdate);
    }

    emit modelChanged();
    scheduleUpdate();
}

TimelineContext* TrackClipsView::timelineContext() const
{
    return m_context;
}

void TrackClipsView::setTimelineContext(TimelineContext* context)
{
    if (m_context == context) {
        return;
    }

    m_context = context;
    emit contextChanged();
    scheduleUpdate();
}

QVariant TrackClipsView::displayBounds() const
{
    QMap<QString, float> bounds;
    bounds["min"] = m_displayBounds.first;
    bounds["max"] = m_displayBounds.second;
    return QVariant::fromValue(bounds);
}

void TrackClipsView::setDisplayBounds(const QVariant& displayBounds)
{
    const float min = displayBounds.toMap().value("min", -1.0f).toFloat();
    const float max = displayBounds.toMap().value("max", 1.0f).toFloat();
    if (m_displayBounds.first == min && m_displayBounds.second == max) {
        return;
    }

    m_displayBounds = { min, max };
    emit paramsChanged();
}

void TrackClipsView::scheduleUpdate()
{
    polish();
}

void TrackClipsView::geometryChange(const QRectF& newGeometry, const QRectF& oldGeometry)
{
    QQuickItem::geometryChange(newGeometry, oldGeometry);

    if (newGeometry.size() != oldGeometry.size()) {
        scheduleUpdate();
    }
}

const IWavePainter::Style& TrackClipsView::style(const TrackClipItem& item, ClipState& state) const
{
    const ClipStyles::Style clipStyle = configuration()->clipStyle();
    const QRgb color = item.color().rgba();
    const QRgb selectedColor = item.selectedColor().rgba();
    const bool selected = item.selected();
    if (!state.styleValid || state.styleColor != color || state.styleSelectedColor != selectedColor || state.styleSelected != selected
        || state.clipStyle != clipStyle) {
        IWavePainter::Params params;
        if (clipStyle == ClipStyles::Style::COLORFUL) {
            WaveView::applyColorfulStyle(params, item.color(), item.selectedColor(), selected);
        } else {
            WaveView::applyClassicStyle(params, selected);
        }
        state.style = params.style;
        state.styleColor = color;
        state.styleSelectedColor = selectedColor;
        state.styleSelected = selected;
        state.clipStyle = clipStyle;
        state.styleValid = true;
    }
    return state.style;
}

void TrackClipsView::addClip(const TrackClipItem& item, ClipState& state, Layers& layers)
{
    const double left = item.x();

    //! NOTE A clip too narrow for a border is a plain rectangle with a line at its left edge, and that line
    //! only where it leaves a pixel free after the line before. The clip is drawn a pixel wide at least,
    //! and two with the line, so that the line never hides all of it. It is not made wider than that:
    //! between such clips a wider one would paint over the gaps, and look like a clip with no audio.
    const bool bordered = item.width() >= MIN_BORDERED_CLIP_WIDTH;
    const bool narrowLine = !bordered && left >= m_nextNarrowBorderX;
    const double clipWidth = bordered ? item.width() : std::max(item.width(), narrowLine ? 2.0 * BORDER_WIDTH : BORDER_WIDTH);
    const double right = left + clipWidth;
    const double bottom = height();
    const double waveTop = std::min(m_headerHeight, bottom);
    const bool colorful = configuration()->clipStyle() == ClipStyles::Style::COLORFUL;
    const IWavePainter::Style& waveStyle = style(item, state);

    const ClipShape shape { left, clipWidth, bottom, bordered ? std::min({ CORNER_RADIUS, clipWidth / 2.0, bottom / 2.0 }) : 0.0 };

    QColor headerColor = colorful ? item.color() : m_classicHeaderColor;
    if (colorful && item.selected()) {
        headerColor = muse::blendQColors(QColor(Qt::white), headerColor, SELECTED_HEADER_COLOR_PART);
    }
    if (bordered) {
        appendSpan(layers.backgrounds, shape, left, right, 0.0, waveTop, toRgba(headerColor));
    } else {
        //! NOTE Clips without a border run into each other and look like one long clip.
        //! Dashes in their header, fixed to the timeline, tell that they are many.
        const double origin = m_context->timeToPosition(0.0);
        const Rgba colors[2] = { toRgba(headerColor), toRgba(headerColor.darker(MERGED_DASH_DARKER)) };
        double x = left;
        while (x < right) {
            const double phase = std::floor((x - origin) / MERGED_DASH_LENGTH);
            const double next = std::min(right, origin + (phase + 1.0) * MERGED_DASH_LENGTH);
            appendRect(layers.backgrounds, x, 0.0, next, waveTop, colors[static_cast<long long>(phase) & 1]);
            x = next > x ? next : right;
        }
    }
    appendSpan(layers.backgrounds, shape, left, right, waveTop, bottom, toRgba(waveStyle.normalBackground));

    const trackedit::ClipKey clipKey = item.key().key;
    const ClipTime time = item.time();

    double selectionLeft = item.selectionStart();
    double selectionRight = selectionLeft + std::min(item.selectionWidth(), clipWidth);
    if (!bordered) {
        //! NOTE A clip without a border is drawn wider than it is, and its waveform from edge to edge.
        //! So is its part of the time selection: it reaches each edge that the selection goes past.
        const bool inSelection = time.selectionStartTime < time.endTime && time.selectionEndTime > time.startTime;
        const double from = time.selectionStartTime <= time.startTime ? left : m_context->timeToSnappedPosition(time.selectionStartTime);
        const double to = time.selectionEndTime >= time.endTime ? right : m_context->timeToSnappedPosition(time.selectionEndTime);
        selectionLeft = inSelection ? std::clamp(from, left, right) - left : 0.0;
        selectionRight = inSelection ? std::clamp(to, left, right) - left : 0.0;
        appendSpan(layers.backgrounds, shape, left + selectionLeft, left + selectionRight, waveTop, bottom,
                   toRgba(waveStyle.selectedBackground));
    }

    const std::optional<IMinMaxRMSPainter::ClipData> clipData
        = bottom > waveTop ? minMaxRMSPainter()->clipData(clipKey) : std::nullopt;
    if (clipData) {
        WaveSceneGraph::Input input;
        input.params.geometry.height = bottom - waveTop;
        input.params.geometry.width = clipWidth;
        input.params.zoom = m_context->zoom();
        input.params.fromTime = time.itemStartTime - time.startTime;
        input.params.toTime = input.params.fromTime + (time.itemEndTime - time.itemStartTime);
        input.params.selectionStartTime = time.selectionStartTime;
        input.params.selectionEndTime = time.selectionEndTime;
        input.params.channelHeightRatio = m_channelHeightRatio;
        input.params.showRMS = configuration()->isRMSInWaveformVisible();
        input.params.showClipping = configuration()->isClippingInWaveformVisible();
        input.params.isLinear = m_isLinear;
        input.params.dbRange = m_dbRange;
        input.params.displayBounds = m_displayBounds;
        input.params.style = waveStyle;
        input.plotType = wavepainterutils::getPlotType(clipData->samplesPerSecond, input.params.zoom);
        input.clipData = *clipData;
        input.clipKey = clipKey;
        input.clipTime = time;
        input.metrics = wavepainterutils::getWaveMetrics(clipData->playStartTime, clipData->trimLeft, clipData->samplesPerSecond,
                                                         input.params, input.plotType == IWavePainter::PlotType::Stem);
        input.containerExactX = m_context->timeToPosition(time.itemStartTime);
        input.containerX = m_context->timeToSnappedPosition(time.itemStartTime);
        input.devicePixelRatio = m_context->devicePixelRatio();
        input.dragGhost = item.isDragGhost();
        input.cornerRadius = static_cast<float>(shape.radius);
        input.roundTopCorners = waveTop <= 0.0;

        state.graph.prepare(input, *minMaxRMSPainter());
    } else {
        state.graph.reset();
    }

    if (state.graph.active()) {
        const WaveSceneGraph::Frame& frame = state.graph.frame();
        const double offset = state.graph.contentOffset();
        const double scale = frame.scale;
        //! NOTE The columns of a window snapped out to whole cache tiles can lie outside the clip
        const auto toX = [left, clipWidth, offset, scale](float x) {
            return static_cast<float>(left + std::clamp(x * scale + offset, 0.0, clipWidth));
        };
        const auto toY = [waveTop, scale](float y) {
            return static_cast<float>(waveTop + y * scale);
        };

        if (bordered && frame.hasSelection) {
            appendSpan(layers.backgrounds, shape, toX(frame.selectionLeft), toX(frame.selectionRight), waveTop, bottom,
                       toRgba(frame.selectedBackgroundColor));
            if (const auto span = state.graph.selectionSpan(static_cast<float>(clipWidth))) {
                selectionLeft = span->first;
                selectionRight = span->second;
            }
        }

        const auto appendColumn = [&](const WaveSceneGraph::Vertex& v, float x, bool firstOfStrip) {
            appendStripColumn(layers.waveforms, firstOfStrip, { x, toY(v.maxY), v.r, v.g, v.b, v.a },
                              { x, toY(v.minY), v.r, v.g, v.b, v.a });
            if (frame.showRMS) {
                appendStripColumn(layers.rms, firstOfStrip, { x, toY(v.rmsMaxY), v.rmsR, v.rmsG, v.rmsB, v.rmsA },
                                  { x, toY(v.rmsMinY), v.rmsR, v.rmsG, v.rmsB, v.rmsA });
            }
        };

        //! NOTE A column is the pixel from its x on, at one height, as WaveSceneGraph::columnStrip draws it.
        //! The columns are not aligned with the clip, and a strip only fills the pixels whose centre it takes in:
        //! so the strip of a clip without a border goes from edge to edge of the clip.
        const size_t count = frame.vertices.size();
        const size_t split = frame.channelSplitIndex > 0 && frame.channelSplitIndex < count ? frame.channelSplitIndex : count;
        for (size_t i = 0; i < count; ++i) {
            const WaveSceneGraph::Vertex& v = frame.vertices[i];
            const bool firstOfStrip = i == 0 || i == split;
            const bool lastOfStrip = i + 1 == count || i + 1 == split;

            float columnLeft = toX(v.x);
            float columnRight = toX(v.x + 1.0f);
            if (!bordered) {
                if (firstOfStrip) {
                    columnLeft = static_cast<float>(left);
                }
                if (lastOfStrip) {
                    columnRight = static_cast<float>(right);
                }
            }

            appendColumn(v, columnLeft, firstOfStrip);
            appendColumn(v, columnRight, false);
        }

        //! NOTE A sample head is wider than its sample, and a line goes on to a sample outside the clip:
        //! as in WaveView, they end at the edge of the waveform
        const Bounds waveBounds { static_cast<float>(left), static_cast<float>(waveTop), static_cast<float>(right),
                                  static_cast<float>(bottom) };
        const auto appendSamples = [&](std::vector<Point>& out, const std::vector<Point>& triangles) {
            const auto place = [&](const Point& p) {
                return Point { static_cast<float>(left + p.x * scale + offset), toY(p.y), p.r, p.g, p.b, p.a };
            };
            for (size_t i = 0; i + 2 < triangles.size(); i += 3) {
                appendClipped(out, { place(triangles[i]), place(triangles[i + 1]), place(triangles[i + 2]) }, waveBounds);
            }
        };
        appendSamples(layers.samples, frame.sampleTriangles);
        appendSamples(layers.sampleHeads, frame.sampleHeadTriangles);

        const float halfLineWidth = 0.5f * frame.lineWidth;
        for (const float y : frame.zeroLineYs) {
            appendSpan(layers.lines, shape, left, right, toY(y - halfLineWidth), toY(y + halfLineWidth), toRgba(frame.zeroLineColor));
        }
    }

    if (m_isDataSelected && colorful && selectionRight > selectionLeft) {
        appendSpan(layers.backgrounds, shape, left + selectionLeft, left + selectionRight, 0.0, waveTop,
                   toRgba(m_model->timeSelectionColor(item.color())));
    }

    if (m_showChannelSplitter) {
        const double y = waveTop + std::round(m_channelHeightRatio * (bottom - waveTop)) - 1.0;
        appendRect(layers.lines, left, y, right, y + 1.0, Rgba { 0, 0, 0, CHANNEL_SPLITTER_ALPHA });
    }

    //! NOTE A clip this narrow would be all border: its waveform tells more
    if (bordered) {
        appendBorder(layers.lines, shape, toRgba(m_titleColor), m_context->devicePixelRatio());
    } else if (narrowLine) {
        appendRect(layers.lines, left, 0.0, left + BORDER_WIDTH, bottom, toRgba(headerColor.darker(NARROW_LINE_DARKER)));
        m_nextNarrowBorderX = left + 2.0 * BORDER_WIDTH;
    }

    // As the header of ClipItem, which is whole pixels wide: from the right, the menu, the speed and the pitch buttons
    const double headerWidth = std::floor(clipWidth);
    const double buttonsRight = left + headerWidth - BUTTONS_RIGHT_MARGIN;
    double buttonsLeft = buttonsRight;
    const auto placeButton = [&buttonsLeft, buttonsRight](double buttonWidth) {
        if (buttonsLeft < buttonsRight) {
            buttonsLeft -= BUTTONS_SPACING;
        }
        buttonsLeft -= buttonWidth;
        return buttonsLeft;
    };
    if (waveTop > 0.0 && headerWidth > MENU_BUTTON_MIN_FREE_WIDTH + m_defaultButtonSize) {
        layers.menuButtons.push_back(placeButton(MENU_BUTTON_SIZE));
    }
    if (waveTop > 0.0 && (item.isSpeedModified() || item.isPitchModified())) {
        const QFontMetricsF metrics(m_titleFont);
        const QString speed = item.isSpeedModified() ? QString::number(item.speedPercentage()) + "%" : QString();
        const QString pitch = item.isPitchModified() ? pitchText(item.pitch()) : QString();
        const auto badgeWidth = [&metrics](const QString& text) {
            return text.isEmpty() ? 0.0 : BADGE_TEXT_LEFT + std::ceil(metrics.horizontalAdvance(text)) + BADGE_TEXT_RIGHT;
        };
        const double speedWidth = badgeWidth(speed);
        const double pitchWidth = badgeWidth(pitch);
        const auto addBadge = [&](muse::ui::IconCode::Code icon, const QString& text, double width) {
            const double x = placeButton(width);
            layers.titles.push_back({ QString(muse::ui::iconCodeToChar(icon)), x + BADGE_ICON_CENTER, 0.0, TextKind::BadgeIcon });
            layers.titles.push_back({ text, x + BADGE_TEXT_LEFT, std::ceil(metrics.horizontalAdvance(text)), TextKind::BadgeText });
        };
        if (!speed.isEmpty() && headerWidth > MENU_BUTTON_MIN_FREE_WIDTH + speedWidth + m_defaultButtonSize) {
            addBadge(muse::ui::IconCode::Code::CLOCK, speed, speedWidth);
        }
        if (!pitch.isEmpty() && headerWidth > MENU_BUTTON_MIN_FREE_WIDTH + pitchWidth + speedWidth + m_defaultButtonSize) {
            addBadge(item.pitch() > 0 ? muse::ui::IconCode::Code::ARROW_UP : muse::ui::IconCode::Code::ARROW_DOWN, pitch, pitchWidth);
        }
    }

    const double titleX = left + item.leftVisibleMargin() + TITLE_MARGIN;
    const double titleWidth = buttonsLeft - TITLE_RIGHT_MARGIN - titleX;
    if (waveTop > 0.0 && titleWidth > 0.0) {
        layers.titles.push_back({ item.title(), titleX, titleWidth });
    }
}

//! As ClipItem: the move begins when the pointer has gone past the drag threshold, not on the press
bool TrackClipsView::isMoving(const ViewTrackItem& item) const
{
    return m_moveActive && item.movesWithSelection();
}

void TrackClipsView::updatePolish()
{
    for (Layers& layers : m_layers) {
        layers.clear();
    }

    ++m_pass;
    if (m_model && m_context && width() > 0.0 && height() > 0.0) {
        const auto add = [this](const ViewTrackItem* viewItem, Layers& layers) {
            const auto* item = static_cast<const TrackClipItem*>(viewItem);
            //! NOTE A clip too narrow for a border is always drawn here, so that it looks the same
            //! with a ClipItem as without: its ClipItem only takes the input
            const bool drawnByClipItem = item->fullViewShown() && item->width() >= MIN_BORDERED_CLIP_WIDTH;
            if (!item->inView() || item->dragged() || drawnByClipItem) {
                return;
            }

            ClipState& state = m_clips[item->key().key.itemId];
            state.pass = m_pass;
            addClip(*item, state, layers);
        };
        for (const bool moving : { false, true }) {
            m_nextNarrowBorderX = -std::numeric_limits<double>::infinity();
            for (const ViewTrackItem* item : m_model->items()) {
                if (isMoving(*item) == moving) {
                    add(item, m_layers[moving]);
                }
            }
        }
        //! NOTE A dragged clip is drawn where its ghost is
        for (const ViewTrackItem* ghost : m_model->dragGhostItems()) {
            add(ghost, m_layers[false]);
        }
    }

    std::erase_if(m_clips, [this](const auto& entry) { return entry.second.pass != m_pass; });

    update();
}

QSGNode* TrackClipsView::updatePaintNode(QSGNode* oldNode, UpdatePaintNodeData*)
{
    QSGNode* root = oldNode;
    if (!root) {
        root = new QSGNode();
        for (std::vector<Title>& shown : m_shownTitles) {
            root->appendChildNode(makeLayersNode());
            shown.clear();
        }
    }

    //! NOTE As ClipItem: a clip that moves is half transparent, in a muted track too
    static_cast<QSGOpacityNode*>(root->childAtIndex(0))->setOpacity(m_audible ? 1.0 : MUTED_OPACITY);
    static_cast<QSGOpacityNode*>(root->childAtIndex(1))->setOpacity(MOVING_OPACITY);

    const bool titleStyleChanged = m_shownTitleFont != m_titleFont || m_shownTitleColor != m_titleColor
                                   || m_shownMenuIconFont != m_menuIconFont;
    const bool menuIconStyleChanged = m_shownMenuIconFont != m_menuIconFont || m_shownMenuIconColor != m_menuIconColor;
    m_shownTitleFont = m_titleFont;
    m_shownTitleColor = m_titleColor;
    m_shownMenuIconFont = m_menuIconFont;
    m_shownMenuIconColor = m_menuIconColor;

    for (size_t i = 0; i < m_layers.size(); ++i) {
        updateLayersNode(root->childAtIndex(static_cast<int>(i)), m_layers[i], m_shownTitles[i], titleStyleChanged, menuIconStyleChanged);
    }
    return root;
}

void TrackClipsView::updateLayersNode(QSGNode* node, const Layers& layers, std::vector<Title>& shownTitles, bool titleStyleChanged,
                                      bool menuIconStyleChanged)
{
    fillNode(node->childAtIndex(Backgrounds), layers.backgrounds);
    fillNode(node->childAtIndex(Waveforms), layers.waveforms);
    fillNode(node->childAtIndex(Rms), layers.rms);
    fillNode(node->childAtIndex(Samples), layers.samples);
    fillNode(node->childAtIndex(Lines), layers.lines);
    fillNode(node->childAtIndex(SampleHeads), layers.sampleHeads);

    //! NOTE A title that only moved keeps its node: nodes added or removed make the renderer build its lists again
    QSGNode* titles = node->childAtIndex(Titles);
    if (titleStyleChanged) {
        while (QSGNode* last = titles->lastChild()) {
            titles->removeChildNode(last);
            delete last;
        }
        shownTitles.clear();
    }

    // Clip edges lie on device pixels, and so does the text of ClipItem
    const double devicePixelRatio = m_context ? m_context->devicePixelRatio() : 1.0;
    const auto toDevicePixels = [devicePixelRatio](double x) {
        return static_cast<float>(std::round(x * devicePixelRatio) / devicePixelRatio);
    };

    const QFontMetricsF metrics(m_titleFont);
    //! NOTE As the title label of ClipItem: a line is whole pixels high, and where the free height is odd the text is a pixel lower
    const double titleY = std::ceil((m_headerHeight - std::ceil(metrics.height())) / 2.0);
    //! NOTE The text of a button has no padding as the title has: where the free height is odd it is a pixel higher
    const double badgeTextY = std::floor((m_headerHeight - std::ceil(metrics.height())) / 2.0);
    QFont badgeIconFont = m_menuIconFont;
    badgeIconFont.setPixelSize(BADGE_ICON_PIXEL_SIZE);
    const QFontMetricsF badgeIconMetrics(badgeIconFont);
    const double badgeIconY = std::round((m_headerHeight - badgeIconMetrics.height()) / 2.0);
    for (size_t i = 0; i < layers.titles.size(); ++i) {
        const Title& title = layers.titles[i];
        const bool icon = title.kind == TextKind::BadgeIcon;
        const bool reuse = i < shownTitles.size() && shownTitles[i].text == title.text && shownTitles[i].width == title.width
                           && shownTitles[i].kind == title.kind;
        QSGTransformNode* place = nullptr;
        if (reuse) {
            place = static_cast<QSGTransformNode*>(titles->childAtIndex(static_cast<int>(i)));
        } else {
            place = new QSGTransformNode();
            QSGTextNode* text = window()->createTextNode();
            text->setColor(m_titleColor);
            QTextLayout layout(title.kind == TextKind::Title ? metrics.elidedText(title.text, Qt::ElideRight, title.width) : title.text,
                               icon ? badgeIconFont : m_titleFont);
            layout.beginLayout();
            layout.createLine();
            layout.endLayout();
            text->addTextLayout(QPointF(0.0, 0.0), &layout);
            place->appendChildNode(text);
            place->setFlag(QSGNode::OwnedByParent);
            text->setFlag(QSGNode::OwnedByParent);

            if (i < shownTitles.size()) {
                QSGNode* old = titles->childAtIndex(static_cast<int>(i));
                titles->insertChildNodeBefore(place, old);
                titles->removeChildNode(old);
                delete old;
            } else {
                titles->appendChildNode(place);
            }
        }

        const double x = icon ? std::round(title.x - badgeIconMetrics.horizontalAdvance(title.text) / 2.0) : title.x;
        const double y = icon ? badgeIconY : title.kind == TextKind::BadgeText ? badgeTextY : titleY;
        QMatrix4x4 matrix;
        matrix.translate(toDevicePixels(x), static_cast<float>(y));
        place->setMatrix(matrix);
    }

    while (titles->childCount() > static_cast<int>(layers.titles.size())) {
        QSGNode* last = titles->lastChild();
        titles->removeChildNode(last);
        delete last;
    }
    shownTitles = layers.titles;

    QSGNode* menuIcons = node->childAtIndex(MenuIcons);
    if (menuIconStyleChanged) {
        while (QSGNode* last = menuIcons->lastChild()) {
            menuIcons->removeChildNode(last);
            delete last;
        }
    }

    QTextLayout menuLayout(QString(muse::ui::iconCodeToChar(muse::ui::IconCode::Code::MENU_THREE_DOTS)), m_menuIconFont);
    menuLayout.beginLayout();
    const QTextLine menuLine = menuLayout.createLine();
    menuLayout.endLayout();
    // As MenuButton of ClipItem: the glyph centred in the button, the button centred in the header
    const double menuIconX = alignedCenter(MENU_BUTTON_SIZE)
                             - alignedCenter(std::min(std::ceil(menuLine.naturalTextWidth()), MENU_BUTTON_SIZE));
    const double menuIconY = alignedCenter(m_headerHeight) - alignedCenter(menuLine.height());
    for (size_t i = 0; i < layers.menuButtons.size(); ++i) {
        QSGTransformNode* place = nullptr;
        if (static_cast<int>(i) < menuIcons->childCount()) {
            place = static_cast<QSGTransformNode*>(menuIcons->childAtIndex(static_cast<int>(i)));
        } else {
            place = new QSGTransformNode();
            QSGTextNode* text = window()->createTextNode();
            text->setColor(m_menuIconColor);
            text->addTextLayout(QPointF(0.0, 0.0), &menuLayout);
            place->appendChildNode(text);
            place->setFlag(QSGNode::OwnedByParent);
            text->setFlag(QSGNode::OwnedByParent);
            menuIcons->appendChildNode(place);
        }

        QMatrix4x4 matrix;
        matrix.translate(toDevicePixels(layers.menuButtons[i] + menuIconX), static_cast<float>(menuIconY));
        place->setMatrix(matrix);
    }

    while (menuIcons->childCount() > static_cast<int>(layers.menuButtons.size())) {
        QSGNode* last = menuIcons->lastChild();
        menuIcons->removeChildNode(last);
        delete last;
    }
}
