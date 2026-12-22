#include "timelinecontext.h"

#include <QWheelEvent>
#include <cmath>

#include "global/types/number.h"

#include "playback/iaudiooutput.h"
#include "playback/playbackcommands.h"
#include "snaptimeformatter.h"
#include "timelineviewcontroller.h"
#include "../playcursor/playpositionactioncontroller.h"

#include "log.h"

static constexpr double ZOOM_MIN = 0.001;
static constexpr double ZOOM_MAX = 6000000.0;
static constexpr double MIN_SCROLLABLE_DURATION = 30.0;

// on wheel event factor
static constexpr int PIXELSSTEPSFACTOR = 5;

// horizontal auto-scroll setup
static constexpr double SCROLL_MARGIN_PX = 40.0;
static constexpr double SCROLL_MIN_SPEED = 0.00001;
static constexpr double SCROLL_MAX_SPEED = 0.025;

static constexpr int SNAP_TO_CLIP_TOLERANCE_PX = 4;

using namespace au::projectscene;

namespace {
// calculate auto-scroll speed based on where the mouse cursor is
// it's non linear range mapping:
// from (0px, SCROLL_MARGIN_PX) to (SCROLL_MIN_SPEED, SCROLL_MAX_SPEED)
double calculateScrollSpeed(double value, double inMin, double inMax, double outMin, double outMax)
{
    double sign = (muse::RealIsEqualOrMore(value, 0.0)) ? 1.0 : -1.0;
    double absValue = std::abs(value);
    double normalized = std::clamp((absValue - inMin) / (inMax - inMin), 0.0, 1.0);

    double scaled = std::pow(normalized, 4);
    double result = scaled * (outMax - outMin) + outMin;

    return sign * result;
}
}

TimelineContext::TimelineContext(QObject* parent)
    : QObject(parent), muse::Contextable(muse::iocCtxForQmlObject(this)),
    m_snapTimeFormatter(std::make_shared<SnapTimeFormatter>(this))
{
}

TimelineContext::~TimelineContext()
{
    if (m_playPositionController) {
        m_playPositionController->deinit();
    }

    if (m_viewController) {
        m_viewController->deinit();
    }
}

void TimelineContext::init(double frameWidth)
{
    m_scrollTimer.setInterval(16); // scroll at ~60 FPS
    connect(&m_scrollTimer, &QTimer::timeout, [this](){ autoScrollView(m_autoScrollStep); });

    m_frameStartAnimation.setDuration(ANIMATION_DURATION_MS);
    m_frameStartAnimation.setEasingCurve(QEasingCurve::OutCubic);
    connect(&m_frameStartAnimation, &QVariantAnimation::valueChanged, this, [this](const QVariant& value) {
        //! NOTE Bypass moveToFrameTime() so we don't cancel our own animation.
        setFrameStartTime(std::max(value.toDouble(), 0.0));
        updateFrameTime();
    });

    initToViewState(frameWidth);

    if (const auto vs = viewState()) {
        vs->rolledBack().onNotify(this, [this]() {
            initToViewState(m_frameWidth);
        });
    }

    selectionController()->clipsSelected().onReceive(this, [this](const trackedit::ClipKeyList&) {
        updateSingleItemSelected();
        updateSelectedItemTime();
    });

    selectionController()->labelsSelected().onReceive(this, [this](const trackedit::LabelKeyList&) {
        updateSingleItemSelected();
        updateSelectedItemTime();
    });

    m_selectionStartTime = selectionController()->dataSelectedStartTime();
    selectionController()->dataSelectedStartTimeChanged().onReceive(this, [this](trackedit::secs_t time) {
        setSelectionStartTime(time);
    });

    m_selectionEndTime = selectionController()->dataSelectedEndTime();
    selectionController()->dataSelectedEndTimeChanged().onReceive(this, [this](trackedit::secs_t time) {
        setSelectionEndTime(time);
    });

    globalContext()->currentTrackeditProjectChanged().onNotify(this, [this]() {
        onProjectChanged();
    });

    connect(this, &TimelineContext::horizontalScrollChanged, [this]() {
        m_previousHorizontalScrollPosition = startHorizontalScrollPosition();
    });

    connect(this, &TimelineContext::verticalScrollChanged, [this]() {
        m_previousVerticalScrollPosition = startVerticalScrollPosition();
    });

    connect(this, &TimelineContext::frameTimeChanged, [this]() {
        emit horizontalScrollChanged();
        emit selectionStartTimeChanged();
        emit selectionEndTimeChanged();
        emit selectionStartPositionChanged();
        emit selectionEndPositionChanged();
        emit lastPlaybackSeekPositionChanged();
        if (singleItemSelected()) {
            emit selectedItemStartPositionChanged();
            emit selectedItemEndPositionChanged();
        }
    });

    m_viewController = std::make_unique<TimelineViewController>(this, iocContext());
    m_viewController->init();

    m_playPositionController = std::make_unique<PlayPositionActionController>(this, iocContext());
    m_playPositionController->init();

    projectSceneActionsController()->timelineContextMenuRequested().onNotify(this, [this]() {
        emit contextMenuRequested();
    });

    configuration()->playbackOnRulerClickEnabledChanged().onNotify(this, [this]() {
        emit playbackOnRulerClickEnabledChanged();
    });

    configuration()->updateDisplayWhilePlayingEnabledChanged().onNotify(this, [this]() {
        emit updateDisplayWhilePlayingEnabledChanged();
    });

    configuration()->pinnedPlayHeadEnabledChanged().onNotify(this, [this]() {
        emit pinnedPlayHeadEnabledChanged();
    });

    playbackController()->lastPlaybackSeekTimeChanged().onNotify(this, [this]() {
        emit lastPlaybackSeekPositionChanged();
    });

    projectHistory()->historyChanged().onReceive(this, [this](auto) {
        emit horizontalScrollChanged();
    });

    onProjectChanged();
}

void TimelineContext::initToViewState(double frameWidth)
{
    auto vs = this->viewState();
    ZoomState zoomState;

    if (vs) {
        zoomState = vs->zoomState();
    }

    if (!muse::RealIsEqual(zoomState.zoom, 0.0)) {
        m_zoom = zoomState.zoom;
    } else {
        double initialTimeRange = trackEditProject() ? trackEditProject()->totalTime().to_double() * 2 : 0.0;
        if (muse::is_zero(initialTimeRange)) {
            m_zoom = configuration()->zoom(iocContext());
        } else {
            m_zoom = m_frameWidth / initialTimeRange;
        }
    }
    emit zoomChanged();

    m_frameWidth = frameWidth;
    m_frameStartTime = zoomState.frameStart;
    emit frameStartTimeChanged();
    m_frameEndTime = positionToTime(frameWidth);

    saveViewState();

    emit frameEndTimeChanged();
    emit frameTimeChanged();
    emit horizontalScrollChanged();
    emit verticalScrollChanged();
}

void TimelineContext::onWheel(double mouseX, const QPoint& pixelDelta, const QPoint& angleDelta)
{
    QPoint pixelsScrolled = pixelDelta;
    QPoint stepsScrolled = angleDelta;

    qreal dx = 0.0;
    qreal dy = 0.0;
    qreal stepsX = 0.0;
    qreal stepsY = 0.0;

// pixelDelta is unreliable on X11
#ifdef Q_OS_LINUX
    if (std::getenv("WAYLAND_DISPLAY") == NULL) {
        // Ignore pixelsScrolled unless Wayland is used
        pixelsScrolled.setX(0);
        pixelsScrolled.setY(0);
    }
#endif

    if (!pixelsScrolled.isNull()) {
        dx = pixelsScrolled.x();
        dy = pixelsScrolled.y();
        stepsX = dx / static_cast<qreal>(PIXELSSTEPSFACTOR);
        stepsY = dy / static_cast<qreal>(PIXELSSTEPSFACTOR);
    } else if (!stepsScrolled.isNull()) {
        dx = (stepsScrolled.x() * qMax(2.0, m_frameWidth / 10.0)) / QWheelEvent::DefaultDeltasPerStep;
        dy = (stepsScrolled.y() * qMax(2.0, m_frameHeight / 10.0)) / QWheelEvent::DefaultDeltasPerStep;
        stepsX = static_cast<qreal>(stepsScrolled.x()) / static_cast<qreal>(QWheelEvent::DefaultDeltasPerStep);
        stepsY = static_cast<qreal>(stepsScrolled.y()) / static_cast<qreal>(QWheelEvent::DefaultDeltasPerStep);
    }

    Qt::KeyboardModifiers modifiers = application()->keyboardModifiers();

    if (modifiers.testFlag(Qt::ControlModifier)) {
        double zoomSpeed = qPow(2.0, 1.0 / configuration()->mouseZoomPrecision());
        qreal absSteps = sqrt(stepsX * stepsX + stepsY * stepsY) * (stepsY > -stepsX ? 1 : -1);
        double newZoom = clampedZoom(zoom() * qPow(zoomSpeed, absSteps));

        setZoom(newZoom, mouseX);
    } else {
        qreal correction = 1.0 / zoom();

        if (modifiers.testFlag(Qt::ShiftModifier)) {
            qreal abs = sqrt(dx * dx + dy * dy) * (dy > -dx ? -1 : 1);
            shiftFrameTime(abs * correction);
            emit userHorizontalScrolled();
        } else {
            if (!qFuzzyIsNull(dx)) {
                shiftFrameTime(-dx * correction);
                emit userHorizontalScrolled();
            }
            if (!qFuzzyIsNull(dy)) {
                emit viewContentYChangeRequested(-dy);
            }
        }
    }
}

void TimelineContext::pinchToZoom(qreal scaleFactor, const QPointF& pos)
{
    double newZoom = clampedZoom(zoom() * scaleFactor);
    setZoom(newZoom, pos.x());
}

void TimelineContext::scrollHorizontal(qreal newPos)
{
    TRACEFUNC;

    qreal scrollStep = newPos - m_previousHorizontalScrollPosition;
    if (qFuzzyIsNull(scrollStep)) {
        return;
    }

    qreal correction = 1.0 / zoom();
    qreal dx = horizontalScrollableSize() * scrollStep;

    shiftFrameTime(dx * correction);
    emit userHorizontalScrolled();
}

void TimelineContext::scrollVertical(qreal newPos)
{
    TRACEFUNC;

    qreal scrollStep = newPos - m_previousVerticalScrollPosition;
    if (qFuzzyIsNull(scrollStep)) {
        return;
    }

    static constexpr qreal correction = 100.0;
    emit viewContentYChangeRequested(scrollStep * correction);
}

void TimelineContext::centerViewOnPlayhead(bool onlyIfPlayheadNotVisible)
{
    const trackedit::secs_t playheadSec = playbackState()->playbackPosition();

    if (muse::RealIsEqualOrMore(playheadSec, m_frameStartTime)
        && muse::RealIsEqualOrLess(playheadSec, m_frameEndTime)
        && onlyIfPlayheadNotVisible) {
        return;
    }

    centerOnTime(playheadSec);
}

void TimelineContext::centerOnTime(double secs)
{
    const double frameTime = m_frameEndTime - m_frameStartTime;
    const double newFrameStartTime = secs - frameTime * 0.5;

    if (muse::is_equal(newFrameStartTime, m_frameStartTime)) {
        return;
    }

    moveToFrameTime(newFrameStartTime);
}

void TimelineContext::insureVisible(double posSec)
{
    // paged scrolling
    const double newPosition = timeToContentPosition(posSec);
    const double frameStartPosition = timeToContentPosition(m_frameStartTime);
    const double frameEndPosition = timeToContentPosition(m_frameEndTime);

    if (muse::RealIsEqualOrMore(newPosition, frameStartPosition)
        && muse::RealIsEqualOrLess(newPosition, frameEndPosition)) {
        return;
    }

    const double frameTime = m_frameEndTime - m_frameStartTime;
    const double newFrameTime = m_frameStartTime + (posSec - m_frameEndTime) + (frameTime * 0.90);
    moveToFrameTime(newFrameTime);
}

void TimelineContext::animatedInsureVisible(double posSec)
{
    if (posSec >= m_frameStartTime && posSec <= m_frameEndTime) {
        return;
    }

    const double frameTime = m_frameEndTime - m_frameStartTime;

    if (posSec > m_frameEndTime) {
        // Scrolling right: place clip start at ~75% of view width
        animateToFrameTime(posSec - frameTime * 0.75);
    } else {
        // Scrolling left: place clip start at ~25% of view width
        animateToFrameTime(posSec - frameTime * 0.25);
    }
}

void TimelineContext::animatedCenterOnTime(double secs)
{
    const double frameTime = m_frameEndTime - m_frameStartTime;
    const double targetStartTime = secs - frameTime * 0.5;
    animateToFrameTime(targetStartTime);
}

bool TimelineContext::isAnimating() const
{
    return m_frameStartAnimation.state() == QAbstractAnimation::Running;
}

void TimelineContext::autoScrollView(double scrollStep)
{
    if (!muse::RealIsEqualOrMore(scrollStep, 0.0)) {
        scrollStep = 0.0;
    }

    trackedit::secs_t frameStartBeforeShift = frameStartTime();

    double frameTime = m_frameEndTime - m_frameStartTime;
    double scrollFactor = calculateScrollSpeed(m_autoScrollStep, 0, SCROLL_MARGIN_PX, SCROLL_MIN_SPEED, SCROLL_MAX_SPEED);
    double newFrameStartTime = m_frameStartTime + (frameTime * scrollFactor);

    if (m_autoScrollStep > 0) {
        const double maxFrameStartTime = maxFrameEndTime() - frameTime;
        if (muse::RealIsEqualOrMore(m_frameStartTime, maxFrameStartTime)) {
            stopAutoScroll();
            return;
        }
        newFrameStartTime = std::min(newFrameStartTime, maxFrameStartTime);
    } else if (muse::RealIsEqualOrLess(m_frameStartTime, 0.0)) {
        stopAutoScroll();
        return;
    }

    moveToFrameTime(newFrameStartTime);

    trackedit::secs_t frameStartAfterShift = frameStartTime();

    updateMousePositionTime(timeToPosition(m_mousePositionTime + (frameStartAfterShift - frameStartBeforeShift)));
    emit frameTimeChanged();
}

void TimelineContext::startAutoScroll(double posSec)
{
    if (playbackState()->isPlaying()
        || globalContext()->isRecording()) {
        return;
    }

    double newPosition = timeToContentPosition(posSec);
    double frameStartPosition = timeToContentPosition(m_frameStartTime);
    double frameEndPosition = timeToContentPosition(m_frameEndTime);

    if (muse::RealIsEqualOrMore(newPosition, frameStartPosition + SCROLL_MARGIN_PX)
        && muse::RealIsEqualOrLess(newPosition, frameEndPosition - SCROLL_MARGIN_PX)) {
        stopAutoScroll();
        return;
    }

    // update scroll step
    if (muse::RealIsEqualOrLess(newPosition, frameStartPosition + SCROLL_MARGIN_PX)) {
        if (muse::RealIsEqualOrLess(frameStartPosition, 0.0)) {
            stopAutoScroll();
            return;
        }

        // left view edge, m_autoScrollStep should be negative number
        m_autoScrollStep = newPosition - (frameStartPosition + SCROLL_MARGIN_PX);
    } else {
        if (muse::RealIsEqualOrMore(m_frameEndTime, maxFrameEndTime())) {
            stopAutoScroll();
            return;
        }

        // right view edge, m_autoScrollStep should be positive number
        m_autoScrollStep = newPosition - (frameEndPosition - SCROLL_MARGIN_PX);
    }

    if (!m_scrollTimer.isActive()) {
        m_scrollTimer.start();
    }
}

void TimelineContext::stopAutoScroll()
{
    if (m_scrollTimer.isActive()) {
        m_scrollTimer.stop();
    }
}

void TimelineContext::onResizeFrameWidth(double frameWidth)
{
    m_frameWidth = frameWidth;
    updateFrameTime();
}

void TimelineContext::onResizeFrameHeight(double frameHeight)
{
    m_frameHeight = frameHeight;
}

void TimelineContext::onResizeFrameContentHeight(double frameHeight)
{
    m_frameContentHeight = frameHeight;

    emit verticalScrollChanged();
}

void TimelineContext::moveToFrameTime(double startTime)
{
    stopAnimation();
    setFrameStartTime(std::max(startTime, 0.0));
    updateFrameTime();
}

void TimelineContext::animateToFrameTime(double targetStartTime)
{
    stopAnimation();
    m_frameStartAnimation.setStartValue(m_frameStartTime);
    m_frameStartAnimation.setEndValue(std::max(targetStartTime, 0.0));
    m_frameStartAnimation.start();
}

void TimelineContext::stopAnimation()
{
    if (m_frameStartAnimation.state() == QAbstractAnimation::Running) {
        m_frameStartAnimation.stop();
    }
}

void TimelineContext::shiftFrameTime(double shift)
{
    if (muse::is_zero(shift)) {
        return;
    }

    stopAnimation();

    double timeShift = shift;
    double endTimeShift = shift;

    double minStartTime = 0.0;
    double maxEndTime = maxFrameEndTime();

    // do not shift to negative time values
    if (m_frameStartTime + timeShift < minStartTime) {
        if (muse::is_equal(m_frameStartTime, minStartTime)) {
            return;
        }
        //! NOTE If we haven't reached the limit yet, then it shifts as much as possible
        else {
            timeShift = minStartTime - m_frameStartTime;
        }
    }

    if (m_frameEndTime + endTimeShift > maxEndTime) {
        if (muse::is_equal(m_frameEndTime, maxEndTime)) {
            return;
        }
        //! NOTE If we haven't reached the limit yet, then it shifts as much as possible
        else {
            timeShift = std::min(timeShift, maxEndTime - m_frameEndTime);
        }
    }

    setFrameStartTime(m_frameStartTime + timeShift);
    setFrameEndTime(m_frameEndTime + timeShift);

    emit frameTimeChanged();
}

double TimelineContext::maxFrameEndTime() const
{
    return std::max(m_frameEndTime, scrollableEndTime(m_frameEndTime - m_frameStartTime));
}

double TimelineContext::scrollableEndTime(double frameDuration) const
{
    const auto vs = viewState();
    const double previewEndTime = vs ? vs->movePreviewEndTime() : 0.0;
    const auto project = trackEditProject();
    const double projectEndTime = project ? project->totalTime().to_double() : 0.0;
    const double totalTime = std::max(projectEndTime, previewEndTime);

    return std::max(MIN_SCROLLABLE_DURATION, totalTime + frameDuration * 3 / 4);
}

double TimelineContext::zoomFocusEndTime() const
{
    const auto playback = playbackState();
    const double playbackPosition = playback ? playback->playbackPosition().to_double() : 0.0;
    const double selectionEndTime = m_selectionActive ? m_selectionEndTime.to_double() : 0.0;

    return std::max(playbackPosition, selectionEndTime);
}

au::trackedit::ITrackeditProjectPtr TimelineContext::trackEditProject() const
{
    project::IAudacityProjectPtr prj = globalContext()->currentProject();
    return prj ? prj->trackeditProject() : nullptr;
}

IProjectViewStatePtr TimelineContext::viewState() const
{
    project::IAudacityProjectPtr prj = globalContext()->currentProject();
    return prj ? prj->viewState() : nullptr;
}

void TimelineContext::onProjectChanged()
{
    auto project = globalContext()->currentTrackeditProject();
    if (!project) {
        return;
    }

    project->timeSignatureChanged().onReceive(this, [this](const trackedit::TimeSignature&) {
        updateTimeSignature();
    });

    updateTimeSignature();
}

void TimelineContext::zoomIn()
{
    double newZoom = zoom() * 2.0;
    double zoomPosition = findZoomFocusPosition();

    setZoom(newZoom, zoomPosition);

    double centerPosition = frameCenterPosition();
    double centerTime = positionToTime(centerPosition);

    //! update values after zooming
    zoomPosition = findZoomFocusPosition();
    double zoomTime = positionToTime(zoomPosition);

    //! position center to zoom position
    shiftFrameTime(zoomTime - centerTime);
}

void TimelineContext::zoomOut()
{
    double newZoom = clampedZoom(zoom() / 2.0);
    setZoom(newZoom, findZoomFocusPosition());
}

void TimelineContext::zoomDefault()
{
    double newZoom = getZoomOfPreset(ZoomPresets::ZoomDefault);
    setZoom(newZoom, findZoomFocusPosition());
}

qreal TimelineContext::frameCenterPosition() const
{
    return m_frameWidth / 2.0;
}

qreal TimelineContext::selectionCenterPosition() const
{
    double centerTime = m_selectionStartTime + (m_selectionEndTime - m_selectionStartTime) / 2.0;
    return timeToPosition(centerTime);
}

qreal TimelineContext::findZoomFocusPosition() const
{
    double result = 0.0;

    if (m_selectionActive) {
        // Active range selection: zoom at the center of the selection
        result = selectionCenterPosition();
    } else {
        // No range selection: zoom at the current playback position
        result = timeToPosition(playbackState()->playbackPosition());
    }

    return std::clamp(result, 0.0, m_frameWidth);
}

std::pair<double, double> TimelineContext::selectionRange() const
{
    if (m_selectionActive) {
        return { m_selectionStartTime, m_selectionEndTime };
    }

    auto itemStart = selectionController()->leftMostSelectedItemStartTime();
    auto itemEnd = selectionController()->rightMostSelectedItemEndTime();
    if (itemStart.has_value() && itemEnd.has_value() && itemEnd.value() > itemStart.value()) {
        return { static_cast<double>(itemStart.value()), static_cast<double>(itemEnd.value()) };
    }

    return { 0.0, 0.0 };
}

void TimelineContext::fitSelectionToWidth()
{
    auto [startTime, endTime] = selectionRange();
    if (endTime <= startTime) {
        return;
    }

    double newZoom = m_frameWidth / (endTime - startTime);
    setZoom(newZoom, 0.0);

    //! position view to start of selection
    shiftFrameTime(startTime - m_frameStartTime);
}

void TimelineContext::fitProjectToWidth()
{
    double totalTimeRange = trackEditProject()->totalTime();
    if (muse::is_zero(totalTimeRange)) {
        return;
    }

    double newZoom = m_frameWidth / totalTimeRange;
    setZoom(newZoom, 0.0);

    //! position view to begin
    shiftFrameTime(0.0 - m_frameStartTime);
}

double TimelineContext::getZoomOfPreset(ZoomPresets::Preset preset) const
{
    const double pixelsPerUnit = 5.0;

    double result = 1.0;

    switch (preset) {
    default:
    case ZoomPresets::ZoomDefault:
        result = configuration()->zoom(iocContext());
        break;
    // ZoomToFit and ZoomToSelection calculated zoom values are used only to determine
    // which preset to use. The actual zooming happens in separate functions
    case ZoomPresets::ZoomToFit: {
        double totalTime = trackEditProject() ? static_cast<double>(trackEditProject()->totalTime()) : 0.0;
        result = (totalTime > 0.0) ? m_frameWidth / totalTime : m_zoom;
        break;
    }
    case ZoomPresets::ZoomToSelection: {
        auto [selStart, selEnd] = selectionRange();
        result = (selEnd > selStart) ? m_frameWidth / (selEnd - selStart) : m_zoom;
        break;
    }
    case ZoomPresets::ZoomMinutes:
        result = pixelsPerUnit / 60.0;
        break;
    case ZoomPresets::ZoomSeconds:
        result = pixelsPerUnit;
        break;
    case ZoomPresets::Zoom5ths:
        result = pixelsPerUnit * 5.0;
        break;
    case ZoomPresets::Zoom10ths:
        result = pixelsPerUnit * 10.0;
        break;
    case ZoomPresets::Zoom20ths:
        result = pixelsPerUnit * 20.0;
        break;
    case ZoomPresets::Zoom50ths:
        result = pixelsPerUnit * 50.0;
        break;
    case ZoomPresets::Zoom100ths:
        result = pixelsPerUnit * 100.0;
        break;
    case ZoomPresets::Zoom500ths:
        result = pixelsPerUnit * 500.0;
        break;
    case ZoomPresets::ZoomMilliSeconds:
        result = pixelsPerUnit * 1000.0;
        break;
    case ZoomPresets::ZoomSamples:
        // hardcoding samplerate here, because there is no single true sample rate:
        // project, output and each track can have their own sample rates.
        // By using a fixed value we ensure that zooming always stable
        result = 44100.0;
        break;
    case ZoomPresets::Zoom4To1:
        result = 44100.0 * 4;
        break;
    case ZoomPresets::MaxZoom:
        result = ZOOM_MAX;
        break;
    }

    return result;
}

void TimelineContext::zoomToggle()
{
    ZoomPresets::Preset preset1 = configuration()->zoomPreset1();
    ZoomPresets::Preset preset2 = configuration()->zoomPreset2();

    double zoom1 = getZoomOfPreset(preset1);
    double zoom2 = getZoomOfPreset(preset2);
    double currentZ = m_zoom;

    // Choose the zoom that is most different to the current zoom
    double dist1 = std::fabs(std::log(zoom1) - std::log(currentZ));
    double dist2 = std::fabs(std::log(zoom2) - std::log(currentZ));
    bool chooseFirst = dist1 > dist2;
    double chosenZoom = chooseFirst ? zoom1 : zoom2;
    ZoomPresets::Preset chosenPreset = chooseFirst ? preset1 : preset2;

    if (chosenPreset == ZoomPresets::ZoomToFit) {
        fitProjectToWidth();
    } else if (chosenPreset == ZoomPresets::ZoomToSelection) {
        fitSelectionToWidth();
    } else {
        auto [selStart, selEnd] = selectionRange();
        double focusTime = (selEnd > selStart)
                           ? selStart + (selEnd - selStart) / 2.0
                           : static_cast<double>(playbackState()->playbackPosition());

        setZoom(chosenZoom, frameCenterPosition());

        double centerTime = positionToTime(frameCenterPosition());
        shiftFrameTime(focusTime - centerTime);
    }
}

void TimelineContext::updateViewOnProjectTempoChange(double ratio)
{
    m_zoom *= ratio;
    emit zoomChanged();

    setFrameStartTime(m_frameStartTime / ratio);
    setFrameEndTime(m_frameEndTime / ratio);

    commandDispatcher()->dispatch(playback::PLAYBACK_SEEK_COMMAND, {
        { playback::PLAYBACK_SEEK_TIME_PARAM, muse::Val(playbackState()->playbackPosition() / ratio) },
        { playback::PLAYBACK_SEEK_TRIGGER_PLAY_PARAM, muse::Val(false) },
    });
}

void TimelineContext::shiftFrameTimeOnStep(int direction)
{
    double step = 30.0 / m_zoom;
    double shift = step * direction;
    shiftFrameTime(shift);
}

void TimelineContext::updateFrameTime()
{
    setFrameEndTime(positionToTime(m_frameWidth));
    emit frameTimeChanged();
}

bool TimelineContext::hasSelection() const
{
    return !muse::RealIsEqualOrLess(m_selectionStartTime, 0.0) && !muse::RealIsEqualOrLess(m_selectionEndTime, 0.0);
}

double TimelineContext::timeToPosition(double time) const
{
    return m_zoom * (time - m_frameStartTime);
}

double TimelineContext::timeToSnappedPosition(double time) const
{
    const double scale = m_zoom * m_devicePixelRatio;
    return (std::round(time * scale) - std::round(m_frameStartTime * scale)) / m_devicePixelRatio;
}

double TimelineContext::devicePixelRatio() const
{
    return m_devicePixelRatio;
}

void TimelineContext::setDevicePixelRatio(double devicePixelRatio)
{
    if (devicePixelRatio <= 0.0 || muse::RealIsEqual(m_devicePixelRatio, devicePixelRatio)) {
        return;
    }
    m_devicePixelRatio = devicePixelRatio;
    emit devicePixelRatioChanged();
    emit frameTimeChanged();
}

double TimelineContext::positionToTime(double position, bool withSnap) const
{
    double result = m_frameStartTime + position / m_zoom;

    if (withSnap) {
        auto vs = this->viewState();
        if (!vs) {
            return result;
        }

        if (vs->isSnapEnabled()) {
            result = applySnapToTime(result);
        } else {
            result = applySnapToItem(result);
        }
    }

    return result;
}

double TimelineContext::singleStepToTime(double position, Direction direction, const Snap& snap) const
{
    double result = m_frameStartTime + position / m_zoom;
    auto viewState = this->viewState();

    if (viewState && snap.enabled) {
        auto project = globalContext()->currentTrackeditProject();
        if (!project) {
            return 0.0;
        }

        trackedit::TimeSignature timeSig = project->timeSignature();
        result = m_snapTimeFormatter->singleStep(result, viewState->snap().val, direction, timeSig);
    }

    return result;
}

double TimelineContext::applySnapToTime(double time) const
{
    auto viewState = this->viewState();
    if (!viewState || !viewState->isSnapEnabled()) {
        return time;
    }

    auto project = globalContext()->currentTrackeditProject();
    if (!project) {
        return time;
    }

    trackedit::TimeSignature timeSig = project->timeSignature();
    return m_snapTimeFormatter->snapTime(time, viewState->snap().val, timeSig);
}

double TimelineContext::applySnapToItem(double time) const
{
    auto viewState = this->viewState();
    if (!viewState || viewState->isSnapEnabled()) {
        return time;
    }

    auto project = globalContext()->currentTrackeditProject();
    if (!project) {
        return time;
    }

    muse::secs_t tolerance = SNAP_TO_CLIP_TOLERANCE_PX / zoom();
    std::set<muse::secs_t> itemsBoundaries = viewState->itemsBoundaries();

    return m_snapTimeFormatter->snapToItem(time, tolerance, itemsBoundaries);
}

double TimelineContext::applyDetectedSnap(double time) const
{
    auto vs = this->viewState();
    if (!vs) {
        return time;
    }

    if (vs->isSnapEnabled()) {
        return applySnapToTime(time);
    }

    return applySnapToItem(time);
}

double TimelineContext::findGuideline(double time) const
{
    auto vs = this->viewState();
    if (!vs) {
        return time;
    }

    const double LIMIT = 1. / playback()->audioOutput()->sampleRate(); // 1 sample at current project's sample rate

    if (vs->isSnapEnabled()) {
        if (muse::RealIsEqualOrLess(std::abs(time - applySnapToTime(time)), LIMIT)) {
            return time;
        }
    } else {
        // A clip can snap to a label whose boundary is not sample-aligned, but the snapped
        // clip edge is quantized to a sample, so the two land a fraction of a sample apart.
        // Match the nearest boundary within a sample (like the snap-enabled branch above)
        // and return the boundary itself so the guideline draws precisely on its edge.
        const std::set<muse::secs_t> boundaries = vs->itemsBoundaries();
        const auto upper = boundaries.lower_bound(time);
        if (upper != boundaries.end() && muse::RealIsEqualOrLess(std::abs(*upper - time), LIMIT)) {
            return *upper;
        }
        if (upper != boundaries.begin()) {
            const auto lower = std::prev(upper);
            if (muse::RealIsEqualOrLess(std::abs(*lower - time), LIMIT)) {
                return *lower;
            }
        }
    }

    return INVALID_GUIDELINE_TIME;
}

bool TimelineContext::isGuidelineValid(double guidelineTime) const
{
    return !muse::RealIsEqual(guidelineTime, INVALID_GUIDELINE_TIME);
}

void TimelineContext::updateMousePositionTime(double mouseX)
{
    m_mousePositionTime = positionToTime(mouseX);
}

double TimelineContext::mousePositionTime() const
{
    return m_mousePositionTime;
}

double TimelineContext::zoom() const
{
    return m_zoom;
}

double TimelineContext::clampedZoom(double zoom) const
{
    // we limit zoom to the total time range *2, but at least 4 minutes
    double newZoom = std::max(ZOOM_MIN, std::min(ZOOM_MAX, zoom));
    auto project = trackEditProject();
    double totalTimeRange = std::max(project ? project->totalTime().to_double() * 2.0 : 0.0, 4 * 60.0);
    double newTimeRange = m_frameWidth / newZoom;

    if (muse::RealIsEqualOrMore(newTimeRange, totalTimeRange)) {
        newZoom = m_frameWidth / totalTimeRange;
    }

    return newZoom;
}

void TimelineContext::setZoom(double zoom, double mouseX)
{
    double newZoom = std::max(ZOOM_MIN, std::min(ZOOM_MAX, zoom));

    if (muse::RealIsEqual(m_zoom, newZoom)) {
        return;
    }

    double timeRange = m_frameEndTime - m_frameStartTime;
    double mouseTime = m_frameStartTime + (mouseX / m_frameWidth) * timeRange;

    double newTimeRange = m_frameWidth / newZoom;

    m_zoom = newZoom;
    emit zoomChanged();

    const double maxEndTime = std::max(scrollableEndTime(newTimeRange), zoomFocusEndTime());
    const double maxStartTime = std::max(maxEndTime - newTimeRange, 0.0);
    const double newStartTime = std::clamp(mouseTime - (mouseX / m_frameWidth) * newTimeRange, 0.0, maxStartTime);
    setFrameStartTime(newStartTime);

    setFrameEndTime(newStartTime + newTimeRange);

    emit verticalScrollChanged();
    emit frameTimeChanged();

    saveViewState();
}

int TimelineContext::BPM() const
{
    return m_BPM;
}

void TimelineContext::setBPM(int BPM)
{
    if (m_BPM != BPM) {
        m_BPM = BPM;
        emit BPMChanged();
    }
}

int TimelineContext::timeSigUpper() const
{
    return m_timeSigUpper;
}

void TimelineContext::setTimeSigUpper(int timeSigUpper)
{
    if (m_timeSigUpper != timeSigUpper) {
        m_timeSigUpper = timeSigUpper;
        emit timeSigUpperChanged();
    }
}

int TimelineContext::timeSigLower() const
{
    return m_timeSigLower;
}

void TimelineContext::setTimeSigLower(int timeSigLower)
{
    if (m_timeSigLower != timeSigLower) {
        m_timeSigLower = timeSigLower;
        emit timeSigLowerChanged();
    }
}

double TimelineContext::frameStartTime() const
{
    return m_frameStartTime;
}

void TimelineContext::setFrameStartTime(double newFrameStartTime)
{
    if (qFuzzyCompare(m_frameStartTime, newFrameStartTime)) {
        return;
    }
    m_frameStartTime = newFrameStartTime;

    emit frameStartTimeChanged();

    saveViewState();
}

double TimelineContext::frameEndTime() const
{
    return m_frameEndTime;
}

void TimelineContext::setFrameEndTime(double newFrameEndTime)
{
    if (qFuzzyCompare(m_frameEndTime, newFrameEndTime)) {
        return;
    }
    m_frameEndTime = newFrameEndTime;

    emit frameEndTimeChanged();
}

double TimelineContext::selectionStartTime() const
{
    return m_selectionStartTime.raw();
}

void TimelineContext::setSelectionStartTime(double time)
{
    if (m_selectionStartTime != time) {
        m_selectionStartTime = time;
        emit selectionStartTimeChanged();
        emit selectionStartPositionChanged();
        updateSelectionActive();
    }
}

double TimelineContext::selectionEndTime() const
{
    return m_selectionEndTime.raw();
}

double TimelineContext::selectionStartPosition() const
{
    return timeToPosition(m_selectionStartTime);
}

double TimelineContext::selectionEndPosition() const
{
    return timeToPosition(m_selectionEndTime);
}

void TimelineContext::setSelectionEndTime(double time)
{
    if (m_selectionEndTime != time) {
        m_selectionEndTime = time;
        emit selectionEndTimeChanged();
        emit selectionEndPositionChanged();
        updateSelectionActive();
    }
}

bool TimelineContext::selectionActive() const
{
    return m_selectionActive;
}

double TimelineContext::selectedItemStartTime() const
{
    return m_selectedItemStartTime.raw();
}

double TimelineContext::selectedItemEndTime() const
{
    return m_selectedItemEndTime.raw();
}

double TimelineContext::selectedItemStartPosition() const
{
    return timeToPosition(m_selectedItemStartTime);
}

double TimelineContext::selectedItemEndPosition() const
{
    return timeToPosition(m_selectedItemEndTime);
}

bool TimelineContext::singleItemSelected() const
{
    return m_singleItemSelected;
}

void TimelineContext::updateSelectionActive()
{
    bool isActive = m_selectionStartTime >= 0.0
                    && m_selectionEndTime > 0.0
                    && m_selectionEndTime > m_selectionStartTime;

    if (m_selectionActive == isActive) {
        return;
    }
    m_selectionActive = isActive;
    emit selectionActiveChanged();
}

void TimelineContext::setItemStartTime(double time)
{
    if (m_selectedItemStartTime != time) {
        m_selectedItemStartTime = time;
        emit selectedItemStartTimeChanged();
        emit selectedItemStartPositionChanged();
    }
}

void TimelineContext::setItemEndTime(double time)
{
    if (m_selectedItemEndTime != time) {
        m_selectedItemEndTime = time;
        emit selectedItemEndTimeChanged();
        emit selectedItemEndPositionChanged();
    }
}

void TimelineContext::updateSingleItemSelected()
{
    bool selected = (selectionController()->selectedClips().size() == 1)
                    || (selectionController()->selectedLabels().size() == 1);

    if (m_singleItemSelected == selected) {
        return;
    }
    m_singleItemSelected = selected;
    emit singleItemSelectedChanged();
}

void TimelineContext::updateSelectedItemTime()
{
    auto itemStart = selectionController()->leftMostSelectedItemStartTime();
    auto itemEnd = selectionController()->rightMostSelectedItemEndTime();
    if (itemStart.has_value() && itemEnd.has_value()) {
        setItemStartTime(itemStart.value());
        setItemEndTime(itemEnd.value());
    }
}

void TimelineContext::updateTimeSignature()
{
    auto project = globalContext()->currentTrackeditProject();
    if (!project) {
        return;
    }

    trackedit::TimeSignature timeSignature = project->timeSignature();

    m_timeSigUpper = timeSignature.upper;
    emit timeSigUpperChanged();

    m_timeSigLower = timeSignature.lower;
    emit timeSigLowerChanged();

    if (m_BPM != timeSignature.tempo) {
        double ratio = timeSignature.tempo / m_BPM;
        m_BPM = timeSignature.tempo;
        updateViewOnProjectTempoChange(ratio);

        emit BPMChanged();
    }

    updateFrameTime();
}

qreal TimelineContext::horizontalScrollableSize() const
{
    if (!trackEditProject()) {
        return 0.0;
    }

    return timeToContentPosition(maxFrameEndTime());
}

qreal TimelineContext::verticalScrollableSize() const
{
    return m_frameContentHeight;
}

double TimelineContext::timeToContentPosition(double time) const
{
    return std::floor(0.5 + m_zoom * time);
}

void TimelineContext::saveViewState() const
{
    auto vs = this->viewState();
    if (!vs) {
        return;
    }
    ZoomState state = {
        m_zoom, m_frameStartTime, vs->tracksVerticalOffset().val
    };

    vs->setZoomState(state);
}

qreal TimelineContext::startHorizontalScrollPosition() const
{
    qreal scrollableWidth = horizontalScrollableSize();
    if (qFuzzyIsNull(scrollableWidth)) {
        return 0;
    }

    double left = timeToContentPosition(m_frameStartTime);

    return left / scrollableWidth;
}

qreal TimelineContext::horizontalScrollbarSize() const
{
    qreal scrollableWidth = horizontalScrollableSize();
    if (qFuzzyIsNull(scrollableWidth)) {
        return 0;
    }

    double viewportWidth = timeToPosition(m_frameEndTime);

    return viewportWidth / scrollableWidth;
}

qreal TimelineContext::startVerticalScrollPosition() const
{
    qreal scrollableWidth = verticalScrollableSize();
    if (qFuzzyIsNull(scrollableWidth)) {
        return 0;
    }

    return m_startVerticalScrollPosition / scrollableWidth;
}

qreal TimelineContext::verticalScrollbarSize() const
{
    qreal scrollableWidth = verticalScrollableSize();
    if (qFuzzyIsNull(scrollableWidth)) {
        return 0;
    }

    return m_frameHeight / scrollableWidth;
}

void TimelineContext::setStartVerticalScrollPosition(qreal position)
{
    if (qFuzzyCompare(m_startVerticalScrollPosition, position)) {
        return;
    }

    m_startVerticalScrollPosition = position;
    emit verticalScrollChanged();
}

au::context::IPlaybackStatePtr TimelineContext::playbackState() const
{
    return globalContext()->playbackState();
}

bool TimelineContext::playbackOnRulerClickEnabled() const
{
    return configuration()->playbackOnRulerClickEnabled();
}

bool TimelineContext::updateDisplayWhilePlayingEnabled() const
{
    return configuration()->updateDisplayWhilePlayingEnabled();
}

bool TimelineContext::pinnedPlayHeadEnabled() const
{
    return configuration()->pinnedPlayHeadEnabled();
}

double TimelineContext::lastPlaybackSeekPosition() const
{
    return timeToSnappedPosition(playbackController()->lastPlaybackSeekTime());
}
