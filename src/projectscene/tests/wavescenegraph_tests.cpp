/*
* Audacity: A Digital Audio Editor
*/
#include <gtest/gtest.h>

#include <algorithm>
#include <cmath>

#include "projectscene/view/tracksitemsview/wavedisplaybounds.h"
#include "projectscene/view/tracksitemsview/wavescenegraph.h"
#include "projectscene/view/tracksitemsview/au3/samplespainterutils.h"

namespace au::projectscene {
namespace {
//! Pixels per second
constexpr double ZOOM = 100.0;
constexpr double TILE_WIDTH = 256.0;

IMinMaxRMSPainter::ClipData makeClipData(double playStartTime, double playEndTime, double trimLeft = 0.0)
{
    IMinMaxRMSPainter::ClipData data;
    data.channelCount = 1;
    data.playStartTime = playStartTime;
    data.playEndTime = playEndTime;
    data.trimLeft = trimLeft;
    data.samplesPerSecond = 44100.0;
    data.tileWidth = TILE_WIDTH;
    return data;
}

WaveSamplePoint makeSample(float x, float y, bool selected = false, bool clipping = false)
{
    return WaveSamplePoint { x, y, selected, clipping };
}

std::pair<float, float> xRange(const std::vector<WaveSceneGraph::ColoredPoint>& points)
{
    const auto [minIt, maxIt] = std::minmax_element(points.begin(), points.end(), [](const auto& a, const auto& b) { return a.x < b.x; });
    return { minIt->x, maxIt->x };
}

std::pair<float, float> yRange(const std::vector<WaveSceneGraph::ColoredPoint>& points)
{
    const auto [minIt, maxIt] = std::minmax_element(points.begin(), points.end(), [](const auto& a, const auto& b) { return a.y < b.y; });
    return { minIt->y, maxIt->y };
}

WaveSceneGraph::Vertex makeColumn(float x, float maxY, float minY)
{
    WaveSceneGraph::Vertex v {};
    v.x = x;
    v.maxY = maxY;
    v.minY = minY;
    v.rmsMaxY = 0.5f * (maxY + minY) - 1.0f;
    v.rmsMinY = 0.5f * (maxY + minY) + 1.0f;
    return v;
}

//! Whether a triangle of the strip takes in the point, as the centre of a pixel that is then drawn
bool stripCovers(const std::vector<WaveSceneGraph::ColoredPoint>& strip, float x, float y)
{
    const auto side = [x, y](const WaveSceneGraph::ColoredPoint& a, const WaveSceneGraph::ColoredPoint& b) {
        return (b.x - a.x) * (y - a.y) - (b.y - a.y) * (x - a.x);
    };
    for (size_t i = 0; i + 2 < strip.size(); ++i) {
        const float d1 = side(strip[i], strip[i + 1]);
        const float d2 = side(strip[i + 1], strip[i + 2]);
        const float d3 = side(strip[i + 2], strip[i]);
        const bool degenerate = d1 == 0.0f && d2 == 0.0f && d3 == 0.0f;
        const bool negative = d1 < 0.0f || d2 < 0.0f || d3 < 0.0f;
        const bool positive = d1 > 0.0f || d2 > 0.0f || d3 > 0.0f;
        if (!degenerate && !(negative && positive)) {
            return true;
        }
    }
    return false;
}

ClipTime makeClipTime(double startTime, double endTime, double itemStartTime, double itemEndTime)
{
    ClipTime time;
    time.startTime = startTime;
    time.endTime = endTime;
    time.itemStartTime = itemStartTime;
    time.itemEndTime = itemEndTime;
    return time;
}

//! Gives a column as tall as the channel for each pixel of the window, at the zoom that it is asked for
class FullHeightColumnsPainter : public IMinMaxRMSPainter
{
public:
    std::optional<ClipData> clipData(const trackedit::ClipKey&) override { return std::nullopt; }
    void paint(QPainter&, const trackedit::ClipKey&, const IWavePainter::Params&) override {}

    bool columns(const trackedit::ClipKey&, size_t, const IWavePainter::Params&, const WaveMetrics& metrics,
                 std::vector<WaveColumnVertex>& columns) override
    {
        askedZoom = metrics.zoom;
        askedHeight = metrics.height;

        columns.clear();
        const auto pixelAt = [&metrics](double time) { return static_cast<int64_t>(std::floor(0.5 + time * metrics.zoom)); };
        const bool hasSelection = metrics.selectionEndTime > metrics.selectionStartTime;
        for (int64_t pixel = pixelAt(metrics.fromTime); pixel < pixelAt(metrics.toTime); ++pixel) {
            const auto x = static_cast<float>(pixel - metrics.fromTime * metrics.zoom);
            const auto height = static_cast<float>(metrics.height);
            const bool selected = hasSelection && pixel >= pixelAt(metrics.selectionStartTime) && pixel < pixelAt(metrics.selectionEndTime);
            columns.push_back(WaveColumnVertex { x, 0.0f, height, 0.0f, height, selected, false });
        }
        return true;
    }

    void samples(const trackedit::ClipKey&, size_t, const IWavePainter::Params&, const WaveMetrics&,
                 std::vector<WaveSamplePoint>& samples) override
    {
        samples.clear();
    }

    double askedZoom = 0.0;
    double askedHeight = 0.0;
};

//! A clip from 1 s to 3 s that is fully visible: 200 pixels wide and 100 high, in one channel
WaveSceneGraph::Input makeInput(double devicePixelRatio)
{
    WaveSceneGraph::Input input;
    input.clipKey = trackedit::ClipKey { 1, 1 };
    input.clipData = makeClipData(1.0, 3.0);
    input.clipTime = makeClipTime(1.0, 3.0, 1.0, 3.0);
    input.params.zoom = ZOOM;
    input.params.geometry.width = 200.0;
    input.params.geometry.height = 100.0;
    input.params.channelHeightRatio = 1.0;
    input.metrics.zoom = ZOOM;
    input.metrics.width = 200.0;
    input.containerExactX = 100.0;
    input.containerX = 100.0;
    input.devicePixelRatio = devicePixelRatio;
    return input;
}
}

TEST(ProjectScene_WaveSceneGraphTests, FullyVisibleClipWindowIsExact)
{
    //! [GIVEN] A clip from 1 s to 3 s, fully visible, whose container starts a quarter pixel past a whole pixel
    const auto data = makeClipData(1.0, 3.0);
    const auto time = makeClipTime(1.0, 3.0, 1.0, 3.0);

    //! [WHEN] The window is computed
    const auto window = WaveSceneGraph::computeWindow(time, data, ZOOM, 100.25, false, false);

    //! [THEN] It covers the clip exactly, and the content offset carries the quarter pixel
    EXPECT_DOUBLE_EQ(window.fromPixelExact, 0.0);
    EXPECT_DOUBLE_EQ(window.fromPixelSnapped, 0.0);
    EXPECT_DOUBLE_EQ(window.toPixelExact, 200.0);
    EXPECT_DOUBLE_EQ(window.toPixelSnapped, 200.0);
    EXPECT_FALSE(window.hasPlaceholder);
    EXPECT_DOUBLE_EQ(window.subpixelResidual, 0.25);
    EXPECT_DOUBLE_EQ(window.contentOffset, 0.25);
}

TEST(ProjectScene_WaveSceneGraphTests, ViewportClampedEdgesSnapOutwardToTiles)
{
    //! [GIVEN] A 10 s clip of which only 3 s to 5 s is in the view
    const auto data = makeClipData(0.0, 10.0);
    const auto time = makeClipTime(0.0, 10.0, 3.0, 5.0);

    //! [WHEN] The window is computed
    const auto window = WaveSceneGraph::computeWindow(time, data, ZOOM, 300.0, false, false);

    //! [THEN] Both edges move out to whole tiles, and the content offset undoes the left snap
    EXPECT_DOUBLE_EQ(window.fromPixelExact, 300.0);
    EXPECT_DOUBLE_EQ(window.fromPixelSnapped, 256.0);
    EXPECT_DOUBLE_EQ(window.toPixelExact, 500.0);
    EXPECT_DOUBLE_EQ(window.toPixelSnapped, 512.0);
    EXPECT_DOUBLE_EQ(window.contentOffset, -44.0);
}

TEST(ProjectScene_WaveSceneGraphTests, TrimmedClipWindowStartsAtTheTrim)
{
    //! [GIVEN] A clip played from 2 s with 1 s trimmed at its start
    const auto data = makeClipData(2.0, 4.0, 1.0);
    const auto time = makeClipTime(2.0, 4.0, 2.0, 4.0);

    //! [WHEN] The window is computed
    const auto window = WaveSceneGraph::computeWindow(time, data, ZOOM, 200.0, false, false);

    //! [THEN] It is measured from the untrimmed sequence start, without snapping
    EXPECT_DOUBLE_EQ(window.fromPixelExact, 100.0);
    EXPECT_DOUBLE_EQ(window.fromPixelSnapped, 100.0);
    EXPECT_DOUBLE_EQ(window.toPixelExact, 300.0);
}

TEST(ProjectScene_WaveSceneGraphTests, RecordingClipGetsAPlaceholderPastItsAudio)
{
    //! [GIVEN] A clip extended to 10 s while its recorded audio ends at 6 s
    const auto data = makeClipData(0.0, 6.0);
    const auto time = makeClipTime(0.0, 10.0, 0.0, 10.0);

    //! [WHEN] The window is computed while recording, and while not recording
    const auto recording = WaveSceneGraph::computeWindow(time, data, ZOOM, 0.0, false, true);
    const auto notRecording = WaveSceneGraph::computeWindow(time, data, ZOOM, 0.0, false, false);

    //! [THEN] Only while recording, the audio is looked up to its end and the rest is a placeholder
    EXPECT_TRUE(recording.hasPlaceholder);
    EXPECT_DOUBLE_EQ(recording.placeholderFromPixel, 600.0);
    EXPECT_DOUBLE_EQ(recording.toPixelSnapped, 600.0);
    EXPECT_FALSE(notRecording.hasPlaceholder);
    EXPECT_DOUBLE_EQ(notRecording.toPixelSnapped, 1000.0);
}

TEST(ProjectScene_WaveSceneGraphTests, DragGhostFollowsItsOwnTimeAndContainer)
{
    //! [GIVEN] A drag ghost shown at 5 s for a clip that still starts at 1 s
    const auto data = makeClipData(1.0, 3.0);
    const auto time = makeClipTime(5.0, 7.0, 5.0, 7.0);

    //! [WHEN] The window is computed
    const auto window = WaveSceneGraph::computeWindow(time, data, ZOOM, 500.4, true, false);

    //! [THEN] The window is placed from the ghost's own start, and no sub-pixel residual is applied
    EXPECT_DOUBLE_EQ(window.fromPixelExact, 0.0);
    EXPECT_DOUBLE_EQ(window.toPixelExact, 200.0);
    EXPECT_DOUBLE_EQ(window.subpixelResidual, 0.0);
}

TEST(ProjectScene_WaveSceneGraphTests, SignatureChangesWithTheDataVersion)
{
    //! [GIVEN] Two otherwise identical inputs whose clip data versions differ
    auto data = makeClipData(0.0, 2.0);
    const auto time = makeClipTime(0.0, 2.0, 0.0, 2.0);
    const auto window = WaveSceneGraph::computeWindow(time, data, ZOOM, 0.0, false, false);
    IWavePainter::Params params;
    params.zoom = ZOOM;
    const WaveMetrics metrics;
    const trackedit::ClipKey key { 1, 2 };

    data.dataVersion = 1;
    const auto first = WaveSceneGraph::makeSignature(key, data, params, metrics, window, 4.0f, true);
    const auto same = WaveSceneGraph::makeSignature(key, data, params, metrics, window, 4.0f, true);
    data.dataVersion = 2;
    const auto changed = WaveSceneGraph::makeSignature(key, data, params, metrics, window, 4.0f, true);

    //! [THEN] Only the changed version makes the signature differ
    EXPECT_TRUE(first == same);
    EXPECT_FALSE(first == changed);
}

TEST(ProjectScene_WaveSceneGraphTests, SignatureChangesWithThePlotType)
{
    //! [GIVEN] Two otherwise identical inputs drawn as different plots
    const auto data = makeClipData(0.0, 2.0);
    const auto time = makeClipTime(0.0, 2.0, 0.0, 2.0);
    const auto window = WaveSceneGraph::computeWindow(time, data, ZOOM, 0.0, false, false);
    IWavePainter::Params params;
    params.zoom = ZOOM;
    const WaveMetrics metrics;
    const trackedit::ClipKey key { 1, 2 };

    //! [WHEN] Their signatures are made
    const auto minMax = WaveSceneGraph::makeSignature(key, data, params, metrics, window, 4.0f, true, IWavePainter::PlotType::MinMaxRMS);
    const auto dots = WaveSceneGraph::makeSignature(key, data, params, metrics, window, 4.0f, true, IWavePainter::PlotType::ConnectingDots);

    //! [THEN] They differ
    EXPECT_FALSE(minMax == dots);
}

TEST(ProjectScene_WaveSceneGraphTests, ConnectedDotsKeepSubpixelPositions)
{
    //! [GIVEN] Two samples between whole pixels, in a channel 2 pixels from the top
    const std::vector<WaveSamplePoint> samples { makeSample(10.25f, 5.5f), makeSample(11.75f, 6.0f) };
    WaveSceneGraph::Frame frame;

    //! [WHEN] They are drawn as connected dots
    WaveSceneGraph::appendConnectedDots(frame, samples, 2.0f, 100.0f, IWavePainter::Style {}, false);

    //! [THEN] The line is one pixel thick, centred on their x and in the pixel rows that their y names
    ASSERT_FALSE(frame.sampleTriangles.empty());
    const auto [left, right] = xRange(frame.sampleTriangles);
    const auto [top, bottom] = yRange(frame.sampleTriangles);
    EXPECT_FLOAT_EQ(left, 9.75f);
    EXPECT_FLOAT_EQ(right, 12.25f);
    EXPECT_FLOAT_EQ(top, 7.5f);
    EXPECT_FLOAT_EQ(bottom, 9.0f);
    EXPECT_TRUE(frame.sampleHeadTriangles.empty());
}

TEST(ProjectScene_WaveSceneGraphTests, ClippedConnectedDotsGetAFullHeightBar)
{
    //! [GIVEN] A clipping sample
    const std::vector<WaveSamplePoint> samples { makeSample(4.5f, 20.0f, false, true) };
    WaveSceneGraph::Frame withClipping;
    WaveSceneGraph::Frame withoutClipping;

    //! [WHEN] It is drawn with and without showing clipping
    WaveSceneGraph::appendConnectedDots(withClipping, samples, 10.0f, 50.0f, IWavePainter::Style {}, true);
    WaveSceneGraph::appendConnectedDots(withoutClipping, samples, 10.0f, 50.0f, IWavePainter::Style {}, false);

    //! [THEN] Only when showing clipping, a bar covers the whole channel
    const auto [top, bottom] = yRange(withClipping.sampleTriangles);
    EXPECT_FLOAT_EQ(top, 10.0f);
    EXPECT_FLOAT_EQ(bottom, 60.0f);
    EXPECT_FLOAT_EQ(yRange(withoutClipping.sampleTriangles).first, 30.0f);
    EXPECT_FLOAT_EQ(yRange(withoutClipping.sampleTriangles).second, 31.0f);
}

TEST(ProjectScene_WaveSceneGraphTests, StemsReachTheZeroLine)
{
    //! [GIVEN] A sample in row 10 of a channel starting at 3, above a zero line in row 50 of the view
    const std::vector<WaveSamplePoint> samples { makeSample(20.25f, 10.0f) };
    WaveSceneGraph::Frame frame;

    //! [WHEN] It is drawn as a stem
    WaveSceneGraph::appendStems(frame, samples, 3.0f, 94.0f, 50.5f, 1.0, IWavePainter::Style {}, false);

    //! [THEN] The stalk runs from the row of the sample through the row of the zero line, and the head is centred on the sample
    const auto [stalkTop, stalkBottom] = yRange(frame.sampleTriangles);
    EXPECT_FLOAT_EQ(stalkTop, 13.0f);
    EXPECT_FLOAT_EQ(stalkBottom, 51.0f);
    ASSERT_FALSE(frame.sampleHeadTriangles.empty());
    const auto [headLeft, headRight] = xRange(frame.sampleHeadTriangles);
    EXPECT_FLOAT_EQ((headLeft + headRight) / 2.0f, 20.25f);
}

TEST(ProjectScene_WaveSceneGraphTests, StemHeadIsCentredOnItsStalkAndInTheRowOfTheSample)
{
    //! [GIVEN] Two samples in the centre of the pixel column from 20 to 21, at different places of row 10
    //! of a channel starting at 3
    WaveSceneGraph::Frame first;
    WaveSceneGraph::Frame second;

    //! [WHEN] Each is drawn as a stem
    WaveSceneGraph::appendStems(first, { makeSample(20.5f, 9.6f) }, 3.0f, 94.0f, 50.5f, 1.0, IWavePainter::Style {}, false);
    WaveSceneGraph::appendStems(second, { makeSample(20.5f, 10.4f) }, 3.0f, 94.0f, 50.5f, 1.0, IWavePainter::Style {}, false);

    //! [THEN] The stalk is that pixel column, and the head is centred on it and in the row of the sample
    const auto [stalkLeft, stalkRight] = xRange(first.sampleTriangles);
    EXPECT_FLOAT_EQ(stalkLeft, 20.0f);
    EXPECT_FLOAT_EQ(stalkRight, 21.0f);
    const auto [headLeft, headRight] = xRange(first.sampleHeadTriangles);
    const auto [headTop, headBottom] = yRange(first.sampleHeadTriangles);
    EXPECT_FLOAT_EQ((headLeft + headRight) / 2.0f, 20.5f);
    EXPECT_FLOAT_EQ((headTop + headBottom) / 2.0f, 13.5f);

    //! [THEN] Both stems are the same, so the head has one shape wherever the sample is in its row
    ASSERT_EQ(first.sampleHeadTriangles.size(), second.sampleHeadTriangles.size());
    for (size_t i = 0; i < first.sampleHeadTriangles.size(); ++i) {
        EXPECT_FLOAT_EQ(first.sampleHeadTriangles[i].x, second.sampleHeadTriangles[i].x);
        EXPECT_FLOAT_EQ(first.sampleHeadTriangles[i].y, second.sampleHeadTriangles[i].y);
    }
}

TEST(ProjectScene_WaveSceneGraphTests, StemsKeepTheirPixelWhileTheLeftEdgeIsTrimmed)
{
    //! [GIVEN] A sample 1000.3 pixels from the start of its sequence
    constexpr double SEQUENCE_X = 1000.3;

    //! [WHEN] It is placed for samples that start at steps of a trim of the left edge, fractions of a pixel apart
    for (const double origin : { 900.0, 900.2, 900.5, 900.9, 901.4 }) {
        WaveSamplePoint sample = makeSample(static_cast<float>(SEQUENCE_X - origin), 10.0f);
        sample.sequenceX = SEQUENCE_X;
        std::vector<WaveSamplePoint> samples { sample };
        WaveSceneGraph::centerInPixels(samples, origin, 1.0);

        //! [THEN] It is in the centre of pixel 1000 of the sequence at each step
        EXPECT_NEAR(origin + samples.front().x, 1000.5, 1e-3);
    }
}

TEST(ProjectScene_WaveSceneGraphTests, StemsAreOnTheDevicePixelGrid)
{
    //! [GIVEN] A display with two device pixels in a pixel, where a stem covers two device pixels
    constexpr double DEVICE_PIXEL_RATIO = 2.0;
    constexpr double ORIGIN = 900.0;

    //! [WHEN] Samples at different places of pixel 1000 of the sequence are placed
    const auto stemCenter = [](double sequenceX) {
        WaveSamplePoint sample = makeSample(static_cast<float>(sequenceX - ORIGIN), 10.0f);
        sample.sequenceX = sequenceX;
        std::vector<WaveSamplePoint> samples { sample };
        WaveSceneGraph::centerInPixels(samples, ORIGIN, DEVICE_PIXEL_RATIO);
        return ORIGIN + samples.front().x;
    };

    //! [THEN] Each stem is centred on the device pixel edge nearest to its sample
    EXPECT_NEAR(stemCenter(1000.1), 1000.0, 1e-3);
    EXPECT_NEAR(stemCenter(1000.3), 1000.5, 1e-3);
    EXPECT_NEAR(stemCenter(1000.8), 1001.0, 1e-3);
}

TEST(ProjectScene_WaveSceneGraphTests, StemHeadsAreOnTheDevicePixelGrid)
{
    //! [GIVEN] A display with two device pixels in a pixel
    constexpr double DEVICE_PIXEL_RATIO = 2.0;

    //! [WHEN] Samples at different places of row 10 of a channel starting at 3 are drawn as stems
    const auto headCenter = [](float row) {
        WaveSceneGraph::Frame frame;
        WaveSceneGraph::appendStems(frame, { makeSample(21.0f, row) }, 3.0f, 94.0f, 50.5f, DEVICE_PIXEL_RATIO,
                                    IWavePainter::Style {}, false);
        const auto [headTop, headBottom] = yRange(frame.sampleHeadTriangles);
        return (headTop + headBottom) / 2.0f;
    };

    //! [THEN] Each head is centred on the device pixel edge nearest to the centre of the row of its sample
    EXPECT_FLOAT_EQ(headCenter(9.7f), 13.0f);
    EXPECT_FLOAT_EQ(headCenter(10.0f), 13.5f);
    EXPECT_FLOAT_EQ(headCenter(10.3f), 14.0f);
}

TEST(ProjectScene_WaveSceneGraphTests, ColumnsKeepTheirPixelWhileTheLeftEdgeIsTrimmed)
{
    //! [GIVEN] A clip whose sequence starts 0.3 of a pixel past a whole pixel of the timeline
    constexpr double SEQUENCE_START = 1.003;
    constexpr double CLIP_END = 5.0;
    constexpr int COLUMN = 300;

    //! [WHEN] Its left edge is trimmed in steps that are fractions of a pixel
    for (const double trimLeft : { 1.0, 1.002, 1.005, 1.009, 1.014 }) {
        const double clipStart = SEQUENCE_START + trimLeft;
        const auto data = makeClipData(clipStart, CLIP_END, trimLeft);
        const auto time = makeClipTime(clipStart, CLIP_END, clipStart, CLIP_END);
        const auto window = WaveSceneGraph::computeWindow(time, data, ZOOM, clipStart * ZOOM, false, false);
        const double offset = WaveSceneGraph::columnsContentOffset(window, clipStart, ZOOM, 1.0);

        //! [THEN] A column of the sequence is in the same pixel of the timeline at each step.
        //! The clip item starts at the pixel of the clip edge, and a column is in the frame from where the window starts
        const double clipEdge = std::round(clipStart * ZOOM);
        EXPECT_NEAR(clipEdge + offset + (COLUMN - window.fromPixelSnapped), std::round(SEQUENCE_START * ZOOM) + COLUMN, 1e-6);
    }
}

TEST(ProjectScene_WaveSceneGraphTests, StemHeadsOutsideTheChannelAreSkipped)
{
    //! [GIVEN] A sample above its channel
    const std::vector<WaveSamplePoint> samples { makeSample(5.0f, -1.0f) };
    WaveSceneGraph::Frame frame;

    //! [WHEN] It is drawn as a stem
    WaveSceneGraph::appendStems(frame, samples, 3.0f, 94.0f, 50.0f, 1.0, IWavePainter::Style {}, false);

    //! [THEN] Its stalk is drawn, its head isn't
    EXPECT_FALSE(frame.sampleTriangles.empty());
    EXPECT_TRUE(frame.sampleHeadTriangles.empty());
}

TEST(ProjectScene_WaveSceneGraphTests, DisplayBoundsAreDBScaledInADBView)
{
    //! [GIVEN] A view zoomed to [-0.1, 0.1] with a 60 dB range
    IWavePainter::Params params;
    params.displayBounds = { -0.1f, 0.1f };
    params.dbRange = -60.0;

    //! [WHEN] Its display bounds are taken in a linear and in a dB view
    params.isLinear = true;
    const auto linear = waveDisplayBounds(params);
    params.isLinear = false;
    const auto dB = waveDisplayBounds(params);

    //! [THEN] Only the dB view maps them like the samples, 20 dB above the floor
    EXPECT_FLOAT_EQ(linear.first, -0.1f);
    EXPECT_FLOAT_EQ(linear.second, 0.1f);
    EXPECT_NEAR(dB.first, -40.0f / 60.0f, 1e-6f);
    EXPECT_NEAR(dB.second, 40.0f / 60.0f, 1e-6f);
}

TEST(ProjectScene_WaveSceneGraphTests, ColumnsStayInsideTheirChannel)
{
    //! [GIVEN] A column of a vertically zoomed view reaching past both ends of a channel from 100 to 200
    const WaveColumnVertex column { 5.0f, -40.0f, 140.0f, -10.0f, 110.0f, false, false };

    //! [WHEN] It is turned into a vertex
    const auto v = WaveSceneGraph::toVertex(column, 100.0f, 200.0f, {});

    //! [THEN] Its band and RMS band are clamped to the channel
    EXPECT_FLOAT_EQ(v.maxY, 100.0f);
    EXPECT_FLOAT_EQ(v.minY, 200.0f);
    EXPECT_FLOAT_EQ(v.rmsMaxY, 100.0f);
    EXPECT_FLOAT_EQ(v.rmsMinY, 200.0f);
}

TEST(ProjectScene_WaveSceneGraphTests, EachPixelShowsTheHeightOfItsOwnColumn)
{
    //! [GIVEN] A peak one column wide, from 10 to 90, between two columns from 48 to 52
    WaveSceneGraph::Frame frame;
    frame.vertices = { makeColumn(10.0f, 48.0f, 52.0f), makeColumn(11.0f, 10.0f, 90.0f), makeColumn(12.0f, 48.0f, 52.0f) };

    //! [WHEN] The strip of the waveform is built
    const auto strip = WaveSceneGraph::columnStrip(frame, false);

    //! [THEN] The pixel of the peak shows all of its height, also where a pixel of the screen is half a pixel wide
    for (const float pixelCentre : { 11.5f, 11.25f, 11.75f }) {
        EXPECT_TRUE(stripCovers(strip, pixelCentre, 10.5f));
        EXPECT_TRUE(stripCovers(strip, pixelCentre, 89.5f));
    }

    //! [THEN] The pixels next to it show their own columns, and nothing of the peak
    for (const float pixelCentre : { 10.5f, 12.5f }) {
        EXPECT_TRUE(stripCovers(strip, pixelCentre, 50.0f));
        EXPECT_FALSE(stripCovers(strip, pixelCentre, 46.0f));
        EXPECT_FALSE(stripCovers(strip, pixelCentre, 54.0f));
    }
}

TEST(ProjectScene_WaveSceneGraphTests, AColumnIsADevicePixelWide)
{
    for (const double devicePixelRatio : { 1.0, 2.0 }) {
        //! [GIVEN] A clip 200 pixels wide and 100 high, on a display with one or two device pixels for a pixel
        const WaveSceneGraph::Input input = makeInput(devicePixelRatio);
        FullHeightColumnsPainter painter;
        WaveSceneGraph graph;

        //! [WHEN] Its waveform is prepared
        graph.prepare(input, painter);

        //! [THEN] The columns are asked for at the zoom and the height in device pixels
        EXPECT_DOUBLE_EQ(painter.askedZoom, ZOOM * devicePixelRatio);
        EXPECT_DOUBLE_EQ(painter.askedHeight, 100.0 * devicePixelRatio);

        //! [THEN] There is a column for each device pixel
        ASSERT_TRUE(graph.active());
        const WaveSceneGraph::Frame& frame = graph.frame();
        EXPECT_EQ(frame.vertices.size(), static_cast<size_t>(200.0 * devicePixelRatio));

        //! [THEN] In pixels, the waveform is as wide and as high as the clip, and a line a pixel thick
        const auto strip = WaveSceneGraph::columnStrip(frame, false);
        const auto [left, right] = xRange(strip);
        const auto [top, bottom] = yRange(strip);
        EXPECT_NEAR(left * frame.scale + graph.contentOffset(), 0.0, 1e-6);
        EXPECT_NEAR(right * frame.scale + graph.contentOffset(), 200.0, 1e-6);
        EXPECT_NEAR(top * frame.scale, 0.0, 1e-6);
        EXPECT_NEAR(bottom * frame.scale, 100.0, 1e-6);
        EXPECT_FLOAT_EQ(frame.lineWidth * frame.scale, 1.0f);
    }
}

TEST(ProjectScene_WaveSceneGraphTests, SelectionSpanIsInPixelsWhateverTheDevicePixels)
{
    for (const double devicePixelRatio : { 1.0, 2.0 }) {
        //! [GIVEN] A clip 200 pixels wide whose second quarter is selected
        WaveSceneGraph::Input input = makeInput(devicePixelRatio);
        input.metrics.selectionStartTime = 0.5;
        input.metrics.selectionEndTime = 1.0;
        FullHeightColumnsPainter painter;
        WaveSceneGraph graph;

        //! [WHEN] Its waveform is prepared
        graph.prepare(input, painter);

        //! [THEN] The selected span goes from pixel 50 to pixel 100
        const auto span = graph.selectionSpan(200.0f);
        ASSERT_TRUE(span.has_value());
        EXPECT_NEAR(span->first, 50.0f, 1e-4);
        EXPECT_NEAR(span->second, 100.0f, 1e-4);
    }
}

TEST(ProjectScene_WaveSceneGraphTests, AColumnHasAtLeastASampleAndSamplePlotsStayInPixels)
{
    //! [GIVEN] A clip of 44100 samples per second on a display with three device pixels for a pixel
    WaveSceneGraph::Input input = makeInput(3.0);

    //! [THEN] Zoomed out, there is a column for each device pixel
    EXPECT_DOUBLE_EQ(WaveSceneGraph::columnsPerPixel(input), 3.0);

    //! [THEN] With 2.5 samples for a pixel, there are 2.5 columns for a pixel
    input.params.zoom = 44100.0 / 2.5;
    EXPECT_DOUBLE_EQ(WaveSceneGraph::columnsPerPixel(input), 2.5);

    //! [THEN] The plots of single samples are in pixels
    input.plotType = IWavePainter::PlotType::Stem;
    EXPECT_DOUBLE_EQ(WaveSceneGraph::columnsPerPixel(input), 1.0);
}

TEST(ProjectScene_WaveSceneGraphTests, ColumnStripDoesNotJoinTheChannels)
{
    //! [GIVEN] A column of the first channel from 0 to 40, and one of the second channel from 60 to 100
    WaveSceneGraph::Frame frame;
    frame.vertices = { makeColumn(10.0f, 0.0f, 40.0f), makeColumn(10.0f, 60.0f, 100.0f) };
    frame.channelSplitIndex = 1;

    //! [WHEN] The strip of the waveform is built
    const auto strip = WaveSceneGraph::columnStrip(frame, false);

    //! [THEN] Both columns are drawn, and nothing between the channels
    EXPECT_TRUE(stripCovers(strip, 10.5f, 20.0f));
    EXPECT_TRUE(stripCovers(strip, 10.5f, 80.0f));
    EXPECT_FALSE(stripCovers(strip, 10.5f, 50.0f));
}

TEST(ProjectScene_WaveSceneGraphTests, RmsStripHasTheRmsBandOfEachColumn)
{
    //! [GIVEN] A column from 10 to 90, whose RMS band is from 49 to 51
    WaveSceneGraph::Frame frame;
    frame.vertices = { makeColumn(10.0f, 10.0f, 90.0f) };

    //! [WHEN] The strip of the RMS band is built
    const auto strip = WaveSceneGraph::columnStrip(frame, true);

    //! [THEN] It takes the pixel of the column, at the height of the RMS band only
    EXPECT_TRUE(stripCovers(strip, 10.5f, 50.0f));
    EXPECT_FALSE(stripCovers(strip, 10.5f, 30.0f));
    EXPECT_FALSE(stripCovers(strip, 11.5f, 50.0f));
}

TEST(ProjectScene_WaveSceneGraphTests, ZeroLineIsInTheRowTheBitmapRendererFills)
{
    for (const float channelHeight : { 112.0f, 113.0f, 680.0f }) {
        //! [GIVEN] The y of the value zero in a channel, with the default bounds: a half for an even height, else whole
        const float y = displayValueToY(0.0f, -1.0f, 1.0f, channelHeight);

        //! [WHEN] Its pixel row is taken
        const float row = displayPixelRow(y);

        //! [THEN] It is the row the bitmap renderer rounds that y to
        EXPECT_FLOAT_EQ(row, static_cast<float>(static_cast<int>(0.5f * (channelHeight - 1.0f) + 0.5f)));
    }

    //! [THEN] For a channel 112 high that is row 56, not row 55 above it
    EXPECT_FLOAT_EQ(displayPixelRow(displayValueToY(0.0f, -1.0f, 1.0f, 112.0f)), 56.0f);
    EXPECT_FLOAT_EQ(displayPixelRow(displayValueToY(0.0f, -1.0f, 1.0f, 113.0f)), 56.0f);
}

TEST(ProjectScene_WaveSceneGraphTests, ZeroLineIsInTheMiddleOfASymmetricColumn)
{
    //! [GIVEN] Channels of an even and an odd height, and columns from +a to -a
    for (const float height : { 110.0f, 111.0f }) {
        const float zeroRow = displayPixelRow(displayValueToY(0.0f, -1.0f, 1.0f, height));
        for (const float amplitude : { 0.013f, 0.2f, 0.4f, 0.77f, 1.0f }) {
            //! [WHEN] The rows of a column are computed
            const auto [top, bottom] = displayPixelRows(displayValueToY(amplitude, -1.0f, 1.0f, height),
                                                        displayValueToY(-amplitude, -1.0f, 1.0f, height));

            //! [THEN] The column has the row of the zero line, and as many rows above it as below, or one more
            EXPECT_LE(top, zeroRow);
            EXPECT_GT(bottom, zeroRow);
            EXPECT_LE(std::abs((zeroRow - top) - (bottom - zeroRow - 1.0f)), 1.0f);
        }
    }
}

TEST(ProjectScene_WaveSceneGraphTests, SampleOfValueZeroIsDrawnOnTheZeroLine)
{
    //! [GIVEN] A sample of value zero in a channel 113 high, and the row of the zero line of that channel
    const float y = displayValueToY(0.0f, -1.0f, 1.0f, 113.0f);
    const float zeroRow = displayPixelRow(y);
    const std::vector<WaveSamplePoint> samples { makeSample(4.0f, y) };
    WaveSceneGraph::Frame frame;

    //! [WHEN] It is drawn as a dot
    WaveSceneGraph::appendConnectedDots(frame, samples, 0.0f, 113.0f, IWavePainter::Style {}, false);

    //! [THEN] The dot is the pixel in the row of the zero line
    const auto [top, bottom] = yRange(frame.sampleTriangles);
    EXPECT_FLOAT_EQ(top, zeroRow);
    EXPECT_FLOAT_EQ(bottom, zeroRow + 1.0f);
}

TEST(ProjectScene_WaveSceneGraphTests, SampleIsHitAndEditedWhereItIsDrawnInAZoomedDBView)
{
    //! [GIVEN] A dB view of 60 dB, zoomed vertically to half of the sample range
    constexpr float DB_RANGE = 60.0f;
    constexpr int HEIGHT = 100;
    IWavePainter::Params params;
    params.isLinear = false;
    params.dbRange = -DB_RANGE;
    params.displayBounds = { -0.5f, 0.5f };
    const auto [displayMin, displayMax] = waveDisplayBounds(params);

    bool rawBoundsDiffer = false;
    for (const float value : { 0.01f, 0.1f, 0.3f, -0.2f, -0.45f }) {
        //! [WHEN] The row a sample is drawn in, and the row the hit test looks for it in, are taken
        const int drawnRow = static_cast<int>(displayPixelRow(displayValueToY(toDbDisplayValue(value, DB_RANGE), displayMin, displayMax,
                                                                              HEIGHT)));
        const int hitRow = samplespainterutils::getWaveYPos(value, displayMin, displayMax, HEIGHT, true, true, DB_RANGE, false);

        //! [THEN] They are the same row
        EXPECT_EQ(hitRow, drawnRow);

        //! [THEN] A sample edited to that row gets a value that is drawn in that row again
        const float edited = samplespainterutils::ValueOfPixel(drawnRow, HEIGHT, false, true, DB_RANGE, displayMin, displayMax);
        EXPECT_EQ(static_cast<int>(displayPixelRow(displayValueToY(toDbDisplayValue(edited, DB_RANGE), displayMin, displayMax, HEIGHT))),
                  drawnRow);

        const int rawRow = samplespainterutils::getWaveYPos(value, params.displayBounds.first, params.displayBounds.second, HEIGHT, true,
                                                            true, DB_RANGE, false);
        rawBoundsDiffer = rawBoundsDiffer || rawRow != drawnRow;
    }

    //! [THEN] With the bounds as they are stored, not on the dB display scale, the hit test looks in other rows
    EXPECT_TRUE(rawBoundsDiffer);
}
}
