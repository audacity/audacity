/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "view/midi/pianorollview.h"
#include "view/midi/pianokeyboardview.h"
#include "types/projectscenetypes.h"

using namespace au::projectscene;

namespace
{
static_assert(static_cast<int>(TrackTypes::Type::MIDI) == static_cast<int>(au::trackedit::TrackType::Midi),
              "QML TrackType.MIDI must stay in sync with trackedit::TrackType::Midi");
}

TEST(PianoRollViewTests, TimeAndPixelMappingRoundTrips)
{
    constexpr double startTime = 1.5;
    constexpr double pps = 120.0;

    EXPECT_DOUBLE_EQ(PianoRollView::noteTimeToLocalX(1.5, startTime, pps), 0.0);
    EXPECT_DOUBLE_EQ(PianoRollView::noteTimeToLocalX(2.5, startTime, pps), 120.0);

    for (double t : { 0.0, 1.5, 3.25, 10.0, 60.125 }) {
        const double x = PianoRollView::noteTimeToLocalX(t, startTime, pps);
        EXPECT_NEAR(PianoRollView::localXToNoteTime(x, startTime, pps), t, 1e-9);
    }
}

TEST(PianoRollViewTests, PitchAndYMappingAlignsPianoKeyboardAndRollRows)
{
    constexpr int bottomPitch = 36; // C2 at bottom row
    constexpr double rowHeight = 10.0;
    constexpr double gridHeight = 200.0; // 20 rows visible

    // Bottom-most pitch sits in bottom row
    EXPECT_DOUBLE_EQ(PianoRollView::pitchToY(bottomPitch, bottomPitch, rowHeight, gridHeight), 190.0);
    // One octave higher is 12 rows above (120 px higher)
    EXPECT_DOUBLE_EQ(PianoRollView::pitchToY(bottomPitch + 12, bottomPitch, rowHeight, gridHeight), 70.0);

    for (int pitch = 24; pitch <= 96; ++pitch) {
        const double y = PianoRollView::pitchToY(pitch, bottomPitch, rowHeight, gridHeight);
        // Probe center of the note row
        const int recovered = PianoRollView::yToPitch(y + rowHeight * 0.5, bottomPitch, rowHeight, gridHeight);
        EXPECT_EQ(recovered, pitch);
    }
}

TEST(PianoRollViewTests, SnapToGridHonorsEnableFlagAndClampsToNonNegative)
{
    EXPECT_DOUBLE_EQ(PianoRollView::snapTimeToGrid(0.26, 0.25, true), 0.25);
    EXPECT_DOUBLE_EQ(PianoRollView::snapTimeToGrid(0.13, 0.25, true), 0.25);
    EXPECT_DOUBLE_EQ(PianoRollView::snapTimeToGrid(0.11, 0.25, true), 0.0);
    EXPECT_DOUBLE_EQ(PianoRollView::snapTimeToGrid(-0.05, 0.25, true), 0.0);

    // Disabled snap only clamps negative times
    EXPECT_DOUBLE_EQ(PianoRollView::snapTimeToGrid(0.26, 0.25, false), 0.26);
    EXPECT_DOUBLE_EQ(PianoRollView::snapTimeToGrid(-0.4, 0.25, false), 0.0);

    // Degenerate grid duration falls back safely
    EXPECT_DOUBLE_EQ(PianoRollView::snapTimeToGrid(0.26, 0.0, true), 0.26);
}

TEST(PianoRollViewTests, NoteDurationClampsToMinimum)
{
    EXPECT_DOUBLE_EQ(PianoRollView::clampNoteDuration(0.00001), au::trackedit::MIN_NOTE_DURATION);
    EXPECT_DOUBLE_EQ(PianoRollView::clampNoteDuration(-5.0), au::trackedit::MIN_NOTE_DURATION);
    EXPECT_DOUBLE_EQ(PianoRollView::clampNoteDuration(0.5), 0.5);
}

TEST(PianoKeyboardViewTests, BlackKeysAndOctaveNamesAreCorrect)
{
    // MIDI pitch 60 = C4
    EXPECT_FALSE(PianoKeyboardView::isBlackKey(60));
    EXPECT_TRUE(PianoKeyboardView::isBlackKey(61));
    EXPECT_FALSE(PianoKeyboardView::isBlackKey(62));
    EXPECT_TRUE(PianoKeyboardView::isBlackKey(63));
    EXPECT_FALSE(PianoKeyboardView::isBlackKey(64));
    EXPECT_FALSE(PianoKeyboardView::isBlackKey(65));
    EXPECT_TRUE(PianoKeyboardView::isBlackKey(66));
    EXPECT_TRUE(PianoKeyboardView::isBlackKey(70));

    EXPECT_EQ(PianoKeyboardView::octaveName(60), QStringLiteral("C4"));
    EXPECT_EQ(PianoKeyboardView::octaveName(69), QStringLiteral("A4"));
    EXPECT_EQ(PianoKeyboardView::octaveName(21), QStringLiteral("A0"));
    EXPECT_EQ(PianoKeyboardView::octaveName(108), QStringLiteral("C8"));
}
