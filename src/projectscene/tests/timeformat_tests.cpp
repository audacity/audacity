/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "../view/timeline/timeformat.h"

namespace au::projectscene {
namespace {
constexpr IntervalInfo everyTwoAndAHalfSeconds { 5.0, 2.5, 0.5, 0 };
constexpr IntervalInfo everySecond { 5.0, 1.0, 0.5, 0 };
constexpr IntervalInfo everyTwoAndAHalfMinutes { 300.0, 150.0, 30.0, 0 };
constexpr IntervalInfo everyTwoAndAHalfHours { 5 * 3600.0, 2.5 * 3600.0, 30 * 60.0, 0 };
constexpr IntervalInfo everyQuarterSecond { 0.5, 0.25, 0.05, 2 };
}

TEST(TimeFormatTests, Label_TickBetweenWholeSeconds_HasNoLabel)
{
    TimeFormat format;

    EXPECT_EQ(format.label(2.5, everyTwoAndAHalfSeconds, TickType::MINOR), QString());
    EXPECT_EQ(format.label(7.5, everyTwoAndAHalfSeconds, TickType::MINOR), QString());
}

TEST(TimeFormatTests, Label_TickOnAWholeSecond_ShowsIt)
{
    TimeFormat format;

    EXPECT_EQ(format.label(5.0, everyTwoAndAHalfSeconds, TickType::MAJOR), QString("0:05"));
    EXPECT_EQ(format.label(10.0, everyTwoAndAHalfSeconds, TickType::MAJOR), QString("0:10"));
    EXPECT_EQ(format.label(3.0, everySecond, TickType::MINOR), QString("0:03"));
    EXPECT_EQ(format.label(65.0, everySecond, TickType::MAJOR), QString("1:05"));
}

TEST(TimeFormatTests, Label_TickBetweenWholeMinutes_HasNoLabel)
{
    TimeFormat format;

    EXPECT_EQ(format.label(150.0, everyTwoAndAHalfMinutes, TickType::MINOR), QString());
    EXPECT_EQ(format.label(300.0, everyTwoAndAHalfMinutes, TickType::MAJOR), QString("5:00"));
}

TEST(TimeFormatTests, Label_TickOnAHalfHour_ShowsItsMinutes)
{
    TimeFormat format;

    EXPECT_EQ(format.label(2.5 * 3600.0, everyTwoAndAHalfHours, TickType::MINOR), QString("2:30:00"));
}

TEST(TimeFormatTests, Label_TickOnAFractionOfASecond_ShowsItsDigits)
{
    TimeFormat format;

    EXPECT_EQ(format.label(0.25, everyQuarterSecond, TickType::MINOR), QString("0.25"));
}
}
