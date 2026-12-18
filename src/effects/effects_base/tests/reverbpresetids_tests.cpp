/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "../internal/reverbpresetids.h"

using namespace au::effects::reverb_presets;

TEST(EffectsBase_ReverbPresetIdsTests, SeparatesFactorySlotsFromCustomNamesWithTheSameLabel)
{
    constexpr std::string_view ambienceLabel = "Большой зал (Ambience)";
    constexpr std::string_view largeRoomLabel = "Большой зал (Large Room)";
    const auto ambience = factoryId(1);
    const auto largeRoom = factoryId(14);

    EXPECT_NE(ambience, largeRoom);
    EXPECT_FALSE(isFactoryId(ambienceLabel));
    EXPECT_FALSE(isFactoryId(largeRoomLabel));
    EXPECT_EQ(factoryIndex(ambience, 18), 1);
    EXPECT_EQ(factoryIndex(largeRoom, 18), 14);
    EXPECT_FALSE(factoryIndex(ambienceLabel, 18).has_value());
    EXPECT_FALSE(factoryIndex(largeRoomLabel, 18).has_value());

    const auto storedCustomId = storedUserId(ambienceLabel);
    EXPECT_FALSE(isFactoryId(storedCustomId));
    EXPECT_EQ(storedUserName(storedCustomId), ambienceLabel);
    EXPECT_FALSE(storedUserName(ambience).has_value());
}

TEST(EffectsBase_ReverbPresetIdsTests, RejectsIncompleteMalformedAndOutOfRangeFactoryIds)
{
    EXPECT_EQ(factoryIndex(factoryId(0), 18), 0);
    EXPECT_FALSE(factoryIndex("factory/reverb/", 18).has_value());
    EXPECT_FALSE(factoryIndex("factory/reverb/-1", 18).has_value());
    EXPECT_FALSE(factoryIndex("factory/reverb/1extra", 18).has_value());
    EXPECT_FALSE(factoryIndex("factory/reverb/99999999999999999999", 18).has_value());
    EXPECT_FALSE(factoryIndex(factoryId(18), 18).has_value());
}
