/*
 * Audacity: A Digital Audio Editor
 */
#include <gtest/gtest.h>

#include "../numberedfactorypresets.h"

namespace au::effects {
namespace {
class TestPresets : public NumberedFactoryPresets
{
public:
    TestPresets()
        : NumberedFactoryPresets("example") {}

    std::string factorySourceName(std::size_t) const override { return "Factory"; }
    LegacyMatch matchLegacyFactoryPreset(const std::string& name, LegacySpelling spelling) const override
    {
        if (spelling == LegacySpelling::Original && name == "Factory") {
            return { .index = 1 };
        }
        if ((spelling == LegacySpelling::Original && name == "Repeated")
            || (spelling == LegacySpelling::Alternate && name == "Alternate repeated")) {
            return { .ambiguous = true };
        }
        if (spelling == LegacySpelling::Alternate && name == "Alternate") {
            return { .index = 1 };
        }
        return {};
    }
};
}

TEST(NumberedFactoryPresetsTests, DistinguishesFactorySlotsAndSameNamedCustomChoices)
{
    const TestPresets ids;
    const std::string custom = "Localized name (Factory)";
    EXPECT_EQ(ids.factoryIndex(ids.factoryId(0), 2), 0);
    EXPECT_EQ(ids.factoryIndex(ids.factoryId(1), 2), 1);
    EXPECT_EQ(ids.factoryIndex(custom, 2), -1);
    EXPECT_EQ(ids.factoryIndex(ids.storedUserId(custom), 2), -1);
    const auto stored = ids.storedUserId(custom);
    EXPECT_EQ(ids.storedUserName(stored), custom);
    EXPECT_FALSE(ids.storedUserName(ids.factoryId(1)).has_value());
}

TEST(NumberedFactoryPresetsTests, RejectsInvalidFactorySlots)
{
    const TestPresets ids;
    EXPECT_EQ(ids.factoryIndex("factory/example/", 2), -1);
    EXPECT_EQ(ids.factoryIndex("factory/example/-1", 2), -1);
    EXPECT_EQ(ids.factoryIndex("factory/example/1extra", 2), -1);
    EXPECT_EQ(ids.factoryIndex("factory/example/01", 2), -1);
    EXPECT_EQ(ids.factoryIndex("factory/other/1", 2), -1);
    EXPECT_EQ(ids.factoryIndex(ids.factoryId(2), 2), -1);
}

TEST(NumberedFactoryPresetsTests, RestoresOriginalFactoryFirstWithoutGuessingDuplicates)
{
    const TestPresets ids;
    EXPECT_EQ(ids.resolveLegacyId("Factory", true), ids.factoryId(1));
    EXPECT_EQ(ids.resolveLegacyId("Factory", false), ids.factoryId(1));
    EXPECT_TRUE(ids.resolveLegacyId("Repeated", true).empty());
    EXPECT_TRUE(ids.resolveLegacyId("Repeated", false).empty());
    EXPECT_EQ(ids.resolveLegacyId("Alternate", true), "Alternate");
    EXPECT_EQ(ids.resolveLegacyId("Alternate", false), ids.factoryId(1));
    EXPECT_EQ(ids.resolveLegacyId("Alternate repeated", true), "Alternate repeated");
    EXPECT_TRUE(ids.resolveLegacyId("Alternate repeated", false).empty());
    EXPECT_EQ(ids.resolveLegacyId("Custom", true), "Custom");
    EXPECT_TRUE(ids.resolveLegacyId("Unknown", false).empty());
}

TEST(NumberedFactoryPresetsTests, DeletingCustomPreservesLegacyFactoryChoice)
{
    const TestPresets ids;
    EXPECT_EQ(ids.lastUsedIdAfterDeletingUser("Factory", "Factory"), ids.factoryId(1));
    EXPECT_FALSE(ids.lastUsedIdAfterDeletingUser("Repeated", "Repeated").has_value());
    EXPECT_EQ(ids.lastUsedIdAfterDeletingUser("Alternate", "Alternate"), std::string());
    EXPECT_EQ(ids.lastUsedIdAfterDeletingUser("Custom", "Custom"), std::string());
    EXPECT_EQ(ids.lastUsedIdAfterDeletingUser(ids.storedUserId("Factory"), "Factory"), std::string());
    EXPECT_FALSE(ids.lastUsedIdAfterDeletingUser(ids.factoryId(1), "Factory").has_value());
    EXPECT_FALSE(ids.lastUsedIdAfterDeletingUser("Different", "Custom").has_value());
}
}
