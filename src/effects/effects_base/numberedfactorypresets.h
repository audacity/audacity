/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <cstddef>
#include <optional>
#include <string>
#include <string_view>

namespace au::effects {
// Opt in only for effects whose factory slots are stable across releases.
// A custom preset is a single group name and cannot contain '/'.
class NumberedFactoryPresets
{
public:
    explicit NumberedFactoryPresets(const std::string& key)
        : m_factoryPrefix("factory/" + key + "/"), m_userPrefix("user/" + key + "/") {}

    virtual ~NumberedFactoryPresets() = default;
    virtual std::string factorySourceName(std::size_t index) const = 0;
    // Original spellings retain the old factory-first lookup. Alternate
    // spellings are only considered if that lookup did not select a preset.
    enum class LegacySpelling { Original, Alternate };

    struct LegacyMatch {
        int index = -1;
        bool ambiguous = false;

        bool matched() const { return index >= 0 || ambiguous; }
    };

    virtual LegacyMatch matchLegacyFactoryPreset(const std::string& name, LegacySpelling spelling) const = 0;

    std::string resolveLegacyId(const std::string& name, bool hasUserPreset) const
    {
        auto match = matchLegacyFactoryPreset(name, LegacySpelling::Original);
        if (!match.matched()) {
            if (hasUserPreset) {
                return name;
            }
            match = matchLegacyFactoryPreset(name, LegacySpelling::Alternate);
        }
        return match.index >= 0 ? factoryId(match.index) : std::string();
    }

    // nullopt leaves the saved setting intact; an empty string clears it.
    std::optional<std::string> lastUsedIdAfterDeletingUser(const std::string& stored, const std::string& name) const
    {
        if (stored == storedUserId(name)) {
            return std::string();
        }
        if (stored != name) {
            return {};
        }

        const auto factory = matchLegacyFactoryPreset(name, LegacySpelling::Original);
        if (factory.index >= 0) {
            return factoryId(factory.index);
        }
        if (factory.ambiguous) {
            return {};
        }
        return std::string();
    }

    std::string factoryId(std::size_t index) const
    {
        return m_factoryPrefix + std::to_string(index);
    }

    int factoryIndex(std::string_view id, std::size_t count) const
    {
        if (id.starts_with(m_factoryPrefix)) {
            for (std::size_t i = 0; i < count; ++i) {
                if (factoryId(i) == id) {
                    return static_cast<int>(i);
                }
            }
        }
        return -1;
    }

    std::string storedUserId(const std::string& name) const
    {
        return m_userPrefix + name;
    }

    std::optional<std::string_view> storedUserName(std::string_view id) const
    {
        if (!id.starts_with(m_userPrefix)) {
            return {};
        }
        return id.substr(m_userPrefix.size());
    }

private:
    const std::string m_factoryPrefix;
    const std::string m_userPrefix;
};
}
