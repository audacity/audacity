/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <charconv>
#include <cstddef>
#include <optional>
#include <string>
#include <string_view>

class Effect;

namespace au::effects::reverb_presets {
// Custom preset names cannot contain '/' and are stored as single group names.
inline constexpr std::string_view FACTORY_PREFIX = "factory/reverb/";
inline constexpr std::string_view USER_PREFIX = "user/reverb/";

bool isBuiltin(const ::Effect& effect);

inline std::string factoryId(std::size_t index)
{
    return std::string(FACTORY_PREFIX) + std::to_string(index);
}

inline bool isFactoryId(std::string_view id)
{
    return id.starts_with(FACTORY_PREFIX);
}

inline std::optional<int> factoryIndex(std::string_view id, std::size_t count)
{
    if (!isFactoryId(id)) {
        return {};
    }

    id.remove_prefix(FACTORY_PREFIX.size());
    if (id.empty() || id.front() < '0' || id.front() > '9') {
        return {};
    }

    int index = 0;
    const auto end = id.data() + id.size();
    const auto [ptr, error] = std::from_chars(id.data(), end, index);
    if (error != std::errc{} || ptr != end || static_cast<std::size_t>(index) >= count) {
        return {};
    }

    return index;
}

// Tag persisted user choices too, so a deleted custom preset cannot be mistaken for a legacy factory ID.
inline std::string storedUserId(std::string_view name)
{
    return std::string(USER_PREFIX) + std::string(name);
}

inline std::optional<std::string_view> storedUserName(std::string_view id)
{
    if (!id.starts_with(USER_PREFIX)) {
        return {};
    }

    return id.substr(USER_PREFIX.size());
}
}
