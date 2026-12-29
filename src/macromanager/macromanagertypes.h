/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <map>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "framework/global/types/datetime.h"
#include "framework/global/types/translatablestring.h"
#include "framework/global/types/val.h"
#include "framework/rcommand/commandtypes.h"

namespace au::macromanager {
class MacroId
{
public:
    explicit MacroId(std::string value)
        : m_value(std::move(value)) {}

    const std::string& toString() const { return m_value; }

    bool operator==(const MacroId&) const = default;

private:
    std::string m_value;
};

struct CommandStep {
    muse::rcommand::Command command;
    muse::rcommand::Params params;

    bool operator==(const CommandStep&) const = default;
};

struct MacroReference {
    std::string name;

    bool operator==(const MacroReference&) const = default;
};

struct CustomStep {
    std::string handlerId;
    muse::Val data;

    bool operator==(const CustomStep&) const = default;
};

using MacroStep = std::variant<CommandStep, MacroReference, CustomStep>;

struct MacroMetadata {
    muse::DateTime created;
    muse::DateTime edited;
    std::string audacityVersion;
};

struct Macro {
    std::string name;
    std::vector<MacroStep> steps;
    std::optional<MacroMetadata> metadata = std::nullopt;
};

using MacroList = std::vector<Macro>;

struct TimeWidget {};

struct FileWidget {};

struct Choice {
    muse::Val value;
    muse::TranslatableString label;
};

struct ChoiceWidget {
    std::vector<Choice> choices;
};

using ArgWidget = std::variant<TimeWidget, FileWidget, ChoiceWidget>;

enum class ArgWidth {
    Full,
    Half
};

struct ArgUi {
    std::optional<ArgWidget> widget;
    ArgWidth width = ArgWidth::Full;
    std::optional<int> decimals;
};

struct CommandUi {
    std::map<std::string, ArgUi> args;
};
}
