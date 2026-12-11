/*  SPDX-License-Identifier: GPL-2.0-or-later */
#pragma once

#include <string_view>

//! For XMLWriter::WriteFor: the project as the undo history has it, without what a recording in progress adds
struct History
{
    static constexpr std::string_view Name = "history";
};
