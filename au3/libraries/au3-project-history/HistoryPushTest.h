/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <string_view>

/**
 * @brief When `XMLWriter::WritesFor<HistoryPushTest>()`, leave out
 * 1. pending, uncommitted items, such as a clip being recorded,
 * 2. properties that don't justify a new undo step, such as view scroll state.
 *
 * In principle, everything that is saved in the project file must come with a `modifyState` or `pushHistoryState` call
 * each time it gets changed. The two above are the exceptions.
 *
 * 1. Start a recording. The recording clip grows. Change e.g. its title. This adds a "Changed clip title" undo item.
 * Then stop the recording. This adds a "Record" undo item. Press Ctrl+Z: the clip disappears, but you still have a history
 * item that refers to it.
 *
 * 2. Take view scrolls. They change fast meanwhile `modifyState` is a relatively expensive call, so it's not an option.
 * Instead, use this flag to exclude them from the history push test.
 */
struct HistoryPushTest
{
    static constexpr std::string_view Name = "historyPushTest";
};
