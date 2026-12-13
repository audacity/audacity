"""Small JSONC reader used by the Audacity MCP setup scripts."""

from __future__ import annotations

import json
import sys
from pathlib import Path
from typing import Any


def _strip_comments(text: str) -> str:
    result = []
    index = 0
    in_string = False
    escaped = False

    while index < len(text):
        character = text[index]
        if in_string:
            result.append(character)
            if escaped:
                escaped = False
            elif character == "\\":
                escaped = True
            elif character == '"':
                in_string = False
            index += 1
            continue

        if character == '"':
            in_string = True
            result.append(character)
            index += 1
        elif character == "/" and text[index : index + 2] == "//":
            comment_start = index
            index += 2
            while index < len(text) and text[index] not in "\r\n":
                index += 1
            result.append(" " * (index - comment_start))
        elif character == "/" and text[index : index + 2] == "/*":
            comment_start = index
            index += 2
            result.append("  ")
            while index < len(text) and text[index : index + 2] != "*/":
                if text[index] in "\r\n":
                    result.append(text[index])
                else:
                    result.append(" ")
                index += 1
            if index >= len(text):
                raise json.JSONDecodeError(
                    "Unterminated block comment", text, comment_start
                )
            index += 2
            result.append("  ")
        else:
            result.append(character)
            index += 1

    return "".join(result)


def _strip_trailing_commas(text: str) -> str:
    result = []
    index = 0
    in_string = False
    escaped = False

    while index < len(text):
        character = text[index]
        if in_string:
            result.append(character)
            if escaped:
                escaped = False
            elif character == "\\":
                escaped = True
            elif character == '"':
                in_string = False
            index += 1
            continue

        if character == '"':
            in_string = True
            result.append(character)
        elif character == ",":
            next_index = index + 1
            while next_index < len(text) and text[next_index].isspace():
                next_index += 1
            previous_index = index - 1
            while previous_index >= 0 and text[previous_index].isspace():
                previous_index -= 1
            has_previous_value = (
                previous_index >= 0 and text[previous_index] not in "[{,:"
            )
            is_trailing_comma = (
                next_index < len(text) and text[next_index] in "]}"
            )
            if not has_previous_value or not is_trailing_comma:
                result.append(character)
        else:
            result.append(character)
        index += 1

    return "".join(result)


def loads(text: str) -> Any:
    """Parse JSONC while leaving comment-like text inside strings untouched."""
    if text.startswith("\ufeff"):
        text = text[1:]
    return json.loads(_strip_trailing_commas(_strip_comments(text)))


if __name__ == "__main__":
    try:
        config = loads(Path(sys.argv[1]).read_text(encoding="utf-8-sig"))
    except (IndexError, OSError, json.JSONDecodeError) as error:
        print(f"Could not read valid JSONC: {error}", file=sys.stderr)
        raise SystemExit(1)
    print(json.dumps(config, ensure_ascii=True))