"""MCP tools for controlling a local Audacity instance."""

from __future__ import annotations

import json
import math
import os
import re
from pathlib import Path
from typing import Annotated, Any, Literal

from mcp.server.fastmcp import FastMCP
from pydantic import Field

from .paths import PathPolicy
from .pipe import (
    AudacityPipeClient,
    build_effect_command,
    load_effect_allowlist,
    quote_value,
)


mcp = FastMCP("audacity_mcp")
_pipe = AudacityPipeClient()
_paths = PathPolicy.from_environment()
_allowed_effect_ids = load_effect_allowlist(
    os.environ.get("AUDACITY_MCP_ALLOWED_EFFECT_IDS")
)
_SAFE_COMMAND_NAME = re.compile(r"^[A-Za-z0-9_.:-]{1,160}$")


def _result(operation: str, command: str, response: str) -> dict[str, Any]:
    status_match = re.search(
        r"(?:^|\r?\n)(BatchCommand finished: [^\r\n]*)\s*$", response
    )
    status = status_match.group(1).strip() if status_match else None
    payload = (
        response[: status_match.start()].strip() if status_match else response.strip()
    )
    try:
        parsed_response: Any = json.loads(payload) if payload else None
    except json.JSONDecodeError:
        parsed_response = payload
    return {
        "operation": operation,
        "command": command,
        "audacity_response": parsed_response,
        "status": status,
    }


def _run(operation: str, command: str) -> dict[str, Any]:
    return _result(operation, command, _pipe.send_command(command))


def _output_path(filename: str, confirm_overwrite: bool) -> Path:
    path = _paths.resolve(filename, must_exist=False)
    if path.exists() and not confirm_overwrite:
        raise ValueError(
            f"{path} already exists. Set confirm_overwrite=true to replace it."
        )
    return path


@mcp.tool(
    name="audacity_get_info",
    annotations={
        "title": "Get Audacity Project Information",
        "readOnlyHint": True,
        "destructiveHint": False,
        "idempotentHint": True,
        "openWorldHint": False,
    },
)
def audacity_get_info(
    info_type: Literal[
        "Tracks", "Selection", "Clips", "Labels", "Envelopes", "Menus", "Commands"
    ] = "Tracks",
) -> dict[str, Any]:
    """Read track, selection, clip, label, menu, or available command metadata."""
    command = f"GetInfo: Type={info_type} Format=JSON"
    return _run("get_info", command)


@mcp.tool(
    name="audacity_list_available_commands",
    annotations={
        "title": "List Audacity Effects and Commands",
        "readOnlyHint": True,
        "destructiveHint": False,
        "idempotentHint": True,
        "openWorldHint": False,
    },
)
def audacity_list_available_commands(
    limit: Annotated[int, Field(ge=1, le=100, description="Maximum entries to return")] = 50,
    offset: Annotated[int, Field(ge=0, description="Number of entries to skip")] = 0,
) -> dict[str, Any]:
    """List installed effect and Audacity-command identifiers accepted by scripting."""
    command = "GetInfo: Type=Commands Format=JSON"
    result = _run("list_available_commands", command)
    items = result["audacity_response"]
    if not isinstance(items, list):
        return result
    selected = items[offset : offset + limit]
    result["audacity_response"] = {
        "total_count": len(items),
        "count": len(selected),
        "offset": offset,
        "items": selected,
        "has_more": offset + len(selected) < len(items),
        "next_offset": offset + len(selected)
        if offset + len(selected) < len(items)
        else None,
    }
    return result


@mcp.tool(
    name="audacity_get_command_help",
    annotations={
        "title": "Get Audacity Command Help",
        "readOnlyHint": True,
        "destructiveHint": False,
        "idempotentHint": True,
        "openWorldHint": False,
    },
)
def audacity_get_command_help(
    command_name: Annotated[
        str,
        Field(min_length=1, max_length=160, description="Command or effect identifier"),
    ],
) -> dict[str, Any]:
    """Get JSON parameter definitions for an Audacity command or effect identifier."""
    if not _SAFE_COMMAND_NAME.fullmatch(command_name):
        raise ValueError("Command names may contain only letters, digits, dot, underscore, colon, and hyphen")
    command = f"Help: Command={quote_value(command_name)} Format=JSON"
    return _run("get_command_help", command)


@mcp.tool(
    name="audacity_import_audio",
    annotations={
        "title": "Import Audio into the Active Project",
        "readOnlyHint": False,
        "destructiveHint": False,
        "idempotentHint": False,
        "openWorldHint": False,
    },
)
def audacity_import_audio(
    filename: Annotated[str, Field(min_length=1, description="Existing audio file within an allowed directory")],
) -> dict[str, Any]:
    """Import an audio file as tracks into Audacity's active project."""
    path = _paths.resolve(filename, must_exist=True)
    command = f"Import2: Filename={quote_value(str(path))}"
    return _run("import_audio", command)


@mcp.tool(
    name="audacity_open_project",
    annotations={
        "title": "Open an Audacity Project",
        "readOnlyHint": False,
        "destructiveHint": True,
        "idempotentHint": False,
        "openWorldHint": False,
    },
)
def audacity_open_project(
    filename: Annotated[str, Field(min_length=1, description="Existing project file within an allowed directory")],
    confirm: Annotated[bool, Field(description="Set true to confirm switching the active project")],
) -> dict[str, Any]:
    """Open a project file; explicit confirmation is required because the active project changes."""
    if not confirm:
        raise ValueError("Opening a project changes the active project; call again with confirm=true")
    path = _paths.resolve(filename, must_exist=True)
    command = f"OpenProject2: Filename={quote_value(str(path))}"
    return _run("open_project", command)


@mcp.tool(
    name="audacity_save_project",
    annotations={
        "title": "Save the Active Audacity Project",
        "readOnlyHint": False,
        "destructiveHint": True,
        "idempotentHint": False,
        "openWorldHint": False,
    },
)
def audacity_save_project(
    filename: Annotated[str, Field(min_length=1, description="New project file within an allowed directory")],
) -> dict[str, Any]:
    """Save the active project to a new path; existing project files cannot be replaced."""
    path = _paths.resolve(filename, must_exist=False)
    if path.exists():
        raise ValueError(
            "Audacity cannot replace an existing project file with SaveProject2; "
            "choose a new filename."
        )
    command = f"SaveProject2: Filename={quote_value(str(path))}"
    return _run("save_project", command)


@mcp.tool(
    name="audacity_select",
    annotations={
        "title": "Select Audio Range or Tracks",
        "readOnlyHint": False,
        "destructiveHint": False,
        "idempotentHint": True,
        "openWorldHint": False,
    },
)
def audacity_select(
    start_seconds: Annotated[float | None, Field(ge=0, description="Inclusive range start in seconds")] = None,
    end_seconds: Annotated[float | None, Field(ge=0, description="Exclusive range end in seconds")] = None,
    first_track: Annotated[int | None, Field(ge=0, le=100, description="Zero-based first track index")] = None,
    track_count: Annotated[int | None, Field(ge=1, le=100, description="Number of consecutive tracks")] = None,
) -> dict[str, Any]:
    """Set the time selection, track selection, or both in the active project."""
    has_time = start_seconds is not None or end_seconds is not None
    has_tracks = first_track is not None or track_count is not None
    if not has_time and not has_tracks:
        raise ValueError("Specify a time range, a track range, or both")
    if (start_seconds is None) != (end_seconds is None):
        raise ValueError("Both start_seconds and end_seconds must be provided")
    if start_seconds is not None and end_seconds is not None:
        if not math.isfinite(start_seconds) or not math.isfinite(end_seconds) or end_seconds <= start_seconds:
            raise ValueError("The time range must be finite and end_seconds must be greater than start_seconds")
    if (first_track is None) != (track_count is None):
        raise ValueError("Both first_track and track_count must be provided")

    results = []
    if has_time:
        command = f"SelectTime: Start={start_seconds} End={end_seconds}"
        results.append(_run("select_time", command))
    if has_tracks:
        command = f"Select: Track={first_track} TrackCount={track_count}"
        results.append(_run("select_tracks", command))
    if len(results) == 1:
        return results[0]
    return {"operation": "select", "results": results}


@mcp.tool(
    name="audacity_export_audio",
    annotations={
        "title": "Export Selected Audio",
        "readOnlyHint": False,
        "destructiveHint": True,
        "idempotentHint": False,
        "openWorldHint": False,
    },
)
def audacity_export_audio(
    filename: Annotated[str, Field(min_length=1, description="Destination audio file within an allowed directory")],
    channels: Annotated[int, Field(ge=1, le=32, description="Number of exported channels; use 1 for mono")]=2,
    start_seconds: Annotated[float | None, Field(ge=0, description="Optional start of the export range")]=None,
    end_seconds: Annotated[float | None, Field(ge=0, description="Optional end of the export range")]=None,
    confirm_overwrite: Annotated[bool, Field(description="Set true only when replacing an existing file")]=False,
) -> dict[str, Any]:
    """Export the current selection, or select a time range first; channels=1 exports mono."""
    path = _output_path(filename, confirm_overwrite)
    if (start_seconds is None) != (end_seconds is None):
        raise ValueError("Both start_seconds and end_seconds must be provided")
    if start_seconds is not None and end_seconds is not None:
        if not math.isfinite(start_seconds) or not math.isfinite(end_seconds) or end_seconds <= start_seconds:
            raise ValueError("The export range must be finite and end_seconds greater than start_seconds")
        selection = f"SelectTime: Start={start_seconds} End={end_seconds}"
        selection_result = _run("select_export_range", selection)
        selection_response = selection_result["audacity_response"]
        if selection_result["status"] != "BatchCommand finished: OK":
            raise RuntimeError(
                "Audacity failed to select the export range "
                f"(status={selection_result['status']!r}; "
                f"response={selection_response!r})"
            )

    command = (
        f"Export2: Filename={quote_value(str(path))} NumChannels={channels}"
    )
    return _run("export_audio", command)


@mcp.tool(
    name="audacity_apply_effect",
    annotations={
        "title": "Apply an Audacity Effect",
        "readOnlyHint": False,
        "destructiveHint": True,
        "idempotentHint": False,
        "openWorldHint": False,
    },
)
def audacity_apply_effect(
    effect_id: Annotated[
        str,
        Field(min_length=1, max_length=160, description="Effect ID from audacity_list_available_commands"),
    ],
    parameters: Annotated[
        dict[str, str | int | float | bool] | None,
        Field(description="Effect parameter names and scalar values; consult audacity_get_command_help"),
    ] = None,
    confirm: Annotated[bool, Field(description="Set true to authorize the audio modification")]=False,
) -> dict[str, Any]:
    """Apply an installed effect using its scripting ID; explicit confirmation is required."""
    if not confirm:
        raise ValueError("Applying an effect modifies audio; call again with confirm=true")
    if effect_id not in _allowed_effect_ids:
        raise ValueError(
            "This effect ID is not allowlisted. Add it to the server's "
            "AUDACITY_MCP_ALLOWED_EFFECT_IDS environment variable and restart the server."
        )
    command = build_effect_command(effect_id, parameters)
    return _run("apply_effect", command)


@mcp.tool(
    name="audacity_downmix_to_mono",
    annotations={
        "title": "Downmix Selected Stereo Audio to Mono",
        "readOnlyHint": False,
        "destructiveHint": True,
        "idempotentHint": False,
        "openWorldHint": False,
    },
)
def audacity_downmix_to_mono(
    confirm: Annotated[bool, Field(description="Set true to authorize the destructive downmix")],
) -> dict[str, Any]:
    """Apply Audacity's built-in StereoToMono effect to the currently selected audio."""
    if not confirm:
        raise ValueError("Downmixing modifies the selected audio; call again with confirm=true")
    command = build_effect_command("StereoToMono")
    return _run("downmix_to_mono", command)


def main() -> None:
    """Run the MCP server over stdio."""
    mcp.run()