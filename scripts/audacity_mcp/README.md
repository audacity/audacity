# Audacity MCP server

A local Model Context Protocol server that controls the active Audacity project through the existing `mod-script-pipe` interface. It uses MCP `stdio` transport and does not open a network listener.

## Requirements

- Audacity with the `mod-script-pipe` module available.
- Python 3.10 or later.
- Windows, Linux, or macOS. Windows uses Audacity's named pipes; Linux and macOS use POSIX FIFOs.

## Setup

1. In Audacity, open **Edit → Preferences → Modules** (on macOS, **Audacity → Preferences → Modules**), set `mod-script-pipe` to **Enabled**, and restart Audacity.
2. Install the server in a virtual environment:

   Linux/macOS:

   ```sh
   python3 -m venv .venv
   . .venv/bin/activate
   python -m pip install -e /path/to/audacity/scripts/audacity_mcp
   ```

   Windows PowerShell:

   ```powershell
   py -m venv .venv
   .\.venv\Scripts\Activate.ps1
   python -m pip install -e C:\path\to\audacity\scripts\audacity_mcp
   ```

3. Configure the MCP client to launch `audacity-mcp` as a `stdio` server. For clients that accept command and environment configuration, use:

   ```json
   {
     "mcpServers": {
       "audacity": {
         "command": "/path/to/venv/bin/audacity-mcp",
         "env": {
          "AUDACITY_MCP_ALLOWED_PATHS": "/home/your-user/Music:/home/your-user/Projects",
          "AUDACITY_MCP_ALLOWED_EFFECT_IDS": "Amplify,NoiseReduction,Normalize"
         }
       }
     }
   }
   ```

   On Windows, use the installed executable under `Scripts`, for example `C:\\path\\to\\venv\\Scripts\\audacity-mcp.exe`, and separate `AUDACITY_MCP_ALLOWED_PATHS` entries with semicolons, for example `C:\\Users\\you\\Music;D:\\Projects`. On Linux/macOS the list is colon-separated. If unset, file operations are limited to the current user's home directory. Every input and output path is resolved and checked against these roots; output directories must already exist.

4. Ensure the MCP client launches the server as the same operating-system user that runs Audacity. On Windows the client connects to `\\.\pipe\ToSrvPipe` and `\\.\pipe\FromSrvPipe`; on Linux/macOS the pipe files are `/tmp/audacity_script_pipe.{to,from}.<uid>`.

## Tools

- `audacity_get_info`: query tracks, selection, clips, labels, menus, envelopes, or commands.
- `audacity_list_available_commands`: list installed effect/command identifiers with pagination. `audacity_get_command_help` returns the parameters for an identifier.
- `audacity_import_audio`, `audacity_open_project`, and `audacity_save_project`: import audio or manage project files.
- `audacity_select`: select a time range, tracks, or both. Track indexes are zero-based and follow `audacity_get_info` track order.
- `audacity_export_audio`: export the current time selection, optionally selecting a time range first. Use `channels=1` for mono export; export is not the same as the destructive downmix effect.
- `audacity_apply_effect`: run an installed effect by its scripting ID and optional scalar parameters.
- `audacity_downmix_to_mono`: apply Audacity's `StereoToMono` effect to selected audio.

Opening a project and applying effects/downmix require `confirm=true`. Saving or exporting over an existing file requires `confirm_overwrite=true`. Export without an explicit time range uses Audacity's current time selection.

## Security notes

- Do not expose this server or `mod-script-pipe` over a network. Keep the MCP connection on local `stdio`.
- The server intentionally does not expose a tool for sending arbitrary Audacity command text.
- File access defaults to the user's home directory and can be narrowed or extended with `AUDACITY_MCP_ALLOWED_PATHS`.
- `audacity_apply_effect` only runs IDs explicitly listed in `AUDACITY_MCP_ALLOWED_EFFECT_IDS`; the variable is a comma-separated allowlist and is empty by default. Review IDs using `audacity_list_available_commands` before adding them. The dedicated `StereoToMono` tool remains available with its own confirmation.
- The pipe client validates FIFO ownership on Linux/macOS and uses Audacity's local named pipes on Windows; commands are serialized on all platforms. Audacity's own warning still applies: enabling `mod-script-pipe` allows another local program running as your user to control the active project.

## Tests

Run the transport and path-policy unit tests from the repository root. On Windows PowerShell, set `PYTHONPATH` as shown:

```sh
PYTHONPATH=scripts/audacity_mcp/src python3 -m unittest discover -s scripts/audacity_mcp/tests -v
```

```powershell
$env:PYTHONPATH = "scripts/audacity_mcp/src"
py -m unittest discover -s scripts/audacity_mcp/tests -v
```

To run the optional Windows integration test, start Audacity as the same user with `mod-script-pipe` enabled, then run:

```powershell
$env:PYTHONPATH = "scripts/audacity_mcp/src"
$env:AUDACITY_MCP_RUN_INTEGRATION_TESTS = "1"
py -m unittest discover -s scripts/audacity_mcp/tests -p "test_windows_integration.py" -v
```

The test sends the read-only `GetInfo: Type=Tracks` command through Audacity's real Windows named pipes and checks the JSON response. It is skipped unless run on Windows with `AUDACITY_MCP_RUN_INTEGRATION_TESTS=1`.