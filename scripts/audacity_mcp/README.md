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

### Windows setup for an AI agent

For GitHub Copilot in VS Code, an agent can install and configure this server by running the PowerShell script from the repository root:

```powershell
powershell -ExecutionPolicy Bypass -File .\scripts\audacity_mcp\setup_agent.ps1
```

The script requires Python 3.10 or later. It installs the server into `%LOCALAPPDATA%\AudacityMCP` and adds an `audacity` stdio server entry to `%APPDATA%\Code\User\mcp.json`, preserving other configured servers. If that entry already points elsewhere, the script stops unless `-ReplaceExistingServer` is explicitly supplied; an existing config file is backed up before it is changed. To target a different MCP config file, pass `-ConfigPath 'C:\path\to\mcp.json'`.

The script does not change Audacity preferences: enable `mod-script-pipe` under **Edit → Preferences → Modules** and restart Audacity. Restart VS Code after the script completes. By default, file operations remain limited to the current user's home directory; see the security notes before granting access to additional folders.

### Linux and macOS setup for an AI agent

For GitHub Copilot in VS Code, run the Bash script from the repository root:

```sh
bash ./scripts/audacity_mcp/setup_agent.sh
```

The script requires Python 3.10 or later. It installs the server into `~/.local/share/audacity-mcp` on Linux (or `$XDG_DATA_HOME/audacity-mcp` when set), and into `~/Library/Application Support/AudacityMCP` on macOS. It adds an `audacity` stdio server entry to VS Code's user `mcp.json`, preserving other configured servers. The default configuration path is `~/.config/Code/User/mcp.json` on Linux (or `$XDG_CONFIG_HOME/Code/User/mcp.json` when set), and `~/Library/Application Support/Code/User/mcp.json` on macOS.

If an `audacity` entry already exists with a different configuration, the script stops unless `--replace-existing-server` is explicitly supplied; an existing config file is backed up before changes. Use `--install-dir PATH` or `--config PATH` to select custom locations. The script does not change Audacity preferences: enable `mod-script-pipe` under **Edit → Preferences → Modules** (on macOS, **Audacity → Preferences → Modules**) and restart Audacity. Restart VS Code after setup. By default, file operations remain limited to the current user's home directory; see the security notes before granting access to additional folders.

## Tools

- `audacity_get_info`: query tracks, selection, clips, labels, menus, envelopes, or commands.
- `audacity_list_available_commands`: list installed effect/command identifiers with pagination. `audacity_get_command_help` returns the parameters for an identifier.
- `audacity_import_audio`, `audacity_open_project`, and `audacity_save_project`: import audio or manage project files.
- `audacity_select`: select a time range, tracks, or both. Track indexes are zero-based and follow `audacity_get_info` track order.
- `audacity_export_audio`: export the current time selection, optionally selecting a time range first. Use `channels=1` for mono export; export is not the same as the destructive downmix effect.
- `audacity_apply_effect`: run an installed effect by its scripting ID and optional scalar parameters.
- `audacity_downmix_to_mono`: apply Audacity's `StereoToMono` effect to selected audio.

Opening a project and applying effects/downmix require `confirm=true`. Exporting over an existing file requires `confirm_overwrite=true`. `audacity_save_project` only accepts a new project path; replacement of an existing project file is rejected because the tool cannot safely distinguish the active project's own file from another project's file. Save an existing active project through Audacity. Export without an explicit time range uses Audacity's current time selection.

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

To run the optional Windows integration test, start Audacity as the same user with `mod-script-pipe` enabled and a disposable project open. Do not use a project with unsaved work or redo history that must be preserved: `NewMonoTrack:` can discard redo states even though the test later undoes the track.

```powershell
$env:PYTHONPATH = "scripts/audacity_mcp/src"
$env:AUDACITY_MCP_RUN_INTEGRATION_TESTS = "1"
$env:AUDACITY_MCP_TEST_DISPOSABLE_PROJECT = "1"
py -m unittest discover -s scripts/audacity_mcp/tests -p "test_windows_integration.py" -v
```

The integration tests communicate with Audacity through its real Windows named pipes. They check the track JSON response and verify that `NewMonoTrack:` adds one track; the added track is undone after the test. They are skipped unless run on Windows with both integration-test variables set and a disposable project open.
