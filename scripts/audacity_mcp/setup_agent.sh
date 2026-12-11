#!/usr/bin/env bash

set -euo pipefail

usage() {
    cat <<'EOF'
Usage: setup_agent.sh [--install-dir PATH] [--config PATH] [--replace-existing-server]

Install Audacity MCP in a Python virtual environment and configure it for VS Code.

Options:
  --install-dir PATH             Override the virtual environment directory.
  --config PATH                  Override the VS Code mcp.json path.
  --replace-existing-server      Replace an existing server named "audacity".
  -h, --help                     Show this help.
EOF
}

die() {
    printf 'Error: %s\n' "$1" >&2
    exit 1
}

: "${HOME:?HOME must be set for the current user}"

case "$(uname -s)" in
    Linux*)
        DEFAULT_INSTALL_DIR="${XDG_DATA_HOME:-$HOME/.local/share}/audacity-mcp"
        DEFAULT_CONFIG_PATH="${XDG_CONFIG_HOME:-$HOME/.config}/Code/User/mcp.json"
        ;;
    Darwin*)
        DEFAULT_INSTALL_DIR="$HOME/Library/Application Support/AudacityMCP"
        DEFAULT_CONFIG_PATH="$HOME/Library/Application Support/Code/User/mcp.json"
        ;;
    *)
        die 'This script supports Linux and macOS only.'
        ;;
esac

INSTALL_DIR="${AUDACITY_MCP_INSTALL_DIR:-$DEFAULT_INSTALL_DIR}"
CONFIG_PATH="${AUDACITY_MCP_CONFIG_PATH:-$DEFAULT_CONFIG_PATH}"
REPLACE_EXISTING_SERVER=0

while (($# > 0)); do
    case "$1" in
        --install-dir)
            [[ $# -ge 2 ]] || die '--install-dir requires a path.'
            INSTALL_DIR="$2"
            shift 2
            ;;
        --config)
            [[ $# -ge 2 ]] || die '--config requires a path.'
            CONFIG_PATH="$2"
            shift 2
            ;;
        --replace-existing-server)
            REPLACE_EXISTING_SERVER=1
            shift
            ;;
        -h|--help)
            usage
            exit 0
            ;;
        *)
            die "Unknown option: $1"
            ;;
    esac
done

absolute_path() {
    case "$1" in
        /*) printf '%s\n' "$1" ;;
        *) printf '%s/%s\n' "$PWD" "$1" ;;
    esac
}

INSTALL_DIR="$(absolute_path "$INSTALL_DIR")"
CONFIG_PATH="$(absolute_path "$CONFIG_PATH")"

PYTHON="$(command -v python3 || true)"
[[ -n "$PYTHON" ]] || die 'Python 3.10 or later is required; install python3 and run this script again.'
if ! "$PYTHON" -c 'import sys; raise SystemExit(sys.version_info < (3, 10))'; then
    PYTHON_VERSION="$("$PYTHON" -c 'import sys; print("%d.%d" % sys.version_info[:2])' 2>/dev/null || true)"
    die "Python 3.10 or later is required; found ${PYTHON_VERSION:-an unsupported Python version}."
fi

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
VENV_PYTHON="$INSTALL_DIR/bin/python"
SERVER_COMMAND="$INSTALL_DIR/bin/audacity-mcp"

configure_vscode() {
    "$PYTHON" - "$CONFIG_PATH" "$SERVER_COMMAND" "$REPLACE_EXISTING_SERVER" "$1" "$SCRIPT_DIR" <<'PY'
import json
import os
import shutil
import stat
import sys
import tempfile
from datetime import datetime

config_path, server_command, replace_existing, mode, script_dir = sys.argv[1:]
replace_existing = replace_existing == "1"
sys.path.insert(0, script_dir)
from jsonc import loads as load_jsonc


def load_config():
    if not os.path.exists(config_path):
        config = {}
        exists = False
    else:
        try:
            with open(config_path, encoding="utf-8") as config_file:
                config = load_jsonc(config_file.read())
        except (OSError, json.JSONDecodeError) as error:
            raise SystemExit(
                f"Could not read valid JSON or JSONC from '{config_path}'; the file was not changed: {error}"
            )
        exists = True

    if not isinstance(config, dict):
        raise SystemExit(
            f"The MCP configuration at '{config_path}' must contain a JSON object; the file was not changed."
        )

    servers = config.setdefault("servers", {})
    if not isinstance(servers, dict):
        raise SystemExit(
            f"The 'servers' value in '{config_path}' must be a JSON object; the file was not changed."
        )
    return config, servers, exists


def validate_existing_server(servers):
    if "audacity" not in servers:
        return False

    existing = servers["audacity"]
    same_server = (
        isinstance(existing, dict)
        and existing.get("command") == server_command
        and existing.get("type") == "stdio"
    )
    if not same_server and not replace_existing:
        raise SystemExit(
            "An MCP server named 'audacity' already exists with a different configuration. "
            "Use --replace-existing-server to replace it; the current file will be backed up."
        )
    return same_server


config, servers, config_exists = load_config()
same_server = validate_existing_server(servers)
if mode == "check":
    raise SystemExit(0)
if mode != "write":
    raise SystemExit(f"Unknown configuration operation: {mode}")
if same_server:
    print(f"Audacity MCP is installed and already configured in '{config_path}'.")
    raise SystemExit(0)

servers["audacity"] = {
    "type": "stdio",
    "command": server_command,
    "args": [],
}
config_directory = os.path.dirname(config_path)
os.makedirs(config_directory, exist_ok=True)
temporary_path = None
try:
    descriptor, temporary_path = tempfile.mkstemp(
        prefix=".mcp.json.", dir=config_directory, text=True
    )
    with os.fdopen(descriptor, "w", encoding="utf-8") as config_file:
        json.dump(config, config_file, indent=2, ensure_ascii=False)
        config_file.write("\n")

    if config_exists:
        os.chmod(temporary_path, stat.S_IMODE(os.stat(config_path).st_mode))
        timestamp = datetime.now().strftime("%Y%m%d-%H%M%S")
        backup_path = f"{config_path}.bak-{timestamp}-{os.getpid()}"
        suffix = 1
        while os.path.exists(backup_path):
            backup_path = f"{config_path}.bak-{timestamp}-{os.getpid()}-{suffix}"
            suffix += 1
        shutil.copy2(config_path, backup_path)
        print(f"Existing MCP configuration backed up to '{backup_path}'.")

    os.replace(temporary_path, config_path)
    temporary_path = None
except OSError as error:
    raise SystemExit(f"Could not update MCP configuration '{config_path}': {error}")
finally:
    if temporary_path and os.path.exists(temporary_path):
        os.unlink(temporary_path)

print(f"Audacity MCP is installed and configured in '{config_path}'.")
PY
}

# Check for malformed config or a server-name collision before installing anything.
configure_vscode check

if [[ -e "$INSTALL_DIR" ]]; then
    [[ -f "$VENV_PYTHON" ]] || die "The install directory '$INSTALL_DIR' already exists but is not an Audacity MCP virtual environment. Choose another --install-dir."
else
    "$PYTHON" -m venv "$INSTALL_DIR" || die 'Creating the Python virtual environment failed.'
fi

"$VENV_PYTHON" -m pip install "$SCRIPT_DIR" || die 'Installing the Audacity MCP server failed.'
[[ -x "$SERVER_COMMAND" ]] || die "The installation completed but the server executable was not found at '$SERVER_COMMAND'."

configure_vscode write

printf '%s\n' 'Restart VS Code to load the MCP server.'
printf '%s\n' 'In Audacity, enable mod-script-pipe in Preferences > Modules and restart Audacity if you have not already done so.'
printf '%s\n' "By default, file operations are limited to '$HOME'; review the README before expanding access."