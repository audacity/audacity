"""A serialized client for Audacity's local mod-script-pipe transport."""

from __future__ import annotations

import errno
import os
import select
import stat
import threading
import time
from pathlib import Path
from typing import Any


MAX_COMMAND_BYTES = 900
MAX_RESPONSE_BYTES = 10 * 1024 * 1024
_PARAMETER_NAME = frozenset(
    "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_"
)
_COMMAND_ID = frozenset(
    "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_.:-"
)
_WINDOWS_WRITE_PIPE = r"\\.\pipe\ToSrvPipe"
_WINDOWS_READ_PIPE = r"\\.\pipe\FromSrvPipe"
_GENERIC_READ = 0x80000000
_GENERIC_WRITE = 0x40000000


def _encode_command(command: str, *, windows: bool) -> bytes:
    terminator = "\r\n\0" if windows else "\n"
    return (command + terminator).encode("utf-8")


class _WindowsPipeApi:
    """Small ctypes wrapper around the Windows named-pipe APIs."""

    def __init__(self) -> None:
        import ctypes
        from ctypes import wintypes

        self._ctypes = ctypes
        self._wintypes = wintypes
        self._kernel32 = ctypes.WinDLL("kernel32", use_last_error=True)
        self._kernel32.WaitNamedPipeW.argtypes = [wintypes.LPCWSTR, wintypes.DWORD]
        self._kernel32.WaitNamedPipeW.restype = wintypes.BOOL
        self._kernel32.CreateFileW.argtypes = [
            wintypes.LPCWSTR,
            wintypes.DWORD,
            wintypes.DWORD,
            wintypes.LPVOID,
            wintypes.DWORD,
            wintypes.DWORD,
            wintypes.HANDLE,
        ]
        self._kernel32.CreateFileW.restype = wintypes.HANDLE
        self._kernel32.PeekNamedPipe.argtypes = [
            wintypes.HANDLE,
            wintypes.LPVOID,
            wintypes.DWORD,
            wintypes.LPVOID,
            ctypes.POINTER(wintypes.DWORD),
            wintypes.LPVOID,
        ]
        self._kernel32.PeekNamedPipe.restype = wintypes.BOOL
        self._kernel32.ReadFile.argtypes = [
            wintypes.HANDLE,
            wintypes.LPVOID,
            wintypes.DWORD,
            ctypes.POINTER(wintypes.DWORD),
            wintypes.LPVOID,
        ]
        self._kernel32.ReadFile.restype = wintypes.BOOL
        self._kernel32.WriteFile.argtypes = [
            wintypes.HANDLE,
            wintypes.LPCVOID,
            wintypes.DWORD,
            ctypes.POINTER(wintypes.DWORD),
            wintypes.LPVOID,
        ]
        self._kernel32.WriteFile.restype = wintypes.BOOL
        self._kernel32.CloseHandle.argtypes = [wintypes.HANDLE]
        self._kernel32.CloseHandle.restype = wintypes.BOOL

    def _raise_last_error(self) -> None:
        raise self._ctypes.WinError(self._ctypes.get_last_error())

    def wait_named_pipe(self, name: str, timeout_ms: int) -> None:
        if not self._kernel32.WaitNamedPipeW(name, timeout_ms):
            self._raise_last_error()

    def open_pipe(self, name: str, access: int) -> int:
        handle = self._kernel32.CreateFileW(
            name,
            access,
            0,
            None,
            3,  # OPEN_EXISTING
            0x80,  # FILE_ATTRIBUTE_NORMAL
            None,
        )
        invalid_handle = self._wintypes.HANDLE(-1).value
        if handle == invalid_handle:
            self._raise_last_error()
        return handle

    def available_bytes(self, handle: int) -> int:
        available = self._wintypes.DWORD()
        if not self._kernel32.PeekNamedPipe(
            handle, None, 0, None, self._ctypes.byref(available), None
        ):
            self._raise_last_error()
        return available.value

    def read(self, handle: int, size: int) -> bytes:
        buffer = self._ctypes.create_string_buffer(size)
        bytes_read = self._wintypes.DWORD()
        if not self._kernel32.ReadFile(
            handle, buffer, size, self._ctypes.byref(bytes_read), None
        ):
            self._raise_last_error()
        return buffer.raw[: bytes_read.value]

    def write(self, handle: int, data: bytes) -> None:
        buffer = self._ctypes.create_string_buffer(data)
        bytes_written = self._wintypes.DWORD()
        if not self._kernel32.WriteFile(
            handle,
            buffer,
            len(data),
            self._ctypes.byref(bytes_written),
            None,
        ):
            self._raise_last_error()
        if bytes_written.value != len(data):
            raise OSError("Incomplete write to Audacity's script-pipe")

    def close(self, handle: int) -> None:
        if not self._kernel32.CloseHandle(handle):
            self._raise_last_error()


class _WindowsNamedPipeTransport:
    """Connect to Audacity's Windows named pipes and poll without blocking."""

    def __init__(
        self,
        write_name: str,
        read_name: str,
        timeout: float,
        api: Any | None = None,
    ) -> None:
        self.write_name = write_name
        self.read_name = read_name
        self.timeout = timeout
        self._api = api if api is not None else _WindowsPipeApi()
        self._write_handle: int | None = None
        self._read_handle: int | None = None

    def connect(self) -> None:
        if self._write_handle is not None and self._read_handle is not None:
            return

        deadline = time.monotonic() + self.timeout
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise RuntimeError(
                    "Could not connect to Audacity's script-pipe. Check that "
                    "Audacity is running and mod-script-pipe is enabled."
                )
            wait_ms = max(1, min(int(remaining * 1000), 100))
            try:
                self._api.wait_named_pipe(self.write_name, wait_ms)
                self._write_handle = self._api.open_pipe(
                    self.write_name, _GENERIC_WRITE
                )
                self._api.wait_named_pipe(self.read_name, wait_ms)
                self._read_handle = self._api.open_pipe(
                    self.read_name, _GENERIC_READ
                )
                return
            except OSError as error:
                self.close()
                if not self._is_pipe_unavailable(error):
                    raise RuntimeError(
                        "Could not open Audacity's Windows script-pipe. "
                        "Check that mod-script-pipe is enabled."
                    ) from error
                time.sleep(min(0.05, max(0, deadline - time.monotonic())))

    @staticmethod
    def _is_pipe_unavailable(error: OSError) -> bool:
        return (
            isinstance(error, (FileNotFoundError, TimeoutError))
            or getattr(error, "winerror", None) in (2, 121, 231)
        )

    def write(self, data: bytes) -> None:
        if self._write_handle is None:
            raise RuntimeError("The Windows script-pipe is not connected")
        self._api.write(self._write_handle, data)

    def read_available(self) -> bytes | None:
        if self._read_handle is None:
            raise RuntimeError("The Windows script-pipe is not connected")
        available = self._api.available_bytes(self._read_handle)
        if available <= 0:
            return None
        return self._api.read(self._read_handle, min(available, 65536))

    def close(self) -> None:
        for attribute in ("_read_handle", "_write_handle"):
            handle = getattr(self, attribute)
            if handle is not None:
                try:
                    self._api.close(handle)
                except OSError:
                    pass
                setattr(self, attribute, None)


def quote_value(value: str) -> str:
    """Quote a script-pipe string without allowing command-line injection."""
    if any(char == '"' or ord(char) < 32 or ord(char) == 127 for char in value):
        raise ValueError("String parameters cannot contain quotes or control characters")
    return f'"{value}"'


def format_parameter_value(value: Any) -> str:
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, str):
        return quote_value(value)
    if isinstance(value, int):
        return str(value)
    if isinstance(value, float):
        if not (float("-inf") < value < float("inf")):
            raise ValueError("Numeric parameters must be finite")
        return repr(value)
    raise ValueError("Parameters must be strings, booleans, integers, or finite numbers")


def build_effect_command(
    command_id: str, parameters: dict[str, Any] | None = None
) -> str:
    if not command_id or any(char not in _COMMAND_ID for char in command_id):
        raise ValueError("Invalid Audacity command identifier")

    fields = []
    for name, value in (parameters or {}).items():
        if not name or any(char not in _PARAMETER_NAME for char in name):
            raise ValueError(f"Invalid effect parameter name: {name!r}")
        fields.append(f"{name}={format_parameter_value(value)}")
    return f"{command_id}: {' '.join(fields)}" if fields else command_id


def load_effect_allowlist(value: str | None) -> frozenset[str]:
    """Parse the explicitly configured list of effect IDs allowed to modify audio."""
    if not value:
        return frozenset()
    command_ids = frozenset(item.strip() for item in value.split(",") if item.strip())
    for command_id in command_ids:
        if any(char not in _COMMAND_ID for char in command_id):
            raise ValueError(f"Invalid ID in AUDACITY_MCP_ALLOWED_EFFECT_IDS: {command_id!r}")
    return command_ids


class AudacityPipeClient:
    """Send one script command at a time and wait for its blank-line terminator."""

    def __init__(
        self,
        timeout: float = 300.0,
        read_name: str | os.PathLike[str] | None = None,
        write_name: str | os.PathLike[str] | None = None,
    ) -> None:
        self.timeout = timeout
        if os.name == "nt":
            self.read_name = str(read_name) if read_name else _WINDOWS_READ_PIPE
            self.write_name = str(write_name) if write_name else _WINDOWS_WRITE_PIPE
            self._windows_transport: _WindowsNamedPipeTransport | None = (
                _WindowsNamedPipeTransport(
                    self.write_name, self.read_name, self.timeout
                )
            )
        else:
            uid = os.getuid()
            pipe_base = Path("/tmp") / "audacity_script_pipe."
            self.read_name = Path(read_name) if read_name else Path(f"{pipe_base}from.{uid}")
            self.write_name = Path(write_name) if write_name else Path(f"{pipe_base}to.{uid}")
            self._windows_transport = None
        self._read_fd: int | None = None
        self._write_fd: int | None = None
        self._buffer = bytearray()
        self._timed_out = False
        self._lock = threading.Lock()

    def _check_fifo(self, path: Path) -> None:
        try:
            info = path.lstat()
        except FileNotFoundError as error:
            raise RuntimeError(
                "Audacity script-pipe FIFOs were not found. Enable the "
                "mod-script-pipe module in Audacity and restart it."
            ) from error
        if not stat.S_ISFIFO(info.st_mode):
            raise RuntimeError(f"Refusing to open a non-FIFO script-pipe path: {path}")
        if info.st_uid != os.getuid():
            raise RuntimeError(f"Refusing to open a script-pipe FIFO owned by another user: {path}")

    def _connect(self) -> None:
        if self._windows_transport is not None:
            self._windows_transport.connect()
            return
        if self._read_fd is not None and self._write_fd is not None:
            return

        self._check_fifo(self.read_name)
        self._check_fifo(self.write_name)
        nofollow = getattr(os, "O_NOFOLLOW", 0)
        cloexec = getattr(os, "O_CLOEXEC", 0)
        self._read_fd = os.open(
            self.read_name, os.O_RDONLY | os.O_NONBLOCK | nofollow | cloexec
        )
        try:
            self._check_open_fifo(self._read_fd, self.read_name)
            deadline = time.monotonic() + self.timeout
            while True:
                try:
                    self._write_fd = os.open(
                        self.write_name,
                        os.O_WRONLY | os.O_NONBLOCK | nofollow | cloexec,
                    )
                    self._check_open_fifo(self._write_fd, self.write_name)
                    return
                except OSError as error:
                    if error.errno not in (errno.ENXIO, errno.ENOENT):
                        raise
                    if time.monotonic() >= deadline:
                        raise RuntimeError(
                            "Could not connect to Audacity's script-pipe. "
                            "Check that Audacity is running and mod-script-pipe is enabled."
                        ) from error
                    time.sleep(0.05)
        except Exception:
            self.close()
            raise

    @staticmethod
    def _check_open_fifo(fd: int, path: Path) -> None:
        info = os.fstat(fd)
        if not stat.S_ISFIFO(info.st_mode) or info.st_uid != os.getuid():
            raise RuntimeError(f"Refusing to use an unexpected script-pipe endpoint: {path}")

    def send_command(self, command: str) -> str:
        if not command or "\n" in command or "\r" in command or "\0" in command:
            raise ValueError("A script-pipe command must be a single non-empty line")
        encoded = _encode_command(command, windows=self._windows_transport is not None)
        if len(encoded) > MAX_COMMAND_BYTES:
            raise ValueError(
                f"Command exceeds the {MAX_COMMAND_BYTES}-byte script-pipe limit"
            )

        with self._lock:
            if self._timed_out:
                raise RuntimeError(
                    "The previous Audacity script-pipe request timed out; "
                    "its result may still arrive; check the project status, then "
                    "restart the MCP server process before sending further requests."
                )
            try:
                self._connect()
                if self._windows_transport is not None:
                    self._windows_transport.write(encoded)
                else:
                    assert self._write_fd is not None
                    view = memoryview(encoded)
                    while view:
                        written = os.write(self._write_fd, view)
                        view = view[written:]
                return self._read_response()
            except TimeoutError:
                self._timed_out = True
                raise
            except (BrokenPipeError, OSError) as error:
                self.close()
                raise RuntimeError(
                    "The connection to Audacity's script-pipe was lost. "
                    "Restart Audacity if necessary, then retry the operation."
                ) from error

    def _read_response(self) -> str:
        if self._windows_transport is None:
            assert self._read_fd is not None
        deadline = time.monotonic() + self.timeout
        while True:
            terminator = self._buffer.find(b"\n\n")
            if terminator > MAX_RESPONSE_BYTES:
                self.close()
                raise RuntimeError("Audacity's script-pipe response exceeded 10 MiB")
            if terminator >= 0:
                response = bytes(self._buffer[:terminator])
                del self._buffer[: terminator + 2]
                return response.decode("utf-8", errors="replace")

            if len(self._buffer) > MAX_RESPONSE_BYTES:
                self.close()
                raise RuntimeError("Audacity's script-pipe response exceeded 10 MiB")

            remaining = deadline - time.monotonic()
            if remaining <= 0:
                self.close()
                raise TimeoutError(
                    "Timed out waiting for Audacity. It may still be processing the "
                    "command; check the project status, then restart the MCP server "
                    "process before retrying."
                )
            if self._windows_transport is not None:
                chunk = self._windows_transport.read_available()
                if chunk:
                    self._buffer.extend(chunk)
                else:
                    time.sleep(min(0.01, remaining))
            else:
                readable, _, _ = select.select(
                    [self._read_fd], [], [], min(remaining, 0.1)
                )
                if not readable:
                    continue
                try:
                    chunk = os.read(self._read_fd, 65536)
                except BlockingIOError:
                    continue
                if chunk:
                    self._buffer.extend(chunk)
                else:
                    raise BrokenPipeError(
                        "Audacity closed the script-pipe response channel"
                    )

    def close(self) -> None:
        if self._windows_transport is not None:
            self._windows_transport.close()
        for descriptor in (
            getattr(self, "_read_fd", None),
            getattr(self, "_write_fd", None),
        ):
            if descriptor is not None:
                try:
                    os.close(descriptor)
                except OSError:
                    pass
        self._read_fd = None
        self._write_fd = None
        if hasattr(self, "_buffer"):
            self._buffer.clear()

    def __del__(self) -> None:
        self.close()