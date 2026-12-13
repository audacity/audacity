import os
import tempfile
import threading
import unittest
from pathlib import Path
from unittest.mock import patch

from audacity_mcp.pipe import (
    AudacityPipeClient,
    _WINDOWS_READ_PIPE,
    _WINDOWS_WRITE_PIPE,
    _WindowsNamedPipeTransport,
    _encode_command,
    build_effect_command,
    load_effect_allowlist,
    quote_value,
)


class CommandFormattingTests(unittest.TestCase):
    def test_build_effect_command_quotes_strings_and_formats_scalars(self):
        command = build_effect_command(
            "NoiseReduction",
            {"Reduction": 12, "Sensitivity": 4.5, "Mode": "Reduce", "Preview": False},
        )
        self.assertEqual(
            command,
            'NoiseReduction: Reduction=12 Sensitivity=4.5 Mode="Reduce" Preview=false',
        )
        self.assertEqual(build_effect_command("StereoToMono"), "StereoToMono")

    def test_rejects_command_and_parameter_injection(self):
        with self.assertRaises(ValueError):
            build_effect_command("Effect\nSaveProject2")
        with self.assertRaises(ValueError):
            build_effect_command("Effect", {"Name": 'bad" Filename="/tmp/x'})
        with self.assertRaises(ValueError):
            build_effect_command("Effect", {"bad name": 1})
        with self.assertRaises(ValueError):
            quote_value("value\twith-control-character")
        self.assertEqual(quote_value("artist's take"), '"artist\'s take"')

    def test_effect_allowlist_is_explicit_and_validated(self):
        self.assertEqual(load_effect_allowlist(None), frozenset())
        self.assertEqual(
            load_effect_allowlist("Amplify, NoiseReduction"),
            frozenset({"Amplify", "NoiseReduction"}),
        )
        with self.assertRaises(ValueError):
            load_effect_allowlist("SaveProject2\nOtherCommand")


class FakeWindowsPipeApi:
    def __init__(self):
        self.opened = []
        self.writes = []
        self.closed = []
        self.response = bytearray(b'{"tracks": []}\n\n')

    def wait_named_pipe(self, name, timeout_ms):
        pass

    def open_pipe(self, name, access):
        handle = len(self.opened) + 1
        self.opened.append((name, access, handle))
        return handle

    def available_bytes(self, handle):
        return len(self.response)

    def read(self, handle, size):
        data = bytes(self.response[:size])
        del self.response[:size]
        return data

    def write(self, handle, data):
        self.writes.append((handle, data))

    def close(self, handle):
        self.closed.append(handle)


class WindowsPipeTransportTests(unittest.TestCase):
    def test_client_uses_windows_transport_for_full_command_exchange(self):
        api = FakeWindowsPipeApi()
        with (
            patch("audacity_mcp.pipe.os.name", "nt"),
            patch("audacity_mcp.pipe._WindowsPipeApi", return_value=api),
        ):
            client = AudacityPipeClient(timeout=1)
            try:
                self.assertEqual(
                    client.send_command("GetInfo: Type=Tracks"),
                    '{"tracks": []}',
                )
            finally:
                client.close()

        self.assertEqual(api.writes, [(1, b"GetInfo: Type=Tracks\r\n\0")])

    def test_uses_audacity_pipe_names_and_windows_command_terminator(self):
        api = FakeWindowsPipeApi()
        transport = _WindowsNamedPipeTransport(
            _WINDOWS_WRITE_PIPE, _WINDOWS_READ_PIPE, timeout=1, api=api
        )

        transport.connect()
        transport.write(_encode_command("GetInfo: Type=Tracks", windows=True))

        self.assertEqual(
            api.opened,
            [
                (_WINDOWS_WRITE_PIPE, 0x40000000, 1),
                (_WINDOWS_READ_PIPE, 0x80000000, 2),
            ],
        )
        self.assertEqual(api.writes, [(1, b"GetInfo: Type=Tracks\r\n\0")])
        self.assertEqual(transport.read_available(), b'{"tracks": []}\n\n')
        transport.close()
        self.assertEqual(api.closed, [2, 1])

    def test_windows_connection_retries_when_pipes_are_not_yet_available(self):
        class DelayedPipeApi(FakeWindowsPipeApi):
            attempts = 0

            def wait_named_pipe(self, name, timeout_ms):
                self.attempts += 1
                if self.attempts == 1:
                    raise FileNotFoundError("pipe not created yet")

        api = DelayedPipeApi()
        transport = _WindowsNamedPipeTransport(
            _WINDOWS_WRITE_PIPE, _WINDOWS_READ_PIPE, timeout=1, api=api
        )
        with patch("audacity_mcp.pipe.time.sleep"):
            transport.connect()
        self.assertEqual(len(api.opened), 2)


@unittest.skipIf(os.name == "nt", "POSIX FIFO test")
class PipeTransportTests(unittest.TestCase):
    def test_sends_command_and_reads_blank_line_terminated_reply(self):
        with tempfile.TemporaryDirectory() as directory:
            read_path = Path(directory) / "from"
            write_path = Path(directory) / "to"
            os.mkfifo(read_path, 0o600)
            os.mkfifo(write_path, 0o600)

            def fake_audacity():
                with write_path.open("r", encoding="utf-8") as requests:
                    with read_path.open("w", encoding="utf-8") as responses:
                        self.assertEqual(requests.readline(), "GetInfo: Type=Tracks\n")
                        responses.write('[{"name":"Vocal"}]\n\n')
                        responses.flush()

            server = threading.Thread(target=fake_audacity, daemon=True)
            server.start()
            client = AudacityPipeClient(timeout=2, read_name=read_path, write_name=write_path)
            try:
                self.assertEqual(
                    client.send_command("GetInfo: Type=Tracks"),
                    '[{"name":"Vocal"}]',
                )
            finally:
                client.close()
            server.join(timeout=2)
            self.assertFalse(server.is_alive())

    def test_treats_fifo_eof_as_connection_loss(self):
        with tempfile.TemporaryDirectory() as directory:
            read_path = Path(directory) / "from"
            write_path = Path(directory) / "to"
            os.mkfifo(read_path, 0o600)
            os.mkfifo(write_path, 0o600)

            def fake_audacity():
                with write_path.open("r", encoding="utf-8") as requests:
                    with read_path.open("w", encoding="utf-8"):
                        self.assertEqual(
                            requests.readline(), "GetInfo: Type=Tracks\n"
                        )

            server = threading.Thread(target=fake_audacity, daemon=True)
            server.start()
            client = AudacityPipeClient(
                timeout=2, read_name=read_path, write_name=write_path
            )
            try:
                with self.assertRaisesRegex(RuntimeError, "connection.*lost"):
                    client.send_command("GetInfo: Type=Tracks")
            finally:
                client.close()
            server.join(timeout=2)
            self.assertFalse(server.is_alive())

    def test_timeout_prevents_reusing_connection_for_late_response(self):
        with tempfile.TemporaryDirectory() as directory:
            read_path = Path(directory) / "from"
            write_path = Path(directory) / "to"
            os.mkfifo(read_path, 0o600)
            os.mkfifo(write_path, 0o600)
            server_ready = threading.Event()
            response_release = threading.Event()
            late_response_attempted = threading.Event()

            def fake_audacity():
                try:
                    with write_path.open("r", encoding="utf-8") as requests:
                        with read_path.open("w", encoding="utf-8") as responses:
                            server_ready.set()
                            self.assertEqual(
                                requests.readline(), "GetInfo: Type=Tracks\n"
                            )
                            response_release.wait(timeout=2)
                            try:
                                responses.write('{"late": true}\n\n')
                                responses.flush()
                            except BrokenPipeError:
                                pass
                except BrokenPipeError:
                    pass
                finally:
                    late_response_attempted.set()

            server = threading.Thread(target=fake_audacity, daemon=True)
            server.start()
            client = AudacityPipeClient(
                timeout=0.25, read_name=read_path, write_name=write_path
            )
            try:
                client._connect()
                self.assertTrue(server_ready.wait(timeout=2))
                with self.assertRaisesRegex(
                    TimeoutError, "check the project.*restart the MCP server process"
                ):
                    client.send_command("GetInfo: Type=Tracks")
                with self.assertRaisesRegex(
                    RuntimeError,
                    "previous.*timed out.*check the project.*"
                    "restart the MCP server process",
                ):
                    client.send_command("GetInfo: Type=Tracks")
            finally:
                response_release.set()
                client.close()
            server.join(timeout=2)
            self.assertFalse(server.is_alive())
            self.assertTrue(late_response_attempted.is_set())


if __name__ == "__main__":
    unittest.main()