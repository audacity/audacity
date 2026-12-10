import tempfile
import unittest
from pathlib import Path
from unittest.mock import call, patch

from audacity_mcp import server


class SelectionTests(unittest.TestCase):
    @patch("audacity_mcp.server._run")
    def test_selects_time_range_with_select_time(self, run):
        run.return_value = {"operation": "select_time"}

        result = server.audacity_select(start_seconds=1.5, end_seconds=2.5)

        run.assert_called_once_with(
            "select_time", "SelectTime: Start=1.5 End=2.5"
        )
        self.assertEqual(result, run.return_value)

    @patch("audacity_mcp.server._run")
    def test_selects_time_and_tracks_with_separate_commands(self, run):
        run.side_effect = [
            {"operation": "select_time"},
            {"operation": "select_tracks"},
        ]

        result = server.audacity_select(
            start_seconds=1.5,
            end_seconds=2.5,
            first_track=2,
            track_count=3,
        )

        self.assertEqual(
            run.call_args_list,
            [
                call(
                    "select_time", "SelectTime: Start=1.5 End=2.5"
                ),
                call(
                    "select_tracks", "Select: Track=2 TrackCount=3"
                ),
            ],
        )
        self.assertEqual(
            result,
            {
                "operation": "select",
                "results": [
                    {"operation": "select_time"},
                    {"operation": "select_tracks"},
                ],
            },
        )


class ExportRangeTests(unittest.TestCase):
    @patch("audacity_mcp.server._output_path", return_value=Path("output.wav"))
    @patch("audacity_mcp.server._run")
    def test_does_not_export_when_range_selection_fails(self, run, _output_path):
        run.return_value = {
            "audacity_response": None,
            "status": "BatchCommand finished: Failed",
        }

        with self.assertRaisesRegex(RuntimeError, "failed to select"):
            server.audacity_export_audio(
                "output.wav", start_seconds=1, end_seconds=2
            )

        run.assert_called_once_with(
            "select_export_range", "SelectTime: Start=1 End=2"
        )

    @patch("audacity_mcp.server._output_path", return_value=Path("output.wav"))
    @patch("audacity_mcp.server._run")
    def test_selects_range_before_export(self, run, _output_path):
        run.side_effect = [
            {"audacity_response": None, "status": "BatchCommand finished: OK"},
            {"operation": "export_audio"},
        ]

        result = server.audacity_export_audio(
            "output.wav", start_seconds=1, end_seconds=2
        )

        self.assertEqual(
            run.call_args_list,
            [
                call(
                    "select_export_range", "SelectTime: Start=1 End=2"
                ),
                call(
                    "export_audio",
                    'Export2: Filename="output.wav" NumChannels=2',
                ),
            ],
        )
        self.assertEqual(result, {"operation": "export_audio"})


class ResponseParsingTests(unittest.TestCase):
    def test_parses_json_before_success_status(self):
        result = server._result(
            "get_info",
            "GetInfo: Type=Commands Format=JSON",
            '[{"name":"NoiseReduction"}]\nBatchCommand finished: OK\n',
        )

        self.assertEqual(
            result["audacity_response"], [{"name": "NoiseReduction"}]
        )
        self.assertEqual(result["status"], "BatchCommand finished: OK")

    def test_preserves_failure_status_and_diagnostic_payload(self):
        result = server._result(
            "get_info",
            "GetInfo: Type=Commands Format=JSON",
            "Error: command failed\nBatchCommand finished: Failed: plugin error\n",
        )

        self.assertEqual(result["audacity_response"], "Error: command failed")
        self.assertEqual(
            result["status"], "BatchCommand finished: Failed: plugin error"
        )


class SaveProjectTests(unittest.TestCase):
    @patch("audacity_mcp.server._run")
    def test_rejects_existing_project_before_dispatch(self, run):
        with tempfile.TemporaryDirectory() as directory:
            target = Path(directory) / "existing.aup3"
            target.touch()
            with patch.object(server._paths, "resolve", return_value=target):
                with self.assertRaisesRegex(ValueError, "cannot replace"):
                    server.audacity_save_project(str(target))

        run.assert_not_called()

    @patch("audacity_mcp.server._run")
    def test_saves_to_a_new_project_path(self, run):
        with tempfile.TemporaryDirectory() as directory:
            target = Path(directory) / "new.aup3"
            run.return_value = {"operation": "save_project"}
            with patch.object(server._paths, "resolve", return_value=target):
                result = server.audacity_save_project(str(target))

        run.assert_called_once_with(
            "save_project", f'SaveProject2: Filename="{target}"'
        )
        self.assertEqual(result, run.return_value)


if __name__ == "__main__":
    unittest.main()