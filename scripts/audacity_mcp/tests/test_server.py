import unittest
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


if __name__ == "__main__":
    unittest.main()