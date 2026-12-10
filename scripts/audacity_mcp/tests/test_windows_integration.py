import json
import os
import unittest

from audacity_mcp.pipe import AudacityPipeClient


@unittest.skipUnless(
    os.name == "nt"
    and os.environ.get("AUDACITY_MCP_RUN_INTEGRATION_TESTS") == "1"
    and os.environ.get("AUDACITY_MCP_TEST_DISPOSABLE_PROJECT") == "1",
    "Set both integration-test variables on Windows only with a disposable project open",
)
class WindowsAudacityIntegrationTests(unittest.TestCase):
    def _read_tracks(self, client):
        response = client.send_command("GetInfo: Type=Tracks")
        json_response = response.split("BatchCommand finished:", 1)[0].strip()
        try:
            tracks = json.loads(json_response)
        except json.JSONDecodeError as error:
            self.fail(
                f"Audacity returned invalid JSON for tracks: {response!r}: {error}"
            )
        self.assertIsInstance(tracks, (list, dict))
        return tracks

    def _track_count(self, tracks):
        if isinstance(tracks, dict):
            tracks = tracks.get("tracks")
        self.assertIsInstance(tracks, list)
        return len(tracks)

    def test_reads_tracks_from_running_audacity(self):
        client = AudacityPipeClient(timeout=15)
        try:
            tracks = self._read_tracks(client)
        finally:
            client.close()

    def test_adds_mono_track_to_running_audacity(self):
        client = AudacityPipeClient(timeout=15)
        track_created = False
        try:
            tracks_before = self._read_tracks(client)
            response = client.send_command("NewMonoTrack:")
            tracks_after = self._read_tracks(client)
            track_created = self._track_count(tracks_after) > self._track_count(
                tracks_before
            )

            self.assertIn("finished: OK", response)
            self.assertEqual(
                self._track_count(tracks_after), self._track_count(tracks_before) + 1
            )
        finally:
            if track_created:
                undo_response = client.send_command("Undo:")
                self.assertIn("finished: OK", undo_response)
                tracks_restored = self._read_tracks(client)
                self.assertEqual(
                    self._track_count(tracks_restored), self._track_count(tracks_before)
                )
            client.close()


if __name__ == "__main__":
    unittest.main()
