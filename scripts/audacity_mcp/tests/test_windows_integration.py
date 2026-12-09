import json
import os
import unittest

from audacity_mcp.pipe import AudacityPipeClient


@unittest.skipUnless(
    os.name == "nt"
    and os.environ.get("AUDACITY_MCP_RUN_INTEGRATION_TESTS") == "1",
    "Set AUDACITY_MCP_RUN_INTEGRATION_TESTS=1 on Windows with Audacity running",
)
class WindowsAudacityIntegrationTests(unittest.TestCase):
    def test_reads_tracks_from_running_audacity(self):
        client = AudacityPipeClient(timeout=15)
        try:
            response = client.send_command("GetInfo: Type=Tracks")
        finally:
            client.close()

        try:
            tracks = json.loads(response)
        except json.JSONDecodeError as error:
            self.fail(
                f"Audacity returned invalid JSON for tracks: {response!r}: {error}"
            )
        self.assertIsInstance(tracks, (list, dict))


if __name__ == "__main__":
    unittest.main()
