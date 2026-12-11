import tempfile
import unittest
from pathlib import Path

from audacity_mcp.paths import PathPolicy


class PathPolicyTests(unittest.TestCase):
    def test_allows_existing_input_under_root(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            source = root / "audio.wav"
            source.touch()
            self.assertEqual(
                PathPolicy([root]).resolve(str(source), must_exist=True),
                source.resolve(),
            )

    def test_rejects_path_outside_allowed_root(self):
        with tempfile.TemporaryDirectory() as allowed, tempfile.TemporaryDirectory() as blocked:
            source = Path(blocked) / "audio.wav"
            source.touch()
            with self.assertRaisesRegex(ValueError, "outside"):
                PathPolicy([Path(allowed)]).resolve(str(source), must_exist=True)

    def test_rejects_nonexistent_output_directory(self):
        with tempfile.TemporaryDirectory() as directory:
            missing = Path(directory) / "missing" / "export.wav"
            with self.assertRaisesRegex(ValueError, "does not exist"):
                PathPolicy([Path(directory)]).resolve(str(missing), must_exist=False)


if __name__ == "__main__":
    unittest.main()