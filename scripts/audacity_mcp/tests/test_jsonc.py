import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from scripts.audacity_mcp.jsonc import loads


class JsoncTests(unittest.TestCase):
    def test_accepts_comments_trailing_commas_and_comment_like_strings(self):
        source = r'''{
            // VS Code configuration comment
            "url": "https://example.com/a//b",
            "note": "/* not a comment */",
            "servers": {
                "audacity": {"type": "stdio",},
            },
        }'''

        self.assertEqual(
            loads(source),
            {
                "url": "https://example.com/a//b",
                "note": "/* not a comment */",
                "servers": {"audacity": {"type": "stdio"}},
            },
        )

    def test_accepts_plain_json(self):
        source = '{"servers":{"audacity":{"type":"stdio"}}}'

        self.assertEqual(loads(source), json.loads(source))

    def test_accepts_utf8_bom(self):
        source = '\ufeff{"servers":{}}'

        self.assertEqual(loads(source), {"servers": {}})

    def test_preserves_error_position_after_comments(self):
        sources = ('{"key": /* comment */ }', '{"key": // comment\n}')

        for source in sources:
            with self.subTest(source=source):
                with self.assertRaises(json.JSONDecodeError) as error:
                    loads(source)

                self.assertEqual(error.exception.pos, source.index("}"))

    def test_rejects_trailing_comma_without_value(self):
        sources = (
            '{"args":[,]}',
            '{"args":[ /* comment */, ]}',
            '{"arg":,}',
            '{"servers":{}},',
        )

        for source in sources:
            with self.subTest(source=source):
                with self.assertRaises(json.JSONDecodeError):
                    loads(source)

    def test_cli_accepts_utf8_bom(self):
        script = Path(__file__).resolve().parents[1] / "jsonc.py"
        with tempfile.TemporaryDirectory() as directory:
            config = Path(directory) / "mcp.json"
            config.write_text('{"servers":{}}', encoding="utf-8-sig")
            result = subprocess.run(
                [sys.executable, str(script), str(config)],
                capture_output=True,
                check=False,
            )

        self.assertEqual(result.returncode, 0, result.stderr.decode("utf-8"))
        self.assertEqual(json.loads(result.stdout), {"servers": {}})

    def test_cli_escapes_non_ascii_output(self):
        script = Path(__file__).resolve().parents[1] / "jsonc.py"
        with tempfile.TemporaryDirectory() as directory:
            config = Path(directory) / "mcp.json"
            config.write_text('{"label":"café"}', encoding="utf-8")
            result = subprocess.run(
                [sys.executable, str(script), str(config)],
                capture_output=True,
                check=False,
            )

        self.assertEqual(result.returncode, 0, result.stderr.decode("utf-8"))
        self.assertTrue(result.stdout.isascii())
        self.assertEqual(json.loads(result.stdout), {"label": "café"})

    def test_rejects_unterminated_block_comment(self):
        with self.assertRaises(json.JSONDecodeError):
            loads('{"servers":{} /* unterminated')


if __name__ == "__main__":
    unittest.main()