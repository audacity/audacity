import json
import unittest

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

    def test_rejects_unterminated_block_comment(self):
        with self.assertRaises(json.JSONDecodeError):
            loads('{"servers":{} /* unterminated')


if __name__ == "__main__":
    unittest.main()