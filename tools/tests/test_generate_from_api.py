"""Tests for the generator of the R classes.

Run from the repository root with ``python -m unittest discover tools/tests``.
"""

import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

import generate_from_api as generator  # noqa: E402


class DocstringText(unittest.TestCase):
    def test_escapes_characters_with_a_meaning_in_roxygen_and_rd(self) -> None:
        self.assertEqual(
            generator.rd_text("Use `x` at 50% of {n} with a@b.nl\\n."),
            ["Use `x` at 50\\% of \\{n\\} with a@@b.nl\\\\n."],
        )

    def test_keeps_sections_and_list_items(self) -> None:
        lines = generator.rd_text(
            "Summary.\n\nArgs:\n    first: One\n        continued.\n    second: Two.\n"
        )
        self.assertEqual(
            lines,
            ["Summary.", "", "", "\\strong{Args:}", "\\cr", "first: One", "continued.", "\\cr", "second: Two."],
        )


class RValues(unittest.TestCase):
    def test_writes_r_literals(self) -> None:
        self.assertEqual(generator.r_value('a"b\n'), '"a\\"b\\n"')
        self.assertEqual(generator.r_value([1, 2]), "c(1L, 2L)")
        self.assertEqual(generator.r_value(None), "NULL")
        self.assertEqual(generator.r_value(2**40), "1099511627776.0")

    def test_rejects_field_names_that_clash_with_r6(self) -> None:
        entry = {"rname": "x", "fields": [{"name": "print"}]}
        with self.assertRaises(SystemExit):
            generator.field_list(entry)


if __name__ == "__main__":
    unittest.main()
