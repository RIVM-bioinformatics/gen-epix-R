"""Tests for the CRUD command generator.

Run from the repository root with ``python -m unittest discover tools/tests``.
"""

import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

import generate_crud_commands as generator  # noqa: E402


class FindBackendPython(unittest.TestCase):
    def test_finds_the_posix_and_windows_interpreters(self) -> None:
        for relative in (("bin", "python"), ("Scripts", "python.exe")):
            with self.subTest(relative=relative), tempfile.TemporaryDirectory() as root:
                python = Path(root, ".venv", *relative)
                python.parent.mkdir(parents=True)
                python.touch()
                self.assertEqual(generator.find_backend_python(Path(root)), python)

    def test_stops_without_a_virtual_environment(self) -> None:
        with tempfile.TemporaryDirectory() as root, self.assertRaises(SystemExit):
            generator.find_backend_python(Path(root))


if __name__ == "__main__":
    unittest.main()
