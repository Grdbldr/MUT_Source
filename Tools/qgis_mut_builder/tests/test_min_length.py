"""Minimum stream length from the model-boundary area.

Run from the plugin folder:

    py -3 tests/test_min_length.py
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from core.streams import default_min_length_km, min_length_log, resolve_min_length_km  # noqa: E402


class MinLengthDefaultTest(unittest.TestCase):
    def test_hundred_square_kilometres_is_one_kilometre(self) -> None:
        self.assertEqual(default_min_length_km(100.0), 1.0)

    def test_twenty_five_hundred_is_the_old_five_kilometres(self) -> None:
        self.assertEqual(default_min_length_km(2500.0), 5.0)

    def test_missing_area_is_a_tenth_of_a_kilometre(self) -> None:
        self.assertEqual(default_min_length_km(None), 0.1)
        self.assertEqual(default_min_length_km(0.0), 0.1)

    def test_stored_choice_is_kept(self) -> None:
        self.assertEqual(resolve_min_length_km(2.0, 100.0), 2.0)

    def test_legacy_five_kilometres_is_replaced(self) -> None:
        self.assertEqual(resolve_min_length_km(5.0, 100.0), 1.0)
        self.assertEqual(resolve_min_length_km(None, 100.0), 1.0)

    def test_log_names_the_formula_only_for_the_default(self) -> None:
        self.assertEqual(min_length_log(1.0, 100.0), "Minimum stream length 1.0 km (10% of sqrt(100 km2))")
        self.assertEqual(min_length_log(2.0, 100.0), "Minimum stream length 2.0 km")


if __name__ == "__main__":
    unittest.main()
