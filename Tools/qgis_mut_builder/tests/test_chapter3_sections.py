"""Chapter 3 headings in the User's Guide match the Define Model registry.

    python tests/test_chapter3_sections.py
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from plugin.chapter3 import HEADINGS, guide_tex_path, parse_chapter3  # noqa: E402


class Chapter3SectionTests(unittest.TestCase):
    def test_guide_matches_registry(self) -> None:
        path = guide_tex_path()
        self.assertTrue(path.is_file(), path)
        parsed = parse_chapter3(path)
        registered = [(h.level, h.title) for h in HEADINGS]
        self.assertEqual(
            parsed,
            registered,
            "Chapter 3 headings changed. Update plugin/chapter3.py "
            "(titles, ids, and status) and the Define Model pages. Do not drop a control.",
        )

    def test_statuses_cover_every_heading(self) -> None:
        self.assertEqual(len({h.id for h in HEADINGS}), len(HEADINGS))
        pages = {h.page_id for h in HEADINGS}
        for heading in HEADINGS:
            self.assertIn(heading.status, {"controls", "fixed_default", "not_in_plugin"})
            self.assertIn(heading.page_id, pages)
            if heading.level == 1:
                self.assertEqual(heading.page_id, heading.id)


if __name__ == "__main__":
    unittest.main()
