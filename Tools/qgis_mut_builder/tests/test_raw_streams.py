"""Clip unranked stream lines, and drop short unnamed fragments before that clip.

Run from the plugin folder:

    py -3 tests/test_raw_streams.py
"""

from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from core.streams import RAW_MIN_COMPONENT_M, RawLine, screen_raw_lines, write_raw_streams  # noqa: E402
from osgeo import ogr  # noqa: E402
from shapely.geometry import box  # noqa: E402


class RawStreamClipTest(unittest.TestCase):
    def test_line_is_clipped_to_the_square(self) -> None:
        polygon = box(0, 0, 100, 100)
        lines = [
            RawLine(np.array([[-10.0, 50.0], [150.0, 50.0]]), "cross"),
            RawLine(np.array([[-50.0, -50.0], [-20.0, -10.0]]), "outside"),
        ]
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "raw_streams.geojson"
            count = write_raw_streams(lines, path, 32617, polygon, "osm")
            self.assertEqual(count, 1)
            dataset = ogr.Open(str(path))
            self.assertIsNotNone(dataset)
            layer = dataset.GetLayer(0)
            self.assertEqual(layer.GetFeatureCount(), 1)
            feature = layer.GetNextFeature()
            self.assertEqual(feature.GetField("name"), "cross")
            self.assertEqual(feature.GetField("source"), "osm")
            self.assertAlmostEqual(feature.GetGeometryRef().Length(), 100.0, places=3)
            dataset = None


class RawStreamScreenTest(unittest.TestCase):
    def test_short_unnamed_line_is_dropped(self) -> None:
        speck = RawLine(np.array([[0.0, 0.0], [30.0, 0.0]]))
        self.assertEqual(screen_raw_lines([speck]), [])
        under = RawLine(np.array([[0.0, 0.0], [RAW_MIN_COMPONENT_M - 1.0, 0.0]]))
        exact = RawLine(np.array([[0.0, 0.0], [RAW_MIN_COMPONENT_M, 0.0]]))
        self.assertEqual(screen_raw_lines([under]), [])
        self.assertIs(screen_raw_lines([exact])[0], exact)

    def test_short_unnamed_line_sharing_an_endpoint_is_kept(self) -> None:
        short = RawLine(np.array([[0.0, 0.0], [30.0, 0.0]]))
        long = RawLine(np.array([[30.0, 0.0], [530.0, 0.0]]))
        self.assertEqual([id(line) for line in screen_raw_lines([short, long])], [id(short), id(long)])

    def test_connected_group_uses_total_length(self) -> None:
        # Each piece is under the floor; together they are one stream.
        west = RawLine(np.array([[0.0, 0.0], [120.0, 0.0]]))
        east = RawLine(np.array([[120.0, 0.0], [240.0, 0.0]]))
        self.assertLess(120.0, RAW_MIN_COMPONENT_M)
        self.assertEqual([id(line) for line in screen_raw_lines([west, east])], [id(west), id(east)])

    def test_short_named_line_is_kept(self) -> None:
        creek = RawLine(np.array([[0.0, 0.0], [30.0, 0.0]]), "Laurel Creek")
        self.assertIs(screen_raw_lines([creek])[0], creek)

    def test_a_name_on_the_group_keeps_the_short_neighbour(self) -> None:
        spur = RawLine(np.array([[30.0, 0.0], [50.0, 0.0]]))
        creek = RawLine(np.array([[0.0, 0.0], [30.0, 0.0]]), "Laurel Creek")
        self.assertEqual([id(line) for line in screen_raw_lines([spur, creek])], [id(spur), id(creek)])

    def test_end_within_50_m_stays_with_the_stream(self) -> None:
        short = RawLine(np.array([[-30.0, 0.0], [0.0, 0.0]]))
        long = RawLine(np.array([[40.0, 0.0], [540.0, 0.0]]))
        self.assertEqual([id(line) for line in screen_raw_lines([short, long])], [id(short), id(long)])
        # The near end is upstream. The downstream end is 70 m from the channel.
        away = RawLine(np.array([[40.0, 0.0], [70.0, 0.0]]))
        channel = RawLine(np.array([[0.0, -250.0], [0.0, 250.0]]))
        self.assertEqual([id(line) for line in screen_raw_lines([away, channel])], [id(away), id(channel)])

    def test_gap_past_50_m_does_not_keep_a_short_unnamed_line(self) -> None:
        # 80 m is inside the 300 m name join. A blank name must not use that join.
        short = RawLine(np.array([[0.0, 0.0], [30.0, 0.0]]))
        long = RawLine(np.array([[110.0, 0.0], [610.0, 0.0]]))
        kept = screen_raw_lines([short, long])
        self.assertEqual([id(line) for line in kept], [id(long)])

    def test_bridged_group_does_not_count_the_empty_gap(self) -> None:
        west = RawLine(np.array([[0.0, 0.0], [90.0, 0.0]]))
        east = RawLine(np.array([[130.0, 0.0], [220.0, 0.0]]))
        self.assertEqual(screen_raw_lines([west, east]), [])

    def test_long_line_is_judged_before_the_polygon_clip(self) -> None:
        polygon = box(0, 0, 30, 100)
        # 500 m on the downloaded line; 30 m of it lies inside the square.
        line = RawLine(np.array([[-470.0, 50.0], [30.0, 50.0]]))
        self.assertIs(screen_raw_lines([line])[0], line)
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "raw_streams.geojson"
            count = write_raw_streams(screen_raw_lines([line]), path, 32617, polygon, "ohn")
            self.assertEqual(count, 1)
            dataset = ogr.Open(str(path))
            feature = dataset.GetLayer(0).GetNextFeature()
            inside = feature.GetGeometryRef().Length()
            self.assertAlmostEqual(inside, 30.0, places=3)
            self.assertLess(inside, RAW_MIN_COMPONENT_M)
            dataset = None


if __name__ == "__main__":
    unittest.main()
