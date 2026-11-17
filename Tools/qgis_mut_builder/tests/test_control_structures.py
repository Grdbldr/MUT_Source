"""Offline tests for the model-boundary dam and control-structure search.

Run from the plugin folder:

    python -m pytest tests/test_control_structures.py -q
    python tests/test_control_structures.py
"""

from __future__ import annotations

import json
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest.mock import MagicMock

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

if "osgeo" not in sys.modules:
    osgeo = types.ModuleType("osgeo")
    osgeo.osr = MagicMock()
    osgeo.ogr = MagicMock()
    osgeo.gdal = MagicMock()
    sys.modules["osgeo"] = osgeo
    sys.modules["osgeo.osr"] = osgeo.osr
    sys.modules["osgeo.ogr"] = osgeo.ogr
    sys.modules["osgeo.gdal"] = osgeo.gdal

from core.dams import (  # noqa: E402
    Dam,
    apply_elevations,
    control_stage,
    filter_inside,
    invert_from_depths,
    merge_structures,
    sample_depths,
    write_inventory,
)
from core.flow_control import load_matched_dams  # noqa: E402
from core.geo import Grid  # noqa: E402


def _dam(name: str, lon: float, lat: float, source: str, kind: str = "dam") -> Dam:
    return Dam(name=name, source=source, source_id=name, lon=lon, lat=lat, kind=kind)


class BoundaryAndMerge(unittest.TestCase):
    def test_filter_inside(self):
        dams = [
            _dam("In", -80.4, 43.9, "Ontario Dam Inventory"),
            _dam("Out", -70.0, 45.0, "Ontario Dam Inventory"),
        ]
        kept = filter_inside(dams, lambda lat, lon: lon < -80.0)
        self.assertEqual([d.name for d in kept], ["In"])

    def test_named_inventory_wins_and_borrows_osm_name(self):
        odi = _dam("(unnamed dam)", -80.40, 43.90, "Ontario Dam Inventory")
        osm = _dam("Luther Dam", -80.4005, 43.9004, "OpenStreetMap (dam)")
        ohn = _dam("(unnamed dam)", -80.4004, 43.9002, "Ontario Hydro Network")
        other = _dam("Far weir", -80.20, 43.90, "OpenStreetMap (weir)", kind="weir")
        kept = merge_structures([ohn, osm, other, odi])
        names = sorted(d.name for d in kept)
        self.assertEqual(names, ["Far weir", "Luther Dam"])
        luther = next(d for d in kept if d.name == "Luther Dam")
        self.assertEqual(luther.source, "Ontario Dam Inventory")


class Elevations(unittest.TestCase):
    def test_control_stage_priority(self):
        dam = Dam(
            name="Shand Dam",
            source="Ontario Dam Inventory",
            source_id="1",
            lon=-80.3,
            lat=43.6,
            dem_level_m=420.0,
            levels={"median_m": 424.0},
            target={"maximum_high_m": 425.379, "normal_high_m": 425.074, "targets": [{"elevation_m": 417.0}]},
        )
        self.assertEqual(control_stage(dam), (425.379, "maximum_high_m"))
        dam.target = {"targets": [{"elevation_m": 417.0}, {"elevation_m": 423.7}]}
        self.assertEqual(control_stage(dam), (423.7, "max_of_targets"))
        dam.target = {}
        self.assertEqual(control_stage(dam), (424.0, "kiwis_median_m"))
        dam.levels = None
        self.assertEqual(control_stage(dam), (420.0, "dem_level_m"))

    def test_invert_from_depth_and_reject_above_control(self):
        depths = np.array([1.0, 2.0, 10.0])
        bed, why = invert_from_depths(480.0, depths, 482.0)
        self.assertEqual(why, "ok")
        self.assertAlmostEqual(bed, 480.0 - float(np.percentile(depths, 90.0)))
        rejected, why = invert_from_depths(480.0, depths, bed)
        self.assertIsNone(rejected)
        self.assertEqual(why, "above_control")
        missing, why = invert_from_depths(480.0, np.array([0.0, np.nan]), 482.0)
        self.assertIsNone(missing)
        self.assertEqual(why, "no_depth")

    def test_sample_depths_window(self):
        grid = Grid(32617, 0.0, 0.0, 100.0, 100.0, 10.0)
        depth = np.zeros((grid.height, grid.width))
        depth[4, 5] = 4.0
        depth[4, 6] = 1.0
        near = sample_depths(depth, grid, 55.0, 55.0, window_m=12.0)
        self.assertEqual(sorted(near.tolist()), [1.0, 4.0])
        tight = sample_depths(depth, grid, 55.0, 55.0, window_m=6.0)
        self.assertEqual(tight.tolist(), [4.0])

    def test_apply_elevations(self):
        dam = Dam(
            name="Luther Dam",
            source="Ontario Dam Inventory",
            source_id="1",
            lon=0.0,
            lat=0.0,
            dem_level_m=481.6,
            target={"maximum_high_m": 482.0, "invert_m": 476.0},
        )
        self.assertIsNone(apply_elevations(dam, np.array([8.0])))
        self.assertEqual(dam.control_m, 482.0)
        self.assertEqual(dam.control_source, "maximum_high_m")
        self.assertEqual(dam.invert_m, 476.0)
        self.assertEqual(dam.invert_source, "published")
        self.assertAlmostEqual(dam.height_m, 6.0)

        estimated = Dam(
            name="Pond dam",
            source="OpenStreetMap (dam)",
            source_id="2",
            lon=0.0,
            lat=0.0,
            dem_level_m=100.0,
        )
        self.assertIsNone(apply_elevations(estimated, np.array([2.0, 2.0, 10.0])))
        self.assertEqual(estimated.control_source, "dem_level_m")
        self.assertEqual(estimated.invert_source, "bathymetry_bed")
        self.assertLess(estimated.invert_m, estimated.control_m)

        high_bed = Dam(
            name="Flat",
            source="OpenStreetMap (dam)",
            source_id="3",
            lon=0.0,
            lat=0.0,
            dem_level_m=100.0,
            target={"maximum_high_m": 90.0},
        )
        warning = apply_elevations(high_bed, np.array([1.0]))
        self.assertIsNotNone(warning)
        self.assertIsNone(high_bed.invert_m)
        self.assertIn("left blank", warning)

    def test_inventory_keeps_control_stage_for_flow_control(self):
        dam = Dam(
            name="Conestogo Dam",
            source="Ontario Dam Inventory",
            source_id="9",
            lon=-80.7,
            lat=43.7,
            lake="Conestogo Lake",
            control_m=393.497,
            control_source="maximum_high_m",
            invert_m=380.0,
            invert_source="bathymetry_bed",
            target={"maximum_high_m": 393.497, "targets": [{"elevation_m": 386.205, "when": "Oct 15"}]},
        )
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            geojson, report = write_inventory(folder, [dam], ["note"], [])
            props = json.loads(geojson.read_text(encoding="utf-8"))["features"][0]["properties"]
            self.assertIsInstance(props["target"], str)
            self.assertEqual(props["control_m"], 393.497)
            self.assertIn("Conestogo Dam", report.read_text(encoding="utf-8"))
            matched = load_matched_dams(folder / "missing.json", inventory=geojson)
            self.assertEqual(matched[0]["target"]["maximum_high_m"], 393.497)
            self.assertEqual(matched[0]["invert_source"], "bathymetry_bed")


if __name__ == "__main__":
    unittest.main()
