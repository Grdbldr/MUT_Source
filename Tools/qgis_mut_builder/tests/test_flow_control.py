"""Offline unit tests for dam flow-control (DRT) helpers.

Run from the plugin folder:

    python -m pytest tests/test_flow_control.py -q
    python tests/test_flow_control.py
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

from core.flow_control import (  # noqa: E402
    DEFAULT_CONDUCTANCE,
    FlowControlStructure,
    crest_elevation,
    instructions_text,
    load_matched_dams,
    write_flow_control_instructions,
    _downstream_outside_lake,
)


class _FakePath:
    def __init__(self, coords: np.ndarray):
        self.coords = coords


class CrestElevation(unittest.TestCase):
    def test_maximum_high_wins(self):
        dam = {
            "dem_level_m": 480.0,
            "target": {
                "maximum_high_m": 482.0,
                "normal_high_m": 481.0,
                "targets": [{"elevation_m": 481.5}],
            },
        }
        self.assertEqual(crest_elevation(dam), (482.0, "maximum_high_m"))

    def test_normal_high_then_targets_then_dem(self):
        dam = {
            "dem_level_m": 480.0,
            "target": {
                "maximum_high_m": None,
                "normal_high_m": 481.0,
                "targets": [{"elevation_m": 479.0}, {"elevation_m": 480.5}],
            },
        }
        self.assertEqual(crest_elevation(dam), (481.0, "normal_high_m"))

        dam2 = {
            "dem_level_m": 480.0,
            "target": {"targets": [{"elevation_m": 479.0}, {"elevation_m": 480.5}]},
        }
        self.assertEqual(crest_elevation(dam2), (480.5, "max_of_targets"))

        dam3 = {"dem_level_m": 480.25, "target": {}}
        self.assertEqual(crest_elevation(dam3), (480.25, "dem_level_m"))

    def test_none_when_missing(self):
        self.assertIsNone(crest_elevation({}))
        self.assertIsNone(crest_elevation({"target": {"maximum_high_m": None}}))

    def test_control_stage_wins(self):
        dam = {
            "control_m": 481.2,
            "control_source": "kiwis_median_m",
            "dem_level_m": 480.0,
            "target": {"maximum_high_m": 482.0},
            "invert_m": 470.0,
        }
        self.assertEqual(crest_elevation(dam), (481.2, "kiwis_median_m"))


class MatchedDams(unittest.TestCase):
    def test_loads_from_stats(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "sources.json"
            path.write_text(
                json.dumps(
                    {
                        "stats": {
                            "dams": {
                                "dams": [
                                    {"name": "A", "lake": "Lake A", "dem_level_m": 1.0},
                                    {"name": "B", "lake": "", "dem_level_m": 2.0},
                                    {"name": "C", "lake": "Lake C", "dem_level_m": 3.0},
                                ]
                            }
                        }
                    }
                ),
                encoding="utf-8",
            )
            matched = load_matched_dams(path)
            self.assertEqual([d["name"] for d in matched], ["A", "C"])

    def test_empty_missing_file(self):
        self.assertEqual(load_matched_dams(Path("/no/such/sources.json")), [])

    def test_geojson_inventory_wins(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            sources = root / "1_data" / "surfaces" / "sources.json"
            sources.parent.mkdir(parents=True)
            sources.write_text(
                json.dumps({"stats": {"dams": {"dams": [{"name": "From sources", "lake": "Old Lake"}]}}}),
                encoding="utf-8",
            )
            inventory = root / "1_data" / "dams" / "control_structures.geojson"
            inventory.parent.mkdir(parents=True)
            inventory.write_text(
                json.dumps(
                    {
                        "type": "FeatureCollection",
                        "features": [
                            {
                                "type": "Feature",
                                "properties": {
                                    "name": "Luther Dam",
                                    "lake": "Luther Lake",
                                    "control_m": 482.0,
                                    "control_source": "maximum_high_m",
                                },
                                "geometry": {"type": "Point", "coordinates": [-80.4, 43.9]},
                            },
                            {
                                "type": "Feature",
                                "properties": {"name": "Orphan weir", "lake": ""},
                                "geometry": {"type": "Point", "coordinates": [-80.5, 43.9]},
                            },
                        ],
                    }
                ),
                encoding="utf-8",
            )
            matched = load_matched_dams(sources)
            self.assertEqual([d["name"] for d in matched], ["Luther Dam"])
            self.assertEqual(matched[0]["control_m"], 482.0)


class DownstreamAndInstructions(unittest.TestCase):
    def test_downstream_outside_lake(self):
        # Fake lake geometry: Contains returns True for x < 50
        lake = MagicMock()
        lake.Buffer.return_value = lake

        def contains(pt):
            return pt.GetX() < 50.0

        lake.Contains.side_effect = contains
        lake.Intersects.side_effect = contains

        class FakePoint:
            def __init__(self):
                self._x = 0.0
                self._y = 0.0

            def AddPoint(self, x, y, z=0.0):
                self._x, self._y = x, y

            def GetX(self):
                return self._x

            def GetY(self):
                return self._y

        import osgeo.ogr as ogr_mod

        ogr_mod.wkbPoint = 1
        ogr_mod.Geometry = MagicMock(side_effect=lambda *_a, **_k: FakePoint())
        path = _FakePath(np.array([[10.0, 0.0], [40.0, 0.0], [60.0, 0.0], [90.0, 0.0]]))
        hit = _downstream_outside_lake([path], (40.0, 0.0), lake)
        self.assertEqual(hit, (60.0, 0.0))

    def test_instructions_text(self):
        s = FlowControlStructure(
            dam_name="Luther Dam",
            lake_name="Luther Lake",
            crest_m=482.0,
            crest_source="maximum_high_m",
            x_up=1.0,
            y_up=2.0,
            z_up=481.0,
            x_down=3.0,
            y_down=4.0,
            z_down=481.0,
        )
        text = instructions_text([s])
        self.assertIn("active domain", text)
        self.assertIn("swf", text)
        self.assertIn("swf drain return", text)
        self.assertIn("482.000000", text)
        self.assertIn(f"{DEFAULT_CONDUCTANCE:.6g}", text)
        self.assertIn("clear chosen cells", text)
        self.assertIn("choose cell at xyz", text)
        self.assertNotIn("invert=", text)

    def test_instructions_record_invert(self):
        s = FlowControlStructure(
            dam_name="Shand Dam",
            lake_name="Lake Belwood",
            crest_m=425.379,
            crest_source="maximum_high_m",
            x_up=1.0,
            y_up=2.0,
            z_up=420.0,
            x_down=3.0,
            y_down=4.0,
            z_down=420.0,
            invert_m=410.5,
            invert_source="bathymetry_bed",
        )
        text = instructions_text([s])
        self.assertIn("425.379000", text)
        self.assertIn("invert=410.500 (bathymetry_bed)", text)
        self.assertEqual(text.split("swf drain return")[1].split()[0], "425.379000")
        with tempfile.TemporaryDirectory() as tmp:
            out = write_flow_control_instructions(Path(tmp) / "SWF_FlowControlStructures.instructions", [s])
            self.assertTrue(out.is_file())
            self.assertEqual(out.read_text(encoding="utf-8"), text)


if __name__ == "__main__":
    unittest.main()
