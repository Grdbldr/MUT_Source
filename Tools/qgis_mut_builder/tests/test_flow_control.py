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
    nearest_lake_node,
    season_drain_elevation,
    seasonal_dam_status,
    winter_operating_level,
    write_flow_control_instructions,
    _downstream_outside_lake,
    _merge_manual_dams,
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


class WinterDrainCell(unittest.TestCase):
    def test_manual_winter_level(self):
        self.assertEqual(
            winter_operating_level({"winter_level_m": 339.24, "control_m": 342.5}),
            (339.24, "winter_level_m"),
        )

    def test_winter_monthly_median(self):
        dam = {
            "levels": {
                "monthly_median_m": {
                    "12": 339.373,
                    "1": 339.42,
                    "2": 339.434,
                    "7": 342.3,
                }
            }
        }
        elev, src = winter_operating_level(dam)
        self.assertEqual(src, "winter_monthly_median")
        self.assertAlmostEqual(elev, float(np.median([339.373, 339.42, 339.434])))

    def test_no_winter_without_a_record(self):
        self.assertIsNone(winter_operating_level({"control_m": 323.6}))

    def test_manual_winter_merges_onto_inventory(self):
        inventory = [
            {
                "name": "Laurel Creek Dam",
                "lake": "Laurel Creek Reservoir",
                "control_m": 342.233,
                "lon": -80.57,
                "lat": 43.48,
            }
        ]
        manual = [
            {
                "name": "Laurel Dam",
                "manual": True,
                "control_m": 342.5,
                "winter_level_m": 339.24,
                "crest_xy": [(0.0, 0.0), (1.0, 1.0)],
            }
        ]
        merged = _merge_manual_dams(inventory, manual)
        self.assertEqual(len(merged), 1)
        self.assertEqual(merged[0]["name"], "Laurel Creek Dam")
        self.assertEqual(merged[0]["winter_level_m"], 339.24)
        self.assertEqual(merged[0]["lon"], -80.57)

    def test_manual_dates_and_conductance_merge(self):
        inventory = [{"name": "Laurel Creek Dam", "lake": "Laurel Creek Reservoir", "control_m": 342.2}]
        manual = [
            {
                "name": "Laurel Dam",
                "summer_level_m": 342.5,
                "winter_from": "12-01",
                "winter_to": "03-31",
                "summer_from": "04-01",
                "summer_to": "11-30",
                "conductance": 1.0e6,
            }
        ]
        merged = _merge_manual_dams(inventory, manual)
        self.assertEqual(len(merged), 1)
        self.assertEqual(merged[0]["summer_level_m"], 342.5)
        self.assertEqual(merged[0]["winter_from"], "12-01")
        self.assertEqual(merged[0]["summer_to"], "11-30")
        self.assertEqual(merged[0]["conductance"], 1.0e6)

    def test_unmatched_manual_is_kept(self):
        inventory = [{"name": "Silver Lake Dam", "lake": "Silver Lake"}]
        manual = [{"name": "Other Weir", "winter_level_m": 10.0, "manual": True}]
        merged = _merge_manual_dams(inventory, manual)
        self.assertEqual([row["name"] for row in merged], ["Silver Lake Dam", "Other Weir"])

    def test_nearest_lake_node_skips_crest_above_winter(self):
        lake = MagicMock()

        def contains(pt):
            return pt.GetX() >= 0.0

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

        import osgeo.ogr as ogr_mod

        ogr_mod.wkbPoint = 1
        ogr_mod.Geometry = MagicMock(side_effect=lambda *_a, **_k: FakePoint())
        xy = np.array(
            [
                [1.0, 0.0],
                [2.0, 0.0],
                [8.0, 0.0],
                [40.0, 0.0],
                [-5.0, 0.0],
            ]
        )
        z = np.array([343.0, 342.0, 336.0, 330.0, 330.0])
        hit = nearest_lake_node(xy, z, lake, (0.0, 0.0), 339.24)
        self.assertEqual(hit, (8.0, 0.0, 336.0))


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
            summer_level_m=482.5,
            winter_from="12-01",
            winter_to="03-31",
            summer_from="04-01",
            summer_to="11-30",
        )
        text = instructions_text([s])
        self.assertIn("active domain", text)
        self.assertIn("swf", text)
        self.assertIn("drain return name", text)
        self.assertIn("Luther Dam", text)
        self.assertLess(text.index("drain return name"), text.index("swf drain return"))
        self.assertIn("swf drain return", text)
        self.assertIn("482.000000", text)
        self.assertIn("1000000", text)
        self.assertIn("summer=482.500", text)
        self.assertIn("winter_dates=12-01..03-31", text)
        self.assertIn("summer_dates=04-01..11-30", text)
        self.assertEqual(DEFAULT_CONDUCTANCE, 1.0e6)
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


class SeasonDrainElevation(unittest.TestCase):
    def test_laurel_months(self):
        winter, summer = 339.24, 342.5
        windows = ("10-15", "03-02", "03-03", "10-15")
        jan, why_jan = season_drain_elevation(2020, 1, winter, summer, *windows)
        mar, why_mar = season_drain_elevation(2020, 3, winter, summer, *windows)
        oct_, why_oct = season_drain_elevation(2020, 10, winter, summer, *windows)
        self.assertEqual(why_jan, "winter")
        self.assertAlmostEqual(jan, winter)
        self.assertEqual(why_mar, "summer")
        self.assertAlmostEqual(mar, summer)
        self.assertEqual(why_oct, "winter")
        self.assertAlmostEqual(oct_, winter)

    def test_outside_month_uses_winter(self):
        elev, why = season_drain_elevation(2020, 6, 10.0, 12.0, "01-01", "01-31", "12-01", "12-31")
        self.assertEqual(why, "outside")
        self.assertAlmostEqual(elev, 10.0)

    def test_incomplete_dates_are_not_seasonal(self):
        dam = FlowControlStructure(
            dam_name="Laurel Creek Dam",
            lake_name="Laurel",
            crest_m=339.24,
            crest_source="winter_level_m",
            x_up=0.0, y_up=0.0, z_up=0.0,
            x_down=1.0, y_down=1.0, z_down=0.0,
            summer_level_m=342.5,
            winter_from="10-15",
            winter_to="03-02",
        )
        self.assertEqual(seasonal_dam_status(dam), "incomplete")


if __name__ == "__main__":
    unittest.main()
