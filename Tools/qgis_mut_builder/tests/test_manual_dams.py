"""Offline unit tests for manual dam crest / spill helpers."""

from __future__ import annotations

import json
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest.mock import MagicMock, patch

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

from core.flow_control import FlowControlStructure, instructions_text  # noqa: E402
from core.manual_dams import (  # noqa: E402
    CREST_NODE_SNAP_M,
    ManualDam,
    Z_MODE_CONSTANT,
    Z_MODE_DEM,
    apply_manual_crest_elevations,
    apply_overrides_to_elevations,
    crest_node_rows,
    densify_line,
    load_manual_dams,
    load_overrides,
    manual_crest_lines,
    manual_dams_for_flow_control,
    save_manual_dams,
    save_overrides,
)
from core.project import FocusArea, MeshSpec, Project  # noqa: E402


class DensifyAndPersist(unittest.TestCase):
    def test_densify_line(self):
        pts = densify_line([(0.0, 0.0), (100.0, 0.0)], 25.0)
        self.assertGreaterEqual(len(pts), 5)
        self.assertAlmostEqual(pts[0, 0], 0.0)
        self.assertAlmostEqual(pts[-1, 0], 100.0)

    def test_save_load_roundtrip(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            dams = [
                ManualDam(
                    name="Laurel Creek Dam",
                    crest_xy=[(100.0, 200.0), (150.0, 210.0), (200.0, 200.0)],
                    z_mode=Z_MODE_CONSTANT,
                    z_constant_m=343.2,
                    top_of_dam_m=343.2,
                    summer_level_m=342.5,
                    winter_level_m=339.2,
                    winter_from="12-01",
                    winter_to="03-31",
                    summer_from="04-01",
                    summer_to="11-30",
                    conductance=1.0e6,
                    control_m=342.5,
                    lake="Laurel Creek Reservoir",
                    spill_xy=(120.0, 205.0),
                    return_xy=(250.0, 180.0),
                )
            ]
            path = save_manual_dams(project, dams)
            self.assertTrue(path.is_file())
            loaded = load_manual_dams(project)
            self.assertEqual(len(loaded), 1)
            dam = loaded[0]
            self.assertEqual(dam.name, "Laurel Creek Dam")
            self.assertEqual(dam.z_mode, Z_MODE_CONSTANT)
            self.assertAlmostEqual(dam.z_constant_m, 343.2)
            self.assertAlmostEqual(dam.top_of_dam_m, 343.2)
            self.assertAlmostEqual(dam.summer_level_m, 342.5)
            self.assertAlmostEqual(dam.winter_level_m, 339.2)
            self.assertEqual(dam.winter_from, "12-01")
            self.assertEqual(dam.winter_to, "03-31")
            self.assertEqual(dam.summer_from, "04-01")
            self.assertEqual(dam.summer_to, "11-30")
            self.assertAlmostEqual(dam.conductance, 1.0e6)
            self.assertAlmostEqual(dam.control_m, 342.5)
            self.assertEqual(len(dam.crest_xy), 3)
            self.assertEqual(dam.spill_xy, (120.0, 205.0))
            self.assertEqual(dam.return_xy, (250.0, 180.0))
            project.options.include_dams = False
            self.assertEqual(manual_crest_lines(project), [])
            project.options.include_dams = True
            lines = manual_crest_lines(project)
            self.assertEqual(len(lines), 1)
            self.assertEqual(lines[0][0], "Laurel Creek Dam")
            self.assertEqual(len(lines[0][1]), 3)
            self.assertAlmostEqual(float(lines[0][1][1, 0]), 150.0)

    def test_old_control_stage_becomes_summer_level(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            path = save_manual_dams(
                project,
                [ManualDam(name="Laurel", crest_xy=[(0.0, 0.0), (1.0, 1.0)], control_m=342.4)],
            )
            # An older file stored the stage as control_m and had no summer_level_m key.
            text = path.read_text(encoding="utf-8").replace('"summer_level_m": null', '"summer_upper_m": 342.4')
            path.write_text(text, encoding="utf-8")
            loaded = load_manual_dams(project)
            self.assertAlmostEqual(loaded[0].summer_level_m, 342.4)
            self.assertAlmostEqual(loaded[0].control_m, 342.4)

    def test_winter_only_does_not_become_summer(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            save_manual_dams(
                project,
                [ManualDam(name="Laurel", crest_xy=[(0.0, 0.0), (1.0, 1.0)], winter_level_m=339.24)],
            )
            loaded = load_manual_dams(project)
            self.assertIsNone(loaded[0].summer_level_m)
            self.assertAlmostEqual(loaded[0].winter_level_m, 339.24)
            self.assertAlmostEqual(loaded[0].control_m, 339.24)

    def test_include_flags_follow_files_already_on_disk(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            lakes = project.surfaces_dir
            lakes.mkdir(parents=True)
            (lakes / "lakes.geojson").write_text("{}\n", encoding="utf-8")
            path = project.save()
            text = path.read_text(encoding="utf-8")
            kept = []
            for line in text.splitlines(keepends=True):
                if line.strip().startswith("include_"):
                    continue
                kept.append(line)
            path.write_text("".join(kept), encoding="utf-8")
            opened = Project.load(path)
            self.assertTrue(opened.options.include_lakes)
            self.assertFalse(opened.options.include_streams)
            self.assertFalse(opened.options.include_dams)

    def test_find_dams_does_not_touch_manual_file(self):
        """Inventory write path is a different filename; manual file survives."""
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            save_manual_dams(project, [ManualDam(name="Keep", crest_xy=[(0, 0), (1, 1)], control_m=10.0)])
            inv = Path(tmp) / "1_data" / "dams" / "control_structures.geojson"
            inv.parent.mkdir(parents=True, exist_ok=True)
            inv.write_text('{"type":"FeatureCollection","features":[]}\n', encoding="utf-8")
            self.assertTrue((Path(tmp) / "1_data" / "dams" / "manual_dams.geojson").is_file())
            self.assertEqual(load_manual_dams(project)[0].name, "Keep")


class OverridesAndFlowControl(unittest.TestCase):
    def test_crest_nodes_are_the_polyline_not_the_regional_neighbourhood(self):
        # A 500 m regional mesh used to snap every node within 300 m up to the crest.
        line = np.array([[0.0, 0.0], [100.0, 0.0]])
        node_xy = np.array(
            [
                [0.0, 0.0],
                [50.0, 0.0],
                [100.0, 0.0],
                [50.0, 2.5],
                [50.0, 40.0],
                [50.0, 300.0],
            ]
        )
        samples = np.array([[0.0, 0.0], [100.0, 0.0]])
        sample_z = np.array([343.2, 343.2])
        self.assertEqual(CREST_NODE_SNAP_M, 3.0)
        _mask, rows = crest_node_rows(node_xy, line, samples, sample_z, CREST_NODE_SNAP_M)
        self.assertEqual([row["node"] for row in rows], [0, 1, 2, 3])
        self.assertTrue(all(abs(row["z"] - 343.2) < 1e-9 for row in rows))

    def test_write_assigns_top_of_dam_on_the_crest_only(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            project.options.include_dams = True
            save_manual_dams(
                project,
                [
                    ManualDam(
                        name="Laurel Dam",
                        crest_xy=[(0.0, 0.0), (100.0, 0.0)],
                        z_mode=Z_MODE_CONSTANT,
                        z_constant_m=343.2,
                        top_of_dam_m=343.2,
                    )
                ],
            )
            # A stale override from the old 300 m snap must not be reapplied by node number.
            save_overrides(project, {"Laurel Dam": [{"node": 4, "x": 50.0, "y": 300.0, "z": 343.2}]})
            node_xy = np.array([[0.0, 0.0], [50.0, 0.0], [100.0, 0.0], [50.0, 40.0], [50.0, 300.0]])
            z = np.array([330.0, 331.0, 332.0, 320.0, 310.0])
            n = apply_manual_crest_elevations(project, node_xy, z, spacing_m=25.0)
            self.assertEqual(n, 3)
            self.assertAlmostEqual(z[0], 343.2)
            self.assertAlmostEqual(z[1], 343.2)
            self.assertAlmostEqual(z[2], 343.2)
            self.assertAlmostEqual(z[3], 320.0)
            self.assertAlmostEqual(z[4], 310.0)
            saved = load_overrides(project)["Laurel Dam"]
            self.assertEqual(sorted(row["node"] for row in saved), [0, 1, 2])

    def test_apply_overrides_to_elevations(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            save_overrides(
                project,
                {"Laurel": [{"node": 1, "x": 0, "y": 0, "z": 343.5}, {"node": 3, "x": 1, "y": 1, "z": 344.0}]},
            )
            z = np.array([300.0, 301.0, 302.0, 303.0, 304.0])
            n = apply_overrides_to_elevations(project, z)
            self.assertEqual(n, 2)
            self.assertAlmostEqual(z[1], 343.5)
            self.assertAlmostEqual(z[3], 344.0)
            self.assertAlmostEqual(z[0], 300.0)

    def test_manual_dams_for_flow_control(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            save_manual_dams(
                project,
                [
                    ManualDam(
                        name="A",
                        crest_xy=[(0, 0), (10, 0)],
                        control_m=342.0,
                        spill_xy=(1, 1),
                        return_xy=(20, 0),
                    ),
                    ManualDam(name="B", crest_xy=[(0, 0), (1, 1)]),  # no control stage
                ],
            )
            rows = manual_dams_for_flow_control(project)
            self.assertEqual(len(rows), 1)
            self.assertEqual(rows[0]["name"], "A")
            self.assertTrue(rows[0]["manual"])
            self.assertEqual(rows[0]["spill_xy"], (1.0, 1.0))
            self.assertEqual(rows[0]["return_xy"], (20.0, 0.0))

    def test_instructions_use_spill_return_xy(self):
        s = FlowControlStructure(
            dam_name="Laurel Creek Dam",
            lake_name="Laurel Creek Reservoir",
            crest_m=342.23,
            crest_source="manual",
            x_up=100.0,
            y_up=200.0,
            z_up=340.0,
            x_down=300.0,
            y_down=150.0,
            z_down=340.0,
        )
        text = instructions_text([s])
        self.assertIn("drain return name", text)
        self.assertIn("Laurel Creek Dam", text)
        self.assertLess(text.index("drain return name"), text.index("swf drain return"))
        self.assertIn("100.000000 200.000000 340.000000", text)
        self.assertIn("300.000000 150.000000 340.000000", text)
        self.assertIn("342.230000", text)

    def test_best_ground_dem_prefers_focus(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp, epsg=32617)
            surfaces = Path(tmp) / "1_data" / "surfaces"
            surfaces.mkdir(parents=True)
            regional = surfaces / "ground_top.tif"
            regional.write_bytes(b"regional")
            focus = FocusArea(
                name="Laurel lake",
                mode="rectangle",
                status="built",
                resolution_m=1.0,
                boundary_file=str(Path(tmp) / "1_data" / "focus" / "Laurel_lake" / "focus_boundary.geojson"),
            )
            project.focus_areas = [focus]
            focus_dir = Path(tmp) / "1_data" / "focus" / "Laurel_lake"
            focus_dir.mkdir(parents=True)
            dem = focus_dir / "ground_top_1m.tif"
            dem.write_bytes(b"focus")
            # Boundary that contains the crest samples
            (focus_dir / "focus_boundary.geojson").write_text(
                json.dumps(
                    {
                        "type": "FeatureCollection",
                        "features": [
                            {
                                "type": "Feature",
                                "properties": {},
                                "geometry": {
                                    "type": "Polygon",
                                    "coordinates": [
                                        [[0, 0], [100, 0], [100, 100], [0, 100], [0, 0]]
                                    ],
                                },
                            }
                        ],
                    }
                ),
                encoding="utf-8",
            )
            from core.manual_dams import best_ground_dem

            with patch("core.manual_dams.boundary_wkt", create=True):
                # best_ground_dem imports boundary_wkt inside _fraction_inside_boundary
                with patch("core.boundary.boundary_wkt", return_value="POLYGON ((0 0, 100 0, 100 100, 0 100, 0 0))"):
                    path, label = best_ground_dem(project, [(50.0, 50.0), (60.0, 50.0)])
            self.assertEqual(path, dem)
            self.assertIn("focus", label.lower())


if __name__ == "__main__":
    unittest.main()
