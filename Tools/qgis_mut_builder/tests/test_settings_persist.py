"""Round-trip dialog settings through Project YAML and merge helpers.

Run from the plugin folder:

    python -m pytest tests/test_settings_persist.py -q
    python tests/test_settings_persist.py
"""

from __future__ import annotations

import math
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest.mock import MagicMock

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

# Offline tests must not require QGIS / GDAL Python bindings.
if "osgeo" not in sys.modules:
    osgeo = types.ModuleType("osgeo")
    osgeo.osr = MagicMock()
    osgeo.ogr = MagicMock()
    osgeo.gdal = MagicMock()
    sys.modules["osgeo"] = osgeo
    sys.modules["osgeo.osr"] = osgeo.osr
    sys.modules["osgeo.ogr"] = osgeo.ogr
    sys.modules["osgeo.gdal"] = osgeo.gdal

from core.mesh import estimated_count, estimated_spacing, effective_target_spacing  # noqa: E402
from core.project import FocusArea, MeshSpec, ModelSpec, Project, StreamOptions  # noqa: E402
from core.settings_persist import (  # noqa: E402
    merge_focus_settings,
    merge_mesh_gridding,
    merge_mesh_streams,
    merge_model_settings,
    merge_swf_refine,
    pick_saved_name,
)


def _sample_project(folder: Path) -> Project:
    return Project(
        name="Demo",
        lat=43.5,
        lon=-80.5,
        output_folder=str(folder),
        description="test",
        meshes=[
            MeshSpec(
                name="Regional",
                boundary_spacing_m=250.0,
                target_element_size_m=400.0,
                interior_points=4000,
                boundary_tolerance_m=5.0,
                smoothing_iterations=8,
                smoothing_tolerance_m=0.02,
                streams=StreamOptions(source="osm", levels=3, min_length_km=2.0, spacing_m=100.0),
                stream_mode="mapped",
                swf_stream_cell_m=200.0,
                swf_lake_cell_m=200.0,
                swf_dam_cell_m=50.0,
                status="built",
            )
        ],
        models=[
            ModelSpec(
                name="Regional",
                mesh="Regional",
                include_swf=True,
                include_cln=False,
                include_stream_nchos=True,
                climate="transient",
                lake_level_obs=False,
                flow_control_structures=True,
                initial_heads="surface",
                status="built",
            )
        ],
        focus_areas=[
            FocusArea(name="Luther", mode="rectangle", margin_m=150.0, resolution_m=2.0, status="defined")
        ],
    )


class PickSavedName(unittest.TestCase):
    def test_prefers_last_when_present(self):
        self.assertEqual(pick_saved_name(["A", "B"], "B"), "B")

    def test_falls_back_to_first(self):
        self.assertEqual(pick_saved_name(["A", "B"], "Z"), "A")

    def test_empty(self):
        self.assertEqual(pick_saved_name([], "Z"), "")


class SpacingHelpers(unittest.TestCase):
    def test_estimated_count_inverts_spacing(self):
        area = 1.0e8
        h = estimated_spacing(area, 5000)
        n = estimated_count(area, h)
        self.assertAlmostEqual(n, 5000, delta=2)

    def test_effective_target_prefers_metres(self):
        spec = MeshSpec(name="X", target_element_size_m=500.0, interior_points=100)
        self.assertEqual(effective_target_spacing(spec, 1.0e8), 500.0)

    def test_effective_target_legacy_points(self):
        spec = MeshSpec(name="X", target_element_size_m=0.0, interior_points=4000)
        area = 1.0e8
        self.assertAlmostEqual(effective_target_spacing(spec, area), estimated_spacing(area, 4000))


class MergeHelpers(unittest.TestCase):
    def test_merge_mesh_gridding_preserves_streams_and_swf(self):
        existing = MeshSpec(
            name="Regional",
            boundary_spacing_m=300.0,
            streams=StreamOptions(source="ohn", levels=2),
            stream_mode="embedded",
            cln_xyz_file="Streams_CLN.xyzList",
            swf_stream_cell_m=150.0,
            swf_lake_cell_m=180.0,
            swf_lake_edge_cell_m=80.0,
            swf_dam_cell_m=40.0,
            coincident_surface=True,
            status="built",
        )
        merged = merge_mesh_gridding(
            existing,
            name="Regional",
            boundary_spacing_m=200.0,
            boundary_tolerance_m=1.0,
            target_element_size_m=450.0,
            smoothing_iterations=5,
            smoothing_tolerance_m=0.05,
        )
        self.assertEqual(merged.boundary_spacing_m, 200.0)
        self.assertEqual(merged.target_element_size_m, 450.0)
        self.assertEqual(merged.stream_mode, "embedded")
        self.assertIsNotNone(merged.streams)
        self.assertEqual(merged.streams.source, "ohn")
        self.assertEqual(merged.cln_xyz_file, "Streams_CLN.xyzList")
        self.assertEqual(merged.swf_stream_cell_m, 150.0)
        self.assertEqual(merged.swf_lake_cell_m, 180.0)
        self.assertEqual(merged.swf_dam_cell_m, 40.0)
        self.assertEqual(merged.swf_lake_edge_cell_m, 80.0)
        self.assertTrue(merged.coincident_surface)
        self.assertEqual(merged.status, "built")

    def test_merge_mesh_gridding_new_mesh(self):
        merged = merge_mesh_gridding(
            None,
            name="New",
            boundary_spacing_m=100.0,
            boundary_tolerance_m=0.0,
            target_element_size_m=500.0,
            smoothing_iterations=10,
            smoothing_tolerance_m=0.01,
        )
        self.assertEqual(merged.name, "New")
        self.assertIsNone(merged.streams)
        self.assertEqual(merged.stream_mode, "none")
        self.assertEqual(merged.swf_stream_cell_m, 200.0)
        self.assertEqual(merged.swf_lake_cell_m, 200.0)
        self.assertEqual(merged.swf_dam_cell_m, 50.0)
        self.assertEqual(merged.swf_lake_edge_cell_m, 0.0)
        self.assertFalse(merged.coincident_surface)

    def test_merge_swf_refine(self):
        existing = MeshSpec(name="Regional", boundary_spacing_m=300.0, status="built")
        opts = StreamOptions(source="dem", levels=4, dem_threshold_km2=5.0)
        merged = merge_swf_refine(
            existing,
            swf_stream_cell_m=200.0,
            swf_lake_cell_m=200.0,
            swf_dam_cell_m=50.0,
            streams=opts,
            stream_mode="mapped",
        )
        self.assertEqual(merged.stream_mode, "mapped")
        self.assertEqual(merged.streams.levels, 4)
        self.assertEqual(merged.swf_dam_cell_m, 50.0)
        self.assertEqual(merged.boundary_spacing_m, 300.0)

    def test_merge_mesh_streams(self):
        existing = MeshSpec(name="Regional", boundary_spacing_m=300.0, status="built")
        opts = StreamOptions(source="dem", levels=4, dem_threshold_km2=5.0)
        merged = merge_mesh_streams(existing, opts, "cln")
        self.assertEqual(merged.stream_mode, "cln")
        self.assertEqual(merged.streams.levels, 4)
        self.assertEqual(merged.boundary_spacing_m, 300.0)
        self.assertEqual(merged.status, "built")

    def test_merge_model_settings_keeps_status(self):
        existing = ModelSpec(name="Regional", mesh="Regional", status="built", climate="average")
        merged = merge_model_settings(
            existing,
            name="Regional",
            mesh="Regional",
            include_swf=False,
            include_cln=True,
            include_stream_nchos=False,
            climate="none",
            recharge_mm_per_yr=0.0,
            lake_level_obs=False,
            flow_control_structures=False,
            initial_heads="hydro",
        )
        self.assertEqual(merged.status, "built")
        self.assertEqual(merged.climate, "none")
        self.assertEqual(merged.recharge_mm_per_yr, 0.0)
        self.assertFalse(merged.include_swf)

    def test_merge_specified_recharge(self):
        existing = ModelSpec(name="Regional", mesh="Regional", status="built", climate="average")
        merged = merge_model_settings(
            existing,
            name="Regional",
            mesh="Regional",
            include_swf=True,
            include_cln=False,
            include_stream_nchos=True,
            climate="specified",
            recharge_mm_per_yr=180.0,
            lake_level_obs=True,
            flow_control_structures=False,
            initial_heads="hydro",
        )
        self.assertEqual(merged.climate, "specified")
        self.assertEqual(merged.recharge_mm_per_yr, 180.0)
        self.assertEqual(merged.status, "built")

    def test_merge_restart_source(self):
        merged = merge_model_settings(
            None,
            name="Fine",
            mesh="Regional",
            include_swf=True,
            include_cln=False,
            include_stream_nchos=True,
            climate="gauge",
            recharge_mm_per_yr=0.0,
            lake_level_obs=True,
            flow_control_structures=False,
            initial_heads="restart",
            restart_source=r"C:\Models\coarse",
        )
        self.assertEqual(merged.initial_heads, "restart")
        self.assertEqual(merged.restart_source, r"C:\Models\coarse")
        self.assertEqual(merged.status, "defined")

    def test_merge_focus_settings(self):
        existing = FocusArea(name="Luther", margin_m=200.0, resolution_m=1.0, status="built")
        merged = merge_focus_settings(existing, margin_m=50.0, resolution_m=2.0)
        self.assertEqual(merged.margin_m, 50.0)
        self.assertEqual(merged.resolution_m, 2.0)
        self.assertEqual(merged.status, "built")


class ProjectYamlRoundTrip(unittest.TestCase):
    def test_save_load_preserves_dialog_fields(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            project = _sample_project(folder)
            path = project.save()
            loaded = Project.load(path)
            mesh = loaded.get_mesh("Regional")
            self.assertIsNotNone(mesh)
            self.assertEqual(mesh.boundary_spacing_m, 250.0)
            self.assertEqual(mesh.target_element_size_m, 400.0)
            self.assertEqual(mesh.swf_stream_cell_m, 200.0)
            self.assertEqual(mesh.swf_lake_cell_m, 200.0)
            self.assertEqual(mesh.swf_dam_cell_m, 50.0)
            self.assertEqual(mesh.stream_mode, "mapped")
            self.assertEqual(mesh.streams.levels, 3)
            model = loaded.get_model("Regional")
            self.assertIsNotNone(model)
            self.assertEqual(model.climate, "transient")
            self.assertFalse(model.include_cln)
            self.assertFalse(model.lake_level_obs)
            self.assertTrue(model.flow_control_structures)
            self.assertEqual(model.initial_heads, "surface")
            self.assertEqual(model.restart_source, "")
            self.assertEqual(model.recharge_mm_per_yr, 0.0)
            focus = loaded.get_focus("Luther")
            self.assertIsNotNone(focus)
            self.assertEqual(focus.margin_m, 150.0)
            self.assertEqual(focus.resolution_m, 2.0)

    def test_specified_recharge_round_trip(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            project = _sample_project(folder)
            project.models[0].climate = "specified"
            project.models[0].recharge_mm_per_yr = 180.0
            loaded = Project.load(project.save())
            model = loaded.get_model("Regional")
            self.assertIsNotNone(model)
            self.assertEqual(model.climate, "specified")
            self.assertEqual(model.recharge_mm_per_yr, 180.0)

    def test_restart_source_round_trip(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            project = _sample_project(folder)
            project.models[0].initial_heads = "restart"
            project.models[0].restart_source = r"C:\Models\coarse"
            loaded = Project.load(project.save())
            model = loaded.get_model("Regional")
            self.assertIsNotNone(model)
            self.assertEqual(model.initial_heads, "restart")
            self.assertEqual(model.restart_source, r"C:\Models\coarse")

    def test_model_defaults_to_gauge(self):
        model = ModelSpec(name="Regional", mesh="Regional")
        self.assertEqual(model.climate, "gauge")
        self.assertEqual(model.recharge_mm_per_yr, 0.0)
        self.assertEqual(model.initial_heads, "surface")

    def test_saved_initial_heads_kept_when_key_present(self):
        """A missing initial_heads key uses surface; an explicit stored choice is kept."""
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            loaded = Project.from_dict(
                {
                    "name": "Demo",
                    "lat": 43.5,
                    "lon": -80.5,
                    "output_folder": str(folder),
                    "models": [
                        {"name": "Kept", "mesh": "Regional", "initial_heads": "hydro"},
                        {"name": "Unset", "mesh": "Regional"},
                    ],
                }
            )
            kept = loaded.get_model("Kept")
            unset = loaded.get_model("Unset")
            self.assertIsNotNone(kept)
            self.assertIsNotNone(unset)
            self.assertEqual(kept.initial_heads, "hydro")
            self.assertEqual(unset.initial_heads, "surface")
            again = Project.load(loaded.save())
            self.assertEqual(again.get_model("Kept").initial_heads, "hydro")
            self.assertEqual(again.get_model("Unset").initial_heads, "surface")

    def test_headless_build_defaults_initial_heads_to_surface(self):
        from run_headless import parse_args

        omitted = parse_args(["build", "project.yaml", "--mesh", "Regional", "--name", "Regional"])
        self.assertEqual(omitted.initial_heads, "surface")
        chosen = parse_args(
            [
                "build",
                "project.yaml",
                "--mesh",
                "Regional",
                "--name",
                "Regional",
                "--initial-heads",
                "hydro",
            ]
        )
        self.assertEqual(chosen.initial_heads, "hydro")

    def test_units_default_and_round_trip(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            legacy = Project.from_dict({"name": "Demo", "lat": 43.5, "lon": -80.5, "output_folder": str(folder)})
            self.assertEqual(legacy.length_units, "meters")
            self.assertEqual(legacy.time_units, "days")
            legacy.length_units = "feet"
            legacy.time_units = "hours"
            loaded = Project.load(legacy.save())
            self.assertEqual(loaded.length_units, "feet")
            self.assertEqual(loaded.time_units, "hours")

    def test_legacy_interior_points_yaml_sets_zero_target(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            raw = {
                "name": "Demo",
                "lat": 43.5,
                "lon": -80.5,
                "output_folder": str(folder),
                "meshes": [
                    {
                        "name": "Legacy",
                        "boundary_spacing_m": 300.0,
                        "interior_points": 5000,
                        "status": "defined",
                    }
                ],
            }
            project = Project.from_dict(raw)
            mesh = project.get_mesh("Legacy")
            self.assertIsNotNone(mesh)
            self.assertEqual(mesh.target_element_size_m, 0.0)
            self.assertEqual(mesh.interior_points, 5000)
            h = effective_target_spacing(mesh, 1.0e8)
            self.assertTrue(math.isfinite(h) and h > 0.0)

    def test_set_mesh_after_gridding_edit_round_trips(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            project = _sample_project(folder)
            existing = project.get_mesh("Regional")
            updated = merge_mesh_gridding(
                existing,
                name="Regional",
                boundary_spacing_m=175.0,
                boundary_tolerance_m=2.0,
                target_element_size_m=350.0,
                smoothing_iterations=7,
                smoothing_tolerance_m=0.03,
            )
            project.set_mesh(updated)
            project.save()
            loaded = Project.load(project.yaml_path)
            mesh = loaded.get_mesh("Regional")
            self.assertEqual(mesh.boundary_spacing_m, 175.0)
            self.assertEqual(mesh.target_element_size_m, 350.0)
            self.assertEqual(mesh.stream_mode, "mapped")
            self.assertEqual(mesh.streams.source, "osm")

    def test_wizard_style_rebuild_keeps_meshes_and_models(self):
        """Mirror wizard build_project: carry meshes/models from a loaded project."""
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            project = _sample_project(folder)
            project.save()
            loaded = Project.load(project.yaml_path)
            rebuilt = Project(
                name=loaded.name,
                lat=loaded.lat,
                lon=loaded.lon,
                output_folder=loaded.output_folder,
                meshes=list(loaded.meshes),
                models=list(loaded.models),
                focus_areas=list(loaded.focus_areas),
            )
            self.assertEqual(len(rebuilt.meshes), 1)
            self.assertEqual(rebuilt.meshes[0].target_element_size_m, 400.0)
            self.assertEqual(len(rebuilt.models), 1)

    def test_stale_save_keeps_records_from_the_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            _sample_project(folder).save()
            stale = Project(
                name="Demo",
                lat=43.5,
                lon=-80.5,
                output_folder=str(folder),
                description="stale",
                focus_areas=[FocusArea(name="Lakes", mode="rectangle", status="built")],
            )
            stale.save()
            loaded = Project.load(folder / "project.yaml")
            self.assertIsNotNone(loaded.get_mesh("Regional"))
            self.assertIsNotNone(loaded.get_model("Regional"))
            self.assertIsNotNone(loaded.get_focus("Luther"))
            self.assertIsNotNone(loaded.get_focus("Lakes"))

    def test_load_adopts_built_mesh_for_gauge_recharge(self):
        import json
        from dataclasses import asdict

        from core.mut_build import gauge_uniform_recharge

        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            Project(name="Demo", lat=43.5, lon=-80.5, output_folder=str(folder)).save()
            spec = MeshSpec(name="Regional", status="built", stream_mode="embedded")
            mesh_dir = folder / "2_mesh" / spec.slug
            mesh_dir.mkdir(parents=True)
            (mesh_dir / f"{spec.slug}.grd").write_text("", encoding="utf-8")
            summary = {
                "mesh": asdict(spec),
                "stats": {"final": {"area_m2": {"total": 86400.0}}},
            }
            (mesh_dir / "mesh.json").write_text(json.dumps(summary), encoding="utf-8")
            flows = folder / "1_data" / "flows"
            flows.mkdir(parents=True)
            (flows / "flows.json").write_text(
                json.dumps({
                    "gauges": [{
                        "agency": "eccc",
                        "station_id": "02GA024",
                        "station_name": "LAUREL CREEK AT WATERLOO",
                        "lta": {"mean_m3s": 1.0},
                    }]
                }),
                encoding="utf-8",
            )
            loaded = Project.load(folder / "project.yaml")
            self.assertEqual([mesh.name for mesh in loaded.meshes], ["Regional"])
            info = gauge_uniform_recharge(loaded, loaded.get_mesh("Regional"))
            self.assertIsNotNone(info)
            self.assertEqual(info["gauge"]["station_id"], "02GA024")
            self.assertAlmostEqual(info["q_m3s"], 1.0)
            self.assertAlmostEqual(info["area_m2"], 86400.0)
            self.assertAlmostEqual(info["rate_m_per_d"], 1.0)

            stale = Project(name="Demo", lat=43.5, lon=-80.5, output_folder=str(folder))
            stale.save()
            rewritten = Project.load(folder / "project.yaml")
            self.assertIsNotNone(rewritten.get_mesh("Regional"))


if __name__ == "__main__":
    unittest.main()
