"""Round-trip dialog settings through Project YAML and merge helpers.

Run from the plugin folder:

    python -m pytest tests/test_settings_persist.py -q
    python tests/test_settings_persist.py
"""

from __future__ import annotations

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

from core.project import FocusArea, MeshSpec, ModelSpec, Project, StreamOptions  # noqa: E402
from core.settings_persist import (  # noqa: E402
    merge_focus_settings,
    merge_mesh_gridding,
    merge_mesh_streams,
    merge_model_settings,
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
                interior_points=4000,
                boundary_tolerance_m=5.0,
                smoothing_iterations=8,
                smoothing_tolerance_m=0.02,
                streams=StreamOptions(source="osm", levels=3, min_length_km=2.0, spacing_m=100.0),
                stream_mode="mapped",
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


class MergeHelpers(unittest.TestCase):
    def test_merge_mesh_gridding_preserves_streams(self):
        existing = MeshSpec(
            name="Regional",
            boundary_spacing_m=300.0,
            streams=StreamOptions(source="ohn", levels=2),
            stream_mode="embedded",
            cln_xyz_file="Streams_CLN.xyzList",
            status="built",
        )
        merged = merge_mesh_gridding(
            existing,
            name="Regional",
            boundary_spacing_m=200.0,
            boundary_tolerance_m=1.0,
            interior_points=8000,
            smoothing_iterations=5,
            smoothing_tolerance_m=0.05,
        )
        self.assertEqual(merged.boundary_spacing_m, 200.0)
        self.assertEqual(merged.interior_points, 8000)
        self.assertEqual(merged.stream_mode, "embedded")
        self.assertIsNotNone(merged.streams)
        self.assertEqual(merged.streams.source, "ohn")
        self.assertEqual(merged.cln_xyz_file, "Streams_CLN.xyzList")
        self.assertEqual(merged.status, "built")

    def test_merge_mesh_gridding_new_mesh(self):
        merged = merge_mesh_gridding(
            None,
            name="New",
            boundary_spacing_m=100.0,
            boundary_tolerance_m=0.0,
            interior_points=1000,
            smoothing_iterations=10,
            smoothing_tolerance_m=0.01,
        )
        self.assertEqual(merged.name, "New")
        self.assertIsNone(merged.streams)
        self.assertEqual(merged.stream_mode, "none")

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
            lake_level_obs=False,
            flow_control_structures=False,
            initial_heads="hydro",
        )
        self.assertEqual(merged.status, "built")
        self.assertEqual(merged.climate, "none")
        self.assertFalse(merged.include_swf)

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
            self.assertEqual(mesh.interior_points, 4000)
            self.assertEqual(mesh.stream_mode, "mapped")
            self.assertEqual(mesh.streams.levels, 3)
            model = loaded.get_model("Regional")
            self.assertIsNotNone(model)
            self.assertEqual(model.climate, "transient")
            self.assertFalse(model.include_cln)
            self.assertFalse(model.lake_level_obs)
            self.assertTrue(model.flow_control_structures)
            self.assertEqual(model.initial_heads, "surface")
            focus = loaded.get_focus("Luther")
            self.assertIsNotNone(focus)
            self.assertEqual(focus.margin_m, 150.0)
            self.assertEqual(focus.resolution_m, 2.0)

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
                interior_points=6000,
                smoothing_iterations=7,
                smoothing_tolerance_m=0.03,
            )
            project.set_mesh(updated)
            project.save()
            loaded = Project.load(project.yaml_path)
            mesh = loaded.get_mesh("Regional")
            self.assertEqual(mesh.boundary_spacing_m, 175.0)
            self.assertEqual(mesh.interior_points, 6000)
            self.assertEqual(mesh.stream_mode, "mapped")
            self.assertEqual(mesh.streams.source, "osm")

    def test_wizard_style_rebuild_keeps_meshes_and_models(self):
        """Mirror wizard build_project: carry meshes/models from a loaded project."""
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            loaded = _sample_project(folder)
            rebuilt = Project(
                created=loaded.created,
                focus_areas=list(loaded.focus_areas),
                meshes=list(loaded.meshes),
                models=list(loaded.models),
                name=loaded.name,
                description=loaded.description,
                lat=loaded.lat,
                lon=loaded.lon,
                output_folder=str(folder),
                regional_buffer_km=loaded.regional_buffer_km,
                epsg=loaded.epsg,
                options=loaded.options,
            )
            rebuilt.save()
            again = Project.load(rebuilt.yaml_path)
            self.assertEqual(len(again.meshes), 1)
            self.assertEqual(len(again.models), 1)
            self.assertEqual(again.meshes[0].boundary_spacing_m, 250.0)
            self.assertEqual(again.models[0].climate, "transient")


if __name__ == "__main__":
    unittest.main()
