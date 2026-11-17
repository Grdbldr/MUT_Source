"""Observation points and water-well CLN files written by the ground-surface workflow."""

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

if "osgeo" not in sys.modules:
    osgeo = types.ModuleType("osgeo")
    osgeo.osr = MagicMock()
    osgeo.ogr = MagicMock()
    osgeo.gdal = MagicMock()
    sys.modules["osgeo"] = osgeo
    sys.modules["osgeo.osr"] = osgeo.osr
    sys.modules["osgeo.ogr"] = osgeo.ogr
    sys.modules["osgeo.gdal"] = osgeo.gdal

from core.mut_build import _cln_block, _observation_block  # noqa: E402
from core.observations import load_observations, save_observations  # noqa: E402
from core.project import MeshSpec, Project  # noqa: E402
from core.wells import Well, load_wells, save_wells  # noqa: E402


class SurfacePoints(unittest.TestCase):
    def test_observation_csv_is_one_token_per_name(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp)
            saved = save_observations(
                project,
                [{"name": "Piezo 1", "x": 500000.0, "y": 4800000.0, "z": 300.5}],
                ["gwf", "swf"],
            )
            text = saved.csv.read_text(encoding="utf-8")
            self.assertIn("id,name,xcoord,ycoord,zcoord", text)
            self.assertIn("Piezo_1", text)
            self.assertIn("500000.0000", text)
            loaded = load_observations(project)
            self.assertEqual(loaded.domains, ["gwf", "swf"])
            block = _observation_block(project, project.model_root / "Run", include_swf=True, include_cln=False)
            self.assertIn("observation points from csv file", block)
            self.assertIn("active domain\ngwf", block)
            self.assertIn("active domain\nswf", block)

    def test_well_is_a_vertical_cln_with_a_pumping_rate(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp)
            save_wells(
                project,
                [Well(name="Municipal 1", x=500010.0, y=4800010.0, z_top=310.0, z_bottom=280.0, rate_m3d=-25.0)],
            )
            wells = load_wells(project)
            self.assertEqual(len(wells), 1)
            self.assertEqual(wells[0].name, "Municipal_1")
            xyz = list((project.output_path / "1_data" / "wells").glob("Well_*.xyzList"))
            self.assertEqual(len(xyz), 1)
            body = xyz[0].read_text(encoding="utf-8")
            self.assertIn("310.0000", body)
            self.assertIn("280.0000", body)
            block = _cln_block(
                project,
                MeshSpec(name="Regional"),
                project.model_root / "Run",
                include_streams=False,
                wells=wells,
            )
            self.assertIn("cln well", block)
            self.assertIn("-25", block)
            self.assertIn("choose zone number", block)
            self.assertIn("1", block)


if __name__ == "__main__":
    unittest.main()
