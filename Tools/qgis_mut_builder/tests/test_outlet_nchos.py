"""Outlet .nchos matches the mesh the SWF domain is numbered by.

Run from the plugin folder with the QGIS Python (osgeo):

    python tests/test_outlet_nchos.py
"""

from __future__ import annotations

import struct
import sys
import tempfile
import unittest
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from core.climate import write_climate_forcing_instructions  # noqa: E402
from core.mesh import Mesh, streams_preview_path, write_csvs, write_gridbuilder  # noqa: E402
from core.mut_build import _ensure_outlet_nchos, _rel_to, write_build_mut  # noqa: E402
from core.project import MeshSpec, ModelSpec, Project  # noqa: E402
from core.streams import StreamNetwork, StreamPath, write_streams  # noqa: E402
from core.swf_refine import swf_mesh_prefix  # noqa: E402


def _flags(path: Path) -> np.ndarray:
    data = path.read_bytes()
    (n_header,) = struct.unpack_from("<i", data, 0)
    pos = 8 + n_header
    (n_flags,) = struct.unpack_from("<i", data, pos)
    raw = np.frombuffer(data[pos + 4 : pos + 4 + n_flags], dtype="<i4").copy()
    return raw != 0


def _strip_mesh(level: int = 0) -> Mesh:
    """Four nodes; the bottom edge 0-1-2 is the outer boundary. Downstream end is node 2."""
    return Mesh(
        xy=np.array([[0.0, 0.0], [1.0, 0.0], [2.0, 0.0], [1.0, 1.0]], dtype=float),
        fixed=np.ones(4, dtype=bool),
        source=np.full(4, 1, dtype=np.int8),
        triangles=np.array([[0, 1, 3], [1, 2, 3]], dtype=np.int64),
        level=np.full(4, level, dtype=np.int8),
    )


def _project(folder: Path) -> tuple[Project, MeshSpec]:
    project = Project(name="Outlet test", lat=43.5, lon=-80.5, output_folder=str(folder), epsg=32617)
    spec = MeshSpec(name="Regional", boundary_spacing_m=1.0, stream_mode="none")
    return project, spec


def _preview(project: Project, spec: MeshSpec) -> None:
    path = StreamPath(level=1, name="Grand River", coords=np.array([[0.0, 0.0], [2.0, 0.0]]))
    net = StreamNetwork(source="ohn", citation="", paths=[path])
    write_streams(net, streams_preview_path(project, spec), project.epsg)


class SwfOutletNchos(unittest.TestCase):
    def test_refined_mesh_outlet_matches_swf_node_count(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            project, spec = _project(root)
            regional = Mesh(
                xy=np.array([[0.0, 0.0], [1.0, 0.0], [0.0, 1.0]], dtype=float),
                fixed=np.ones(3, dtype=bool),
                source=np.full(3, 1, dtype=np.int8),
                triangles=np.array([[0, 1, 2]], dtype=np.int64),
                level=np.zeros(3, dtype=np.int8),
            )
            outs_xy = project.mesh_dir(spec) / f"{spec.slug}_xyCoord.csv"
            outs_id = project.mesh_dir(spec) / f"{spec.slug}_idNode.csv"
            outs_xy.parent.mkdir(parents=True, exist_ok=True)
            write_csvs(regional, outs_xy, outs_id)
            write_gridbuilder(_strip_mesh(), swf_mesh_prefix(project, spec), "swf")
            _preview(project, spec)

            path = _ensure_outlet_nchos(project, spec, log=lambda _msg: None)
            self.assertIsNotNone(path)
            assert path is not None
            self.assertTrue(path.name.endswith("_swf.nchos.Outlet"))
            flags = _flags(path)
            self.assertEqual(len(flags), 4)
            self.assertEqual(int(flags.sum()), 1)
            self.assertTrue(bool(flags[2]))

            model_dir = root / "3_models" / "demo"
            model_dir.mkdir(parents=True)
            rel = _rel_to(model_dir, path)
            self.assertTrue(rel.endswith("_swf.nchos.Outlet"))
            forcing = write_climate_forcing_instructions(
                model_dir / "ClimateForcing.instructions",
                mode="average",
                monthly=[],
                lta={"P_m_per_d": 0.002, "PET_m_per_d": 0.001},
                include_swf=True,
                outlet_rel=rel,
                observed_notes=[],
                include_cln=False,
                net_rate=0.001,
                swf_rate=0.001,
            )
            text = forcing.read_text(encoding="utf-8")
            self.assertIn("swf critical depth", text)
            self.assertIn("_swf.nchos.Outlet", text)
            self.assertNotIn("Stream level", text)

            built = write_build_mut(
                project,
                spec,
                ModelSpec(name="demo", mesh=spec.name, climate="none", include_cln=False, include_swf=True),
                model_dir,
                has_bedrock=False,
                model_base_m=-10.0,
                include_swf=True,
                include_cln=False,
                include_nchos=False,
                climate_mode="none",
                outlet_rel=rel,
                initial_heads="surface",
            )
            self.assertIn("units of length", built)
            self.assertIn("\n    meters\n", built)
            self.assertIn("units of time", built)
            self.assertIn("\n    days\n", built)
            self.assertLess(built.index("end stress period"), built.index("swf critical depth"))
            self.assertIn(rel, built)
            self.assertNotIn("Stream level", built)

    def test_zero_csv_levels_still_use_stream_preview(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            project, spec = _project(root)
            mesh = _strip_mesh(level=0)
            folder = project.mesh_dir(spec)
            folder.mkdir(parents=True, exist_ok=True)
            write_csvs(mesh, folder / f"{spec.slug}_xyCoord.csv", folder / f"{spec.slug}_idNode.csv")
            _preview(project, spec)

            path = _ensure_outlet_nchos(project, spec, log=lambda _msg: None)
            self.assertIsNotNone(path)
            assert path is not None
            self.assertEqual(path.name, f"{spec.slug}.nchos.Outlet")
            flags = _flags(path)
            self.assertEqual(len(flags), 4)
            self.assertEqual(int(flags.sum()), 1)
            self.assertTrue(bool(flags[2]))


if __name__ == "__main__":
    unittest.main()
