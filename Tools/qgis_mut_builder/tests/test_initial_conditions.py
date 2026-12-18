"""Offline unit tests for drain-anchored GWF / lake-spill SWF initial conditions.

Run from the plugin folder:

    python -m pytest tests/test_initial_conditions.py -q
    python tests/test_initial_conditions.py
"""

from __future__ import annotations

import struct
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

from core.mut_build import write_build_mut  # noqa: E402
from core.project import MeshSpec, ModelSpec, Project  # noqa: E402
from core.restart_heads import DomainResult  # noqa: E402
from core.wells import Well, save_wells  # noqa: E402
from core.initial_conditions import (  # noqa: E402
    D0_DEFAULT_M,
    GWF_INITIAL_HEADS_CSV,
    STREAM_CHANNEL_DEPTH_M,
    THIN_FILM_M,
    compute_hydro_ic,
    swf_head_and_depth,
    drain_anchored_heads,
    expand_gwf_heads_ncv,
    nearest_drain_heads,
    read_nchos_mask,
    stream_mask_from_nchos,
    swf_initial_depths,
    upland_dtw_m,
    write_initial_heads_csv,
)

MUT_BUILD = ROOT / "core" / "mut_build.py"


def _write_nchos_bytes(path: Path, header: str, mask: np.ndarray) -> None:
    def _rec(f, data: bytes) -> None:
        m = struct.pack("<i", len(data))
        f.write(m + data + m)

    with open(path, "wb") as f:
        _rec(f, header[:80].ljust(80).encode("ascii", "replace"))
        _rec(f, np.where(mask, -1, 0).astype("<i4").tobytes())


class UplandDtw(unittest.TestCase):
    def test_default_without_climate(self):
        self.assertEqual(upland_dtw_m(None), D0_DEFAULT_M)

    def test_wetter_shallower(self):
        dry = upland_dtw_m({"P_m_per_d": 0.0, "PET_m_per_d": 0.0})
        wet = upland_dtw_m({"P_m_per_d": 0.003, "PET_m_per_d": 0.0005})
        self.assertGreater(dry, wet)
        self.assertGreaterEqual(dry, 1.5)
        self.assertLessEqual(wet, 5.0)


class DrainAnchored(unittest.TestCase):
    def test_upland_only(self):
        z_g = np.array([100.0, 90.0, 80.0])
        z_b = z_g - 20.0
        h_drain = np.full(3, np.nan)
        h = drain_anchored_heads(z_g, z_b, h_drain, d0=5.0)
        np.testing.assert_allclose(h, z_g - 5.0)

    def test_drain_pulls_down_hill(self):
        # Hill at 100 m; valley drain at 80 m → WT cannot sit above drain stage
        z_g = np.array([100.0, 80.0])
        z_b = np.array([70.0, 70.0])
        h_drain = np.array([80.0, 80.0])
        h = drain_anchored_heads(z_g, z_b, h_drain, d0=2.0)
        self.assertLess(h[0], z_g[0] - 1.0)
        self.assertAlmostEqual(h[0], 80.0)
        # At the valley node, min(upland DTW, drain) keeps upland until pinned by compute_hydro_ic
        self.assertAlmostEqual(h[1], 78.0)

    def test_bedrock_floor(self):
        z_g = np.array([10.0])
        z_b = np.array([9.5])
        h = drain_anchored_heads(z_g, z_b, np.array([0.0]), d0=5.0, bedrock_eps=0.1)
        self.assertAlmostEqual(h[0], 9.6)


class NearestDrain(unittest.TestCase):
    def test_nearest(self):
        xy = np.array([[0.0, 0.0], [10.0, 0.0], [20.0, 0.0]])
        drain_xy = np.array([[0.0, 0.0], [20.0, 0.0]])
        drain_h = np.array([5.0, 15.0])
        h = nearest_drain_heads(xy, drain_xy, drain_h)
        np.testing.assert_allclose(h, [5.0, 5.0, 15.0])


class SwfHeadLength(unittest.TestCase):
    def test_one_head_per_ground_node(self):
        z = np.arange(7, dtype=float)
        head, depth = swf_head_and_depth(z)
        self.assertEqual(len(head), 7)
        self.assertEqual(len(depth), 7)
        np.testing.assert_allclose(head, z + THIN_FILM_M)


class SwfDepths(unittest.TestCase):
    def test_thin_stream_lake(self):
        z = np.array([10.0, 10.0, 5.0])  # lake bed at node 2
        sm = np.array([False, True, False])
        wl = np.array([np.nan, np.nan, 8.0])
        d = swf_initial_depths(z, stream_mask=sm, lake_water_level=wl)
        self.assertAlmostEqual(d[0], THIN_FILM_M)
        self.assertAlmostEqual(d[1], STREAM_CHANNEL_DEPTH_M)
        self.assertAlmostEqual(d[2], 3.0)


class HydroIcSynthetic(unittest.TestCase):
    """Synthetic DEM: hill, stream node, lake node with bathymetry bed."""

    def test_hill_stream_lake(self):
        xy = np.array([[0.0, 0.0], [100.0, 0.0], [200.0, 0.0]])
        z_g = np.array([50.0, 40.0, 35.0])  # lake bed 35; spill 40
        z_b = z_g - 15.0
        sm = np.array([False, True, False])
        wl = np.array([np.nan, np.nan, 40.0])
        ic = compute_hydro_ic(xy, z_g, z_b, stream_mask=sm, lake_water_level=wl, d0=3.0)
        self.assertAlmostEqual(ic.gwf_head[1], 40.0)
        self.assertAlmostEqual(ic.gwf_head[2], 40.0)
        self.assertLessEqual(ic.gwf_head[0], 40.0 + 1e-9)
        self.assertLess(ic.gwf_head[0], z_g[0])
        self.assertAlmostEqual(ic.swf_depth[0], THIN_FILM_M)
        self.assertAlmostEqual(ic.swf_depth[1], STREAM_CHANNEL_DEPTH_M)
        self.assertAlmostEqual(ic.swf_depth[2], 5.0)
        self.assertAlmostEqual(ic.swf_head[2], 40.0)
        self.assertEqual(ic.n_stream, 1)
        self.assertEqual(ic.n_lake, 1)

    def test_expand_and_csv(self):
        h = np.array([1.0, 2.0, 3.0])
        expanded = expand_gwf_heads_ncv(h, 4)
        self.assertEqual(len(expanded), 12)
        np.testing.assert_allclose(expanded[:3], h)
        np.testing.assert_allclose(expanded[3:6], h)
        with tempfile.TemporaryDirectory() as tmp:
            path = write_initial_heads_csv(Path(tmp) / GWF_INITIAL_HEADS_CSV, expanded, "test heads")
            text = path.read_text(encoding="utf-8")
            self.assertTrue(text.startswith("test heads\n"))
            vals = np.fromstring(" ".join(text.splitlines()[1:]), sep=" ")
            np.testing.assert_allclose(vals, expanded)


class NchosRoundTrip(unittest.TestCase):
    def test_read_write(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "m.nchos.Stream level 1"
            mask = np.array([False, True, False, True])
            _write_nchos_bytes(path, "Stream level 1", mask)
            got = read_nchos_mask(path, 4)
            np.testing.assert_array_equal(got, mask)
            combined = stream_mask_from_nchos([path], 4)
            np.testing.assert_array_equal(combined, mask)


class BuildMutIcBlock(unittest.TestCase):
    """Assert ``write_build_mut`` source wires hydro vs surface IC instructions."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.src = MUT_BUILD.read_text(encoding="utf-8")

    def test_hydro_path_in_source(self):
        self.assertIn("initial_heads", self.src)
        self.assertIn("GWF_INITIAL_HEADS_CSV", self.src)
        self.assertIn("SWF_INITIAL_HEADS_CSV", self.src)
        self.assertIn("initial head from csv file", self.src)
        self.assertIn('initial_heads == "hydro"', self.src)
        self.assertIn("compute_hydro_ic", self.src)
        self.assertIn("expand_gwf_heads_ncv", self.src)
        self.assertIn("swf_xy is not None and z_swf is not None", self.src)
        self.assertIn("swf_head_and_depth", self.src)
        ic = (ROOT / "core" / "initial_conditions.py").read_text(encoding="utf-8")
        self.assertIn('GWF_INITIAL_HEADS_CSV = "GWF_InitialHeads.csv"', ic)
        self.assertIn('SWF_INITIAL_HEADS_CSV = "SWF_InitialHeads.csv"', ic)

    def test_surface_fallback_kept(self):
        self.assertIn("gwf initial head equals surface elevation", self.src)
        self.assertIn("1.0d-4", self.src)
        self.assertIn('initial_heads == "hydro"', self.src)
        self.assertIn('initial_heads: str = "surface"', self.src)
        self.assertIn("cln initial head equals nearest gwf cell", self.src)


class SurfaceClnNearestHead(unittest.TestCase):
    """Surface builds copy nearest-GWF heads onto CLN only when a CLN domain is written."""

    def _build(
        self,
        root: Path,
        *,
        include_cln: bool,
        initial_heads: str,
        include_swf: bool = True,
        restart: bool = False,
    ) -> str:
        project = Project(name="IC test", lat=43.5, lon=-80.5, output_folder=str(root), epsg=32617)
        spec = MeshSpec(name="Regional", boundary_spacing_m=1.0, stream_mode="none")
        model_dir = root / "3_models" / "demo"
        model_dir.mkdir(parents=True, exist_ok=True)
        restart_domains = None
        restart_source = None
        if restart:
            restart_domains = [
                DomainResult(
                    domain="GWF",
                    method="copy",
                    n_source=1,
                    n_target=1,
                    head_min=1.0,
                    head_max=1.0,
                    csv_path=model_dir / "GWF_InitialHeads.csv",
                )
            ]
            restart_source = model_dir
        return write_build_mut(
            project,
            spec,
            ModelSpec(
                name="demo",
                mesh=spec.name,
                climate="none",
                include_cln=include_cln,
                include_swf=include_swf,
                initial_heads=initial_heads,
            ),
            model_dir,
            has_bedrock=False,
            model_base_m=-10.0,
            include_swf=include_swf,
            include_cln=include_cln,
            include_nchos=False,
            climate_mode="none",
            initial_heads=initial_heads,
            restart_domains=restart_domains,
            restart_source=restart_source,
        )

    def _write_stream_cln(self, root: Path) -> None:
        project = Project(name="IC test", lat=43.5, lon=-80.5, output_folder=str(root), epsg=32617)
        spec = MeshSpec(name="Regional", boundary_spacing_m=1.0, stream_mode="none")
        folder = project.mesh_dir(spec)
        folder.mkdir(parents=True, exist_ok=True)
        (folder / "Streams_CLN.xyzList").write_text(
            "ID X Y Z\n1 0.0 0.0 10.0\n2 10.0 0.0 9.0\n",
            encoding="utf-8",
        )

    def test_surface_with_cln_emits_nearest_after_gwf(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._write_stream_cln(root)
            text = self._build(root, include_cln=True, initial_heads="surface")
        ic = text.index("initial conditions (legacy: land surface / thin film)")
        tail = text[ic:]
        self.assertIn(
            "active domain\n    cln\n        cln initial head equals nearest gwf cell",
            tail,
        )
        self.assertLess(
            tail.index("gwf initial head equals surface elevation"),
            tail.index("cln initial head equals nearest gwf cell"),
        )
        self.assertLess(
            tail.index("cln initial head equals nearest gwf cell"),
            tail.index("swf initial depth"),
        )
        self.assertNotIn("choose all cells\n        cln initial head", tail)

    def test_surface_without_cln_omits_instruction(self):
        with tempfile.TemporaryDirectory() as tmp:
            text = self._build(Path(tmp), include_cln=False, initial_heads="surface")
        self.assertIn("gwf initial head equals surface elevation", text)
        self.assertNotIn("cln initial head equals nearest gwf cell", text)

    def test_surface_include_cln_without_files_omits_instruction(self):
        with tempfile.TemporaryDirectory() as tmp:
            text = self._build(Path(tmp), include_cln=True, initial_heads="surface", include_swf=False)
        self.assertIn("gwf initial head equals surface elevation", text)
        self.assertNotIn("cln initial head equals nearest gwf cell", text)
        self.assertNotIn("generate cln domain", text)

    def test_surface_wells_only_emits_instruction(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            project = Project(name="IC test", lat=43.5, lon=-80.5, output_folder=str(root), epsg=32617)
            save_wells(
                project,
                [Well(name="PW1", x=1.0, y=2.0, z_top=20.0, z_bottom=0.0, rate_m3d=-1.0)],
            )
            text = self._build(root, include_cln=False, initial_heads="surface", include_swf=False)
        self.assertIn("generate cln domain", text)
        self.assertIn("cln initial head equals nearest gwf cell", text)
        self.assertLess(
            text.index("gwf initial head equals surface elevation"),
            text.index("cln initial head equals nearest gwf cell"),
        )

    def test_hydro_with_cln_does_not_emit_instruction(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._write_stream_cln(root)
            text = self._build(root, include_cln=True, initial_heads="hydro", include_swf=False)
        self.assertIn("initial head from csv file", text)
        self.assertNotIn("cln initial head equals nearest gwf cell", text)
        self.assertNotIn("gwf initial head equals surface elevation", text)

    def test_restart_with_cln_does_not_emit_instruction(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._write_stream_cln(root)
            text = self._build(root, include_cln=True, initial_heads="restart", include_swf=False, restart=True)
        self.assertIn("initial head from csv file", text)
        self.assertNotIn("cln initial head equals nearest gwf cell", text)
        self.assertNotIn("gwf initial head equals surface elevation", text)


if __name__ == "__main__":
    unittest.main()
