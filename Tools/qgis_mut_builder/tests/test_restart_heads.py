"""Offline tests for restart heads: identical-mesh copy, 3D kriging, and the _build.mut block.

Run from the plugin folder:

    python -m pytest tests/test_restart_heads.py -q
    python tests/test_restart_heads.py
"""

from __future__ import annotations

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

from core.restart_heads import (  # noqa: E402
    RESTART_SENTINEL,
    meshes_identical,
    patch_build_mut,
    read_gsf_cells,
    read_heads_csv,
    restart_from_run,
    restart_instructions,
)


def _write_ncv(path: Path, xyz: np.ndarray, n_layers: int) -> None:
    lines = [
        "# test gsf",
        "UNSTRUCTURED(NODALCONTROLVOLUME)",
        f"{len(xyz)} {n_layers} 0 0",
        str(len(xyz)),
    ]
    for x, y, z in xyz:
        lines.append(f"{x:.8f} {y:.8f} {z:.8f}")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def _write_elemental(path: Path, nodes: np.ndarray, cells: np.ndarray) -> None:
    lines = [
        "# test cln gsf",
        "UNSTRUCTURED",
        f"{len(cells)} 1 0 0",
        str(len(nodes)),
    ]
    for x, y, z in nodes:
        lines.append(f"{x:.8f} {y:.8f} {z:.8f}")
    for i, (x, y, z) in enumerate(cells, start=1):
        lines.append(f"{i} {x:.8f} {y:.8f} {z:.8f} 1 2 1 2")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def _write_heads(path: Path, heads: np.ndarray) -> None:
    body = " ".join(f"{float(v):.8f}" for v in heads)
    path.write_text("Final heads at SOLUTIONTIME= 1.0\n" + body + "\n", encoding="utf-8")


def _build_mut() -> str:
    return (
        "build modflow usg\n"
        "    ! --- initial conditions ---\n"
        "    active domain\n"
        "    gwf\n"
        "        gwf initial head equals surface elevation\n"
        "\n"
        "end build modflow usg\n"
    )


class GsfReader(unittest.TestCase):
    def test_elemental_uses_cell_centres(self) -> None:
        nodes = np.array([[0.0, 0.0, 0.0], [10.0, 0.0, 0.0]], dtype=float)
        cells = np.array([[5.0, 1.0, 2.0], [15.0, 3.0, 4.0]], dtype=float)
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "Modflow.cln.gsf"
            _write_elemental(path, nodes, cells)
            mesh = read_gsf_cells(path)
        self.assertEqual(mesh.n_cells, 2)
        np.testing.assert_allclose(mesh.xyz, cells)

    def test_identical_tolerance(self) -> None:
        a = np.array([[0.0, 0.0, 1.0], [2.0, 3.0, 4.0]])
        self.assertTrue(meshes_identical(a, a + 5.0e-4))
        self.assertFalse(meshes_identical(a, a + 2.0e-3))
        self.assertFalse(meshes_identical(a, np.vstack([a, a[0]])))


class RestartTransfer(unittest.TestCase):
    def test_identical_mesh_is_copied(self) -> None:
        xyz = np.array([[0.0, 0.0, 10.0], [1.0, 2.0, 11.0], [3.0, 4.0, 12.0]], dtype=float)
        heads = np.array([10.5, 11.5, 12.5])
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "coarse"
            target = root / "fine"
            source.mkdir()
            target.mkdir()
            _write_ncv(source / "Modflow.gwf.gsf", xyz, 1)
            _write_ncv(target / "Modflow.gwf.gsf", xyz, 1)
            _write_heads(source / "GWF_FinalHeads.csv", heads)
            # SWF exists only on the source: logged and skipped.
            _write_ncv(source / "Modflow.swf.gsf", xyz[:1], 1)
            _write_heads(source / "SWF_FinalHeads.csv", heads[:1])
            (target / "_build.mut").write_text(_build_mut(), encoding="utf-8")
            messages: list[str] = []
            result = restart_from_run(source, target, log=messages.append)
            self.assertEqual([d.method for d in result.domains], ["copy"])
            self.assertEqual(result.domains[0].domain, "GWF")
            got = read_heads_csv(target / "GWF_InitialHeads.csv")
            np.testing.assert_allclose(got, heads)
            text = (target / "_build.mut").read_text(encoding="utf-8")
            self.assertEqual(text.count(RESTART_SENTINEL), 1)
            self.assertIn("GWF_InitialHeads.csv", text)
            self.assertLess(text.index("surface elevation"), text.index(RESTART_SENTINEL))
            self.assertTrue(any("SWF: skipped" in msg for msg in messages))

    def test_linear_head_on_a_finer_stack(self) -> None:
        # Two columns, four source layers h = z, three target elevations in between.
        columns = [(0.0, 0.0), (200.0, 50.0)]
        src_z = [0.0, 10.0, 20.0, 30.0]
        tgt_z = [5.0, 15.0, 25.0]
        src = np.array([(x, y, z) for x, y in columns for z in src_z], dtype=float)
        tgt = np.array([(x, y, z) for x, y in columns for z in tgt_z], dtype=float)
        heads = src[:, 2].copy()
        # One no-flow flag must not enter the sample. Replace a duplicate-free corner
        # by appending nothing: poison the top of the first column and drop it.
        heads[0] = 1.0e30
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "coarse"
            target = root / "fine"
            source.mkdir()
            target.mkdir()
            _write_ncv(source / "Modflow.gwf.gsf", src, 4)
            _write_ncv(target / "Modflow.gwf.gsf", tgt, 3)
            _write_heads(source / "GWF_FinalHeads.csv", heads)
            (target / "_build.mut").write_text(_build_mut(), encoding="utf-8")
            result = restart_from_run(source, target, neighbors=8)
            self.assertEqual(result.domains[0].method, "krige")
            got = read_heads_csv(result.domains[0].csv_path)
        # The no-flow sample is dropped; every remaining source head is h = z,
        # and both columns still span z, so the linear drift recovers the field.
        expect = tgt[:, 2]
        np.testing.assert_allclose(got, expect, atol=1.0e-4)

    def test_head_count_mismatch_raises(self) -> None:
        xyz = np.array([[0.0, 0.0, 1.0], [1.0, 0.0, 1.0], [2.0, 0.0, 1.0]], dtype=float)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "src"
            target = root / "tgt"
            source.mkdir()
            target.mkdir()
            _write_ncv(source / "Modflow.gwf.gsf", xyz, 1)
            _write_ncv(target / "Modflow.gwf.gsf", xyz, 1)
            _write_heads(source / "GWF_FinalHeads.csv", np.array([1.0, 2.0]))
            (target / "_build.mut").write_text(_build_mut(), encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                restart_from_run(source, target)
        self.assertIn("head count", str(ctx.exception))


class BuildMutPatch(unittest.TestCase):
    def test_second_patch_replaces_the_sentinel_block(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "_build.mut"
            path.write_text(_build_mut(), encoding="utf-8")
            patch_build_mut(path, ["GWF"], "coarse")
            patch_build_mut(path, ["GWF", "SWF"], "coarse")
            text = path.read_text(encoding="utf-8")
        self.assertEqual(text.count(RESTART_SENTINEL), 1)
        self.assertIn("GWF_InitialHeads.csv", text)
        self.assertIn("SWF_InitialHeads.csv", text)
        self.assertIn("choose all cells", text)
        self.assertIn("gwf initial head equals surface elevation", text)
        self.assertLess(text.index(RESTART_SENTINEL), text.index("end build modflow usg"))
        block = restart_instructions(["GWF", "SWF"], "coarse")
        self.assertEqual(block.count("choose all cells"), 1)


if __name__ == "__main__":
    unittest.main()
