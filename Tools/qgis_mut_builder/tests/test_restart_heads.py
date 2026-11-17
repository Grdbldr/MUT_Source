"""Offline tests for restart heads: identical-mesh copy, 3D kriging, and the _build.mut block.

Run from the plugin folder:

    python -m pytest tests/test_restart_heads.py -q
    python tests/test_restart_heads.py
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
    DomainResult,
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


def _fortran_record(payload: bytes) -> bytes:
    n = len(payload)
    return struct.pack("<i", n) + payload + struct.pack("<i", n)


def _write_domain_bin(path: Path, xyz: np.ndarray, n_layers: int = 1) -> None:
    """Minimal SaveDomainBIN layout: nodes, no elements, then cell centres."""
    n = len(xyz)
    chunks = [
        _fortran_record(struct.pack("<i", 20250341)),
        _fortran_record(b"GWF"),
        _fortran_record(b"UNSTRUCTURED".ljust(128)),
        _fortran_record(b"fetriangle".ljust(40)),
        _fortran_record(struct.pack("<5i", n, 0, 3, n_layers, 0)),
        _fortran_record(struct.pack("<4i", n, 3, n, 0)),
        _fortran_record(struct.pack("<6d", *([0.0] * 6))),
    ]
    for i, (x, y, z) in enumerate(xyz, start=1):
        chunks.append(_fortran_record(struct.pack("<i3di", i, float(x), float(y), float(z), 0)))
    chunks.append(_fortran_record(b""))  # idNode, zero elements
    chunks.append(_fortran_record(struct.pack("<i", 0)))  # nConn
    chunks.append(_fortran_record(struct.pack("<2i", 0, 0)))  # hasTF, nTF
    chunks.append(_fortran_record(struct.pack("<5i", 0, 0, 0, 0, 0)))
    for x, y, z in xyz:
        chunks.append(_fortran_record(struct.pack("<3d", float(x), float(y), float(z))))
        chunks.append(_fortran_record(struct.pack("<3d", 1.0, float(z), float(z) - 1.0)))
        chunks.append(_fortran_record(struct.pack("<3i", 1, 1, 1)))
        chunks.append(_fortran_record(struct.pack("<3d", 1.0, float(z) - 1.0, 0.0)))
    path.write_bytes(b"".join(chunks))


def _write_cells_csv(path: Path, xyz: np.ndarray) -> None:
    lines = ["x,y,z"]
    for x, y, z in xyz:
        lines.append(f"  {float(x):.6f} , {float(y):.6f} , {float(z):.6f}")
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
            self.assertIn("Source model: coarse", text)
            self.assertIn("copied GWF_FinalHeads.csv", text)
            self.assertNotIn("surface elevation", text)
            self.assertNotIn("commented out", text)
            self.assertLess(text.index(RESTART_SENTINEL), text.index("end build modflow usg"))
            self.assertTrue(any("SWF: skipped — missing" in msg for msg in messages))
            self.assertTrue(any("target Modflow.swf.gsf" in msg for msg in messages))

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
            mut_text = (target / "_build.mut").read_text(encoding="utf-8")
            self.assertIn("3D kriging of GWF_FinalHeads.csv", mut_text)
            self.assertIn("Source model: coarse", mut_text)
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

    def test_header_only_gsf_uses_domain_bin_and_cells_csv(self) -> None:
        # Target GSF is the version comment only (mut.exe stopped before the body).
        # SWF has no GSF at all. Cell counts must follow the target mesh, not the source.
        src_gwf = np.array([[0.0, 0.0, 10.0], [100.0, 0.0, 12.0]], dtype=float)
        tgt_gwf = np.array([[0.0, 0.0, 11.0], [50.0, 0.0, 11.5], [100.0, 0.0, 12.0]], dtype=float)
        src_swf = np.array([[0.0, 0.0, 10.0]], dtype=float)
        tgt_swf = np.array(
            [[0.0, 5.0, 10.2], [40.0, 5.0, 10.4], [80.0, 5.0, 10.6], [120.0, 5.0, 10.8]],
            dtype=float,
        )
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "coarse"
            target = root / "fine"
            source.mkdir()
            target.mkdir()
            _write_ncv(source / "Modflow.gwf.gsf", src_gwf, 1)
            _write_heads(source / "GWF_FinalHeads.csv", src_gwf[:, 2])
            _write_ncv(source / "Modflow.swf.gsf", src_swf, 1)
            _write_heads(source / "SWF_FinalHeads.csv", src_swf[:, 2])
            (target / "Modflow.gwf.gsf").write_text(
                "# MODFLOW-USG Grid Specification File (GSF) written by Modflow-User-Tools\n",
                encoding="utf-8",
            )
            _write_domain_bin(target / "Modflow.gwf.DomainBIN", tgt_gwf, n_layers=1)
            _write_cells_csv(target / "SWF_cells.csv", tgt_swf)
            (target / "_build.mut").write_text(_build_mut(), encoding="utf-8")
            messages: list[str] = []
            result = restart_from_run(source, target, neighbors=2, log=messages.append)
            by_domain = {item.domain: item for item in result.domains}
            self.assertEqual(set(by_domain), {"GWF", "SWF"})
            self.assertEqual(by_domain["GWF"].n_target, 3)
            self.assertEqual(by_domain["SWF"].n_target, 4)
            self.assertEqual(len(read_heads_csv(by_domain["GWF"].csv_path)), 3)
            self.assertEqual(len(read_heads_csv(by_domain["SWF"].csv_path)), 4)
            self.assertTrue(any("Modflow.gwf.gsf has no mesh body" in msg for msg in messages))
            self.assertTrue(any("using Modflow.gwf.DomainBIN" in msg for msg in messages))
            self.assertTrue(any("using SWF_cells.csv" in msg for msg in messages))

    def test_complete_gsf_is_preferred_over_domain_bin(self) -> None:
        xyz = np.array([[0.0, 0.0, 10.0], [1.0, 2.0, 11.0]], dtype=float)
        other = xyz + np.array([50.0, 0.0, 0.0])
        heads = np.array([10.5, 11.5])
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "coarse"
            target = root / "fine"
            source.mkdir()
            target.mkdir()
            _write_ncv(source / "Modflow.gwf.gsf", xyz, 1)
            _write_ncv(target / "Modflow.gwf.gsf", xyz, 1)
            _write_domain_bin(target / "Modflow.gwf.DomainBIN", other, n_layers=1)
            _write_heads(source / "GWF_FinalHeads.csv", heads)
            (target / "_build.mut").write_text(_build_mut(), encoding="utf-8")
            result = restart_from_run(source, target)
            self.assertEqual(result.domains[0].method, "copy")
            np.testing.assert_allclose(read_heads_csv(result.domains[0].csv_path), heads)

    def test_header_only_gsf_without_fallback_names_the_file(self) -> None:
        xyz = np.array([[0.0, 0.0, 1.0], [1.0, 0.0, 1.0]], dtype=float)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "src"
            target = root / "tgt"
            source.mkdir()
            target.mkdir()
            _write_ncv(source / "Modflow.gwf.gsf", xyz, 1)
            _write_heads(source / "GWF_FinalHeads.csv", np.array([1.0, 2.0]))
            (target / "Modflow.gwf.gsf").write_text("# header only\n", encoding="utf-8")
            (target / "_build.mut").write_text(_build_mut(), encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                restart_from_run(source, target)
        self.assertIn("no usable mesh body", str(ctx.exception))
        self.assertIn("Modflow.gwf.gsf", str(ctx.exception))

    def test_missing_target_gsf_message(self) -> None:
        xyz = np.array([[0.0, 0.0, 1.0], [1.0, 0.0, 1.0]], dtype=float)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "src"
            target = root / "tgt"
            source.mkdir()
            target.mkdir()
            _write_ncv(source / "Modflow.gwf.gsf", xyz, 1)
            _write_heads(source / "GWF_FinalHeads.csv", np.array([1.0, 2.0]))
            (target / "_build.mut").write_text(_build_mut(), encoding="utf-8")
            messages: list[str] = []
            with self.assertRaises(ValueError) as ctx:
                restart_from_run(source, target, log=messages.append)
        self.assertTrue(any("missing target Modflow.gwf.gsf" in msg for msg in messages))
        self.assertIn("run mut.exe on the target first", str(ctx.exception))


def _domain(domain: str, method: str, n_source: int, n_target: int) -> DomainResult:
    return DomainResult(
        domain=domain,
        method=method,
        n_source=n_source,
        n_target=n_target,
        head_min=1.0,
        head_max=2.0,
        csv_path=Path(f"{domain}_InitialHeads.csv"),
    )


class BuildMutPatch(unittest.TestCase):
    def test_second_patch_replaces_the_sentinel_block(self) -> None:
        source = Path("C:/Models/coarse")
        gwf = _domain("GWF", "copy", 3, 3)
        swf = _domain("SWF", "krige", 4, 9)
        text_in = (
            "build modflow usg\n"
            "    ! --- initial conditions ---\n"
            "    active domain\n"
            "    gwf\n"
            "        gwf initial head equals surface elevation\n"
            "\n"
            "    ! --- climate condition (gauge) ---\n"
            "    include ClimateForcing.instructions\n"
            "\n"
            "    sms database\n"
            "    SMS.csv\n"
            "\n"
            "end build modflow usg\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "_build.mut"
            path.write_text(text_in, encoding="utf-8")
            patch_build_mut(path, [gwf], source)
            patch_build_mut(path, [gwf, swf], source)
            text = path.read_text(encoding="utf-8")
        self.assertEqual(text.count(RESTART_SENTINEL), 1)
        self.assertIn("GWF_InitialHeads.csv", text)
        self.assertIn("SWF_InitialHeads.csv", text)
        self.assertIn("choose all cells", text)
        self.assertNotIn("surface elevation", text)
        self.assertNotIn("commented out", text)
        for line in text.splitlines():
            self.assertFalse(line.lstrip().startswith("! !"))
            self.assertFalse(line.lstrip().startswith("!!"))
            if "ClimateForcing" in line or line.strip() == "sms database":
                self.assertFalse(line.lstrip().startswith("!"))
        self.assertIn("Source model: coarse", text)
        self.assertIn("Source folder: C:/Models/coarse", text)
        self.assertIn("copied GWF_FinalHeads.csv", text)
        self.assertIn("3D kriging of SWF_FinalHeads.csv", text)
        self.assertIn("4 source cells -> 9 target cells", text)
        self.assertLess(text.index(RESTART_SENTINEL), text.index("ClimateForcing"))
        self.assertLess(text.index("ClimateForcing"), text.index("end build modflow usg"))
        self.assertEqual(text.count("initial head from csv file"), 2)
        block = restart_instructions([gwf, swf], source)
        self.assertEqual(block.count("choose all cells"), 1)

    def test_old_sentinel_is_replaced(self) -> None:
        source = Path("C:/Models/coarse")
        text_in = (
            "build modflow usg\n"
            "    ! --- initial conditions ---\n"
            "    active domain\n"
            "    gwf\n"
            "        gwf initial head equals surface elevation\n"
            "\n"
            "    ! --- restart initial heads ---\n"
            "    ! source: old\n"
            "    active domain\n"
            "    gwf\n"
            "        initial head from csv file\n"
            "        GWF_InitialHeads.csv\n"
            "\n"
            "end build modflow usg\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "_build.mut"
            path.write_text(text_in, encoding="utf-8")
            patch_build_mut(path, [_domain("GWF", "copy", 2, 2)], source)
            text = path.read_text(encoding="utf-8")
        self.assertNotIn("restart initial heads", text)
        self.assertNotIn("source: old", text)
        self.assertNotIn("surface elevation", text)
        self.assertEqual(text.count(RESTART_SENTINEL), 1)
        self.assertEqual(text.count("initial head from csv file"), 1)
        self.assertLess(text.index(RESTART_SENTINEL), text.index("end build modflow usg"))

    def test_legacy_appended_block_is_removed(self) -> None:
        source = Path("C:/Models/coarse")
        text_in = (
            "build modflow usg\n"
            "    ! --- initial conditions ---\n"
            "!    active domain\n"
            "!    gwf\n"
            "!        gwf initial head equals surface elevation\n"
            "\n"
            "    ! --- climate condition (gauge) ---\n"
            "    include ClimateForcing.instructions\n"
            "\n"
            "    ! --- initial conditions: starting heads from another run ---\n"
            "    ! Source model: old\n"
            "    active domain\n"
            "    gwf\n"
            "        initial head from csv file\n"
            "        GWF_InitialHeads.csv\n"
            "\n"
            "end build modflow usg\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "_build.mut"
            path.write_text(text_in, encoding="utf-8")
            patch_build_mut(path, [_domain("GWF", "copy", 2, 2)], source)
            text = path.read_text(encoding="utf-8")
        self.assertEqual(text.count(RESTART_SENTINEL), 1)
        self.assertEqual(text.count("initial head from csv file"), 1)
        self.assertNotIn("surface elevation", text)
        self.assertNotIn("commented out", text)
        self.assertLess(text.index(RESTART_SENTINEL), text.index("ClimateForcing"))
        climate = next(line for line in text.splitlines() if "ClimateForcing" in line)
        self.assertFalse(climate.lstrip().startswith("!"))


if __name__ == "__main__":
    unittest.main()
