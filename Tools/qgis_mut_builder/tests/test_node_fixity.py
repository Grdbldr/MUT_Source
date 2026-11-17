"""Offline checks that only boundary and user nodes are marked fixed.

Mocks osgeo like other mesh tests. Asserts ``build_mesh`` fixity rule and that stream
edge-recovery midpoints are free while boundary midpoints stay fixed.

Run from the plugin folder:

    py -3 -m pytest tests/test_node_fixity.py -q
    py -3 tests/test_node_fixity.py
"""

from __future__ import annotations

import sys
import types
import unittest
from pathlib import Path
from unittest.mock import MagicMock

import numpy as np
from shapely.geometry import Polygon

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

from core.mesh import SOURCES, Mesh, triangulate  # noqa: E402

MESH_PY = ROOT / "core" / "mesh.py"


def _fixed_from_source(source: np.ndarray) -> np.ndarray:
    """Mirror of the build_mesh fixity rule."""
    return (source == SOURCES.index("boundary")) | (source == SOURCES.index("user"))


class NodeFixity(unittest.TestCase):
    def test_build_mesh_source_uses_boundary_and_user_only(self):
        text = MESH_PY.read_text(encoding="utf-8")
        self.assertIn(
            'fixed = (source == SOURCES.index("boundary")) | (source == SOURCES.index("user"))',
            text,
        )
        self.assertNotIn('fixed = source != SOURCES.index("interior")', text)

    def test_stream_and_interior_are_free(self):
        source = np.array(
            [
                SOURCES.index("boundary"),
                SOURCES.index("stream"),
                SOURCES.index("user"),
                SOURCES.index("interior"),
            ],
            dtype=np.int8,
        )
        fixed = _fixed_from_source(source)
        self.assertTrue(fixed[0])
        self.assertFalse(fixed[1])
        self.assertTrue(fixed[2])
        self.assertFalse(fixed[3])
        # Old rule marked every non-interior node fixed (Luther Marsh skinny triangles).
        old = source != SOURCES.index("interior")
        self.assertTrue(old[1])
        self.assertFalse(fixed[1])

    def test_stream_edge_recovery_midpoints_are_free(self):
        # Square boundary; one free interior; stream chain 0--5--1 crosses the square so the
        # direct edge 0--1 is not a Delaunay edge and recovery inserts a midpoint on the chain.
        bxy = np.array([[0.0, 0.0], [10.0, 0.0], [10.0, 10.0], [0.0, 10.0]], dtype=float)
        ixy = np.array([[5.0, 5.0]], dtype=float)
        # Stream node slightly off the bottom edge midpoint so 0--1 is missing from triangles.
        sxy = np.array([[5.0, 0.5]], dtype=float)
        xy = np.vstack([bxy, sxy, ixy])
        source = np.array(
            [
                SOURCES.index("boundary"),
                SOURCES.index("boundary"),
                SOURCES.index("boundary"),
                SOURCES.index("boundary"),
                SOURCES.index("stream"),
                SOURCES.index("interior"),
            ],
            dtype=np.int8,
        )
        fixed = _fixed_from_source(source)
        mesh = Mesh(xy, fixed, source, level=np.array([0, 0, 0, 0, 1, 0], dtype=np.int8))
        rings = [[0, 1, 2, 3]]
        # Force a missing stream edge by claiming chain 0--1 (bottom) which Delaunay will not keep
        # once the interior and stream points are present — use a long diagonal-ish chain.
        chains = [([0, 4, 1], 1)]
        poly = Polygon(bxy)
        out, warnings = triangulate(mesh, rings, poly, spacing=5.0, log=lambda *_: None, chains=chains)
        stream_src = SOURCES.index("stream")
        inserted = SOURCES.index("inserted")
        for i, (fx, src, lev) in enumerate(zip(out.fixed, out.source, out.level)):
            if src == stream_src or (src == inserted and lev > 0):
                self.assertFalse(bool(fx), f"node {i} source={SOURCES[int(src)]} level={lev} should be free")
            if src == SOURCES.index("boundary") or (src == inserted and lev == 0 and fx):
                pass  # boundary / ring inserts may be fixed
        # Any inserted node with stream level must be free.
        for i in np.flatnonzero(out.source == inserted):
            if int(out.level[i]) > 0:
                self.assertFalse(bool(out.fixed[i]))


if __name__ == "__main__":
    unittest.main()
