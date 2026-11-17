"""Fans of more than six triangles receive a free node that relaxation can move.

Run from the plugin folder:

    py -3 -m pytest tests/test_node_valence.py -q
    py -3 tests/test_node_valence.py
"""

from __future__ import annotations

import math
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

from core.mesh import (  # noqa: E402
    SOURCES,
    Mesh,
    edges_along_polylines,
    relax_free_nodes,
    relieve_high_valence,
)


def _ccw(pts, a, b, c):
    cross = (pts[b, 0] - pts[a, 0]) * (pts[c, 1] - pts[a, 1]) - (pts[b, 1] - pts[a, 1]) * (pts[c, 0] - pts[a, 0])
    if cross < 0.0:
        return (a, c, b)
    return (a, b, c)


def _fan(n_outer: int, radius: float = 1.0):
    """Center node 0 and a CCW ring 1..n_outer. Center is shared by n_outer triangles."""
    pts = [(0.0, 0.0)]
    for i in range(n_outer):
        ang = 2.0 * math.pi * i / n_outer
        pts.append((radius * math.cos(ang), radius * math.sin(ang)))
    pts = np.asarray(pts, dtype=float)
    tris = [_ccw(pts, 0, 1 + i, 1 + (i + 1) % n_outer) for i in range(n_outer)]
    return pts, np.asarray(tris, dtype=np.int64)


def _degree7_ring():
    """Interior node of 7 triangles whose seven neighbours each have 6."""
    n1 = 7
    ang = 2.0 * math.pi / n1
    pts = [(0.0, 0.0)]
    for i in range(n1):
        pts.append((math.cos(i * ang), math.sin(i * ang)))
    for i in range(n1):
        a = i * ang
        pts.append((2.0 * math.cos(a), 2.0 * math.sin(a)))
        pts.append((2.0 * math.cos(a + 0.5 * ang), 2.0 * math.sin(a + 0.5 * ang)))
    pts = np.asarray(pts, dtype=float)
    tris = []
    for i in range(n1):
        r1 = 1 + i
        r1n = 1 + (i + 1) % n1
        o0 = 8 + 2 * i
        o1 = o0 + 1
        o2 = 8 + 2 * ((i + 1) % n1)
        tris.append(_ccw(pts, 0, r1, r1n))
        tris.append(_ccw(pts, r1, o0, o1))
        tris.append(_ccw(pts, r1, o1, r1n))
        tris.append(_ccw(pts, r1n, o1, o2))
    return pts, np.asarray(tris, dtype=np.int64)


def _mesh(pts, tris, fixed=None):
    n = len(pts)
    if fixed is None:
        fixed = np.zeros(n, dtype=bool)
        fixed[1:] = True
        fixed[0] = False
    source = np.full(n, SOURCES.index("interior"), np.int8)
    return Mesh(pts, np.asarray(fixed, dtype=bool), source, triangles=np.asarray(tris, dtype=np.int64))


def _degrees(mesh: Mesh) -> np.ndarray:
    return np.bincount(mesh.triangles.ravel(), minlength=mesh.n_nodes)


def _edge_set(tris) -> set[tuple[int, int]]:
    out = set()
    for a, b, c in tris:
        for u, v in ((int(a), int(b)), (int(b), int(c)), (int(c), int(a))):
            out.add((u, v) if u < v else (v, u))
    return out


class ValenceRelief(unittest.TestCase):
    def test_degree8_fan_gains_a_free_node_that_relaxation_moves(self):
        pts, tris = _fan(8)
        mesh = _mesh(pts, tris)
        out, info = relieve_high_valence(mesh, set(), log=lambda *_a, **_k: None)
        self.assertEqual(info["inserted"], 1)
        new_ids = np.flatnonzero(out.source == SOURCES.index("inserted"))
        self.assertEqual(list(new_ids), [len(pts)])
        self.assertFalse(bool(out.fixed[new_ids[0]]))
        self.assertEqual(int(out.level[new_ids[0]]), 0)
        self.assertLessEqual(int(_degrees(out)[0]), 6)
        before = out.xy[new_ids[0]].copy()
        poly = Polygon(pts[1:])
        relaxed, rinfo = relax_free_nodes(
            out, poly, iterations=5, tolerance_m=1.0e-6, log=lambda *_a, **_k: None
        )
        self.assertGreater(rinfo["passes"], 0)
        self.assertFalse(bool(relaxed.fixed[new_ids[0]]))
        self.assertEqual(int(relaxed.source[new_ids[0]]), SOURCES.index("inserted"))
        moved = float(np.hypot(*(relaxed.xy[new_ids[0]] - before)))
        self.assertGreater(moved, 1.0e-4)
        # Connectivity is kept: the inserted node is still in the triangulation.
        self.assertIn(int(new_ids[0]), set(int(i) for i in relaxed.triangles.ravel()))

    def test_locked_spoke_is_kept(self):
        pts, tris = _fan(8)
        mesh = _mesh(pts, tris)
        locked = {(0, 1)}
        out, _info = relieve_high_valence(mesh, locked, log=lambda *_a, **_k: None)
        self.assertIn((0, 1), _edge_set(out.triangles))
        new_ids = np.flatnonzero(out.source == SOURCES.index("inserted"))
        self.assertEqual(len(new_ids), 1)
        self.assertFalse(bool(out.fixed[new_ids[0]]))

    def test_degree7_with_degree6_neighbours_is_left_unchanged(self):
        pts, tris = _degree7_ring()
        deg = np.bincount(tris.ravel(), minlength=len(pts))
        self.assertEqual(int(deg[0]), 7)
        for i in range(1, 8):
            self.assertEqual(int(deg[i]), 6, f"neighbour {i} degree {deg[i]}")
        mesh = _mesh(pts, tris)
        out, info = relieve_high_valence(mesh, set(), log=lambda *_a, **_k: None)
        self.assertEqual(info["inserted"], 0)
        self.assertEqual(info["flips"], 0)
        self.assertEqual(out.n_nodes, len(pts))
        self.assertEqual(int(_degrees(out)[0]), 7)

    def test_polyline_lock_keeps_the_stream_edge_not_a_chord(self):
        # Square with one diagonal. The bottom edge lies on the line; the diagonal's midpoint does not.
        pts = np.array([[0.0, 0.0], [2.0, 0.0], [2.0, 2.0], [0.0, 2.0]], dtype=float)
        tris = np.array([[0, 1, 2], [0, 2, 3]], dtype=np.int64)
        locked = edges_along_polylines(pts, tris, [np.array([[0.0, 0.0], [2.0, 0.0]])], tol=0.1)
        self.assertIn((0, 1), locked)
        self.assertNotIn((0, 2), locked)


if __name__ == "__main__":
    unittest.main()
