"""Local SWF mesh around a control-stage dam, and the Build MUT instruction."""

from __future__ import annotations

import math
import sys
import types
import unittest
from unittest.mock import MagicMock

import numpy as np
import shapely
from scipy.spatial import cKDTree
from shapely.geometry import LineString, Point, Polygon

if "osgeo" not in sys.modules:
    osgeo = types.ModuleType("osgeo")
    osgeo.osr = MagicMock()
    osgeo.ogr = MagicMock()
    osgeo.gdal = MagicMock()
    sys.modules["osgeo"] = osgeo
    sys.modules["osgeo.osr"] = osgeo.osr
    sys.modules["osgeo.ogr"] = osgeo.ogr
    sys.modules["osgeo.gdal"] = osgeo.gdal

from core.flow_control import FlowControlStructure, instructions_text
from core.mesh import SOURCES, Mesh
from core.mut_build import _swf_block
from core.project import MeshSpec, Project
from core.swf_refine import (
    _boundary_vertex_mask,
    _collect_swf_features,
    _feature_node_masks,
    _spacing_from_rings,
    _triangle_min_angles,
    grade_rings,
    grade_width,
    median_edge_length,
    refine_lakes,
    regional_target_edge,
    shore_target_m,
    shoreline_chains,
    straight_shore,
)


def _grid(step: float, size: float) -> Mesh:
    xs = np.arange(0.0, size + 1.0e-6, step)
    xy = np.array([(x, y) for y in xs for x in xs], dtype=float)
    index = {(float(x), float(y)): i for i, (x, y) in enumerate(xy)}
    tris = []
    for y in xs[:-1]:
        for x in xs[:-1]:
            a = index[(float(x), float(y))]
            b = index[(float(x + step), float(y))]
            c = index[(float(x + step), float(y + step))]
            d = index[(float(x), float(y + step))]
            tris.append([a, b, c])
            tris.append([a, c, d])
    return Mesh(
        xy=xy,
        fixed=np.ones(len(xy), dtype=bool),
        source=np.zeros(len(xy), dtype=np.int8),
        triangles=np.asarray(tris, dtype=np.int64),
    )


def _stream_samples(line: np.ndarray, spacing: float) -> np.ndarray:
    length = float(np.hypot(*(np.diff(line, axis=0).T)).sum())
    n = max(2, int(round(length / spacing)))
    dist = np.linspace(0.0, length, n + 1)
    # The test stream is a single straight segment.
    return line[0] + (line[1] - line[0]) * (dist / length)[:, None]


def _edge_adj(edges: set[tuple[int, int]]) -> dict[int, set[int]]:
    adj: dict[int, set[int]] = {}
    for a, b in edges:
        adj.setdefault(a, set()).add(b)
        adj.setdefault(b, set()).add(a)
    return adj


def _connected_along(a: int, b: int, adj: dict[int, set[int]], xy: np.ndarray, line: LineString, tol: float = 1.5) -> bool:
    """True when a and b share a mesh edge, or a short path of edges stays on ``line``."""
    if a == b:
        return True
    key = (a, b) if a < b else (b, a)
    # Direct edge.
    if b in adj.get(a, ()):
        return True
    # One midpoint on the constraint (common after Delaunay edge recovery).
    for m in adj.get(a, ()):
        if b not in adj.get(m, ()):
            continue
        if float(line.distance(Point(xy[m]))) <= tol:
            return True
    # Breadth-first along nodes within tol of the segment, bounded hops.
    seg = LineString([xy[a], xy[b]])
    seen = {a}
    frontier = [a]
    for _ in range(8):
        nxt = []
        for u in frontier:
            for v in adj.get(u, ()):
                if v in seen:
                    continue
                if float(seg.distance(Point(xy[v]))) > tol and v != b:
                    continue
                if v == b:
                    return True
                seen.add(v)
                nxt.append(v)
        frontier = nxt
        if not frontier:
            break
    return False


def _linked_fraction(node: cKDTree, edges: set[tuple[int, int]], chains, closed: bool, xy=None) -> float:
    linked = 0
    total = 0
    adj = _edge_adj(edges)
    for chain in chains:
        if chain is None or len(chain) < 2:
            continue
        arr = np.asarray(chain, dtype=float)
        _dist, idx = node.query(arr, k=1)
        if float(np.max(_dist)) >= 1.0:
            return 0.0
        ids = [int(i) for i in idx]
        pairs = list(zip(ids, ids[1:] + ids[:1])) if closed else list(zip(ids, ids[1:]))
        line = LineString(arr[:, :2]) if arr.shape[1] >= 2 else LineString(arr)
        for a, b in pairs:
            if a == b:
                continue
            total += 1
            if xy is None:
                key = (a, b) if a < b else (b, a)
                linked += key in edges
            elif _connected_along(a, b, adj, xy, line):
                linked += 1
    if total == 0:
        return 0.0
    return linked / total


def _has_crossing(mesh: Mesh) -> bool:
    from core.swf_refine import _proper_cross

    xy, tris = mesh.xy, mesh.triangles
    edges: list[tuple[int, int]] = []
    seen: set[tuple[int, int]] = set()
    for t in tris:
        for i, j in ((0, 1), (1, 2), (2, 0)):
            a, b = int(t[i]), int(t[j])
            key = (a, b) if a < b else (b, a)
            if key not in seen:
                seen.add(key)
                edges.append(key)
    cell = 500.0
    buckets: dict[tuple[int, int], list[int]] = {}
    for i, (a, b) in enumerate(edges):
        p, q = xy[a], xy[b]
        ix0, ix1 = int(np.floor(min(p[0], q[0]) / cell)), int(np.floor(max(p[0], q[0]) / cell))
        iy0, iy1 = int(np.floor(min(p[1], q[1]) / cell)), int(np.floor(max(p[1], q[1]) / cell))
        for ix in range(ix0, ix1 + 1):
            for iy in range(iy0, iy1 + 1):
                buckets.setdefault((ix, iy), []).append(i)
    checked: set[tuple[int, int]] = set()
    for group in buckets.values():
        for u in range(len(group)):
            for v in range(u + 1, len(group)):
                i, j = group[u], group[v]
                pair = (i, j) if i < j else (j, i)
                if pair in checked:
                    continue
                checked.add(pair)
                a, b = edges[i]
                c, d = edges[j]
                if len({a, b, c, d}) < 4:
                    continue
                if _proper_cross(xy[a], xy[b], xy[c], xy[d]):
                    return True
    return False


def _mesh_area(mesh: Mesh) -> float:
    t = mesh.triangles
    a = mesh.xy[t[:, 0]]
    b = mesh.xy[t[:, 1]]
    c = mesh.xy[t[:, 2]]
    cross = (b[:, 0] - a[:, 0]) * (c[:, 1] - a[:, 1]) - (b[:, 1] - a[:, 1]) * (c[:, 0] - a[:, 0])
    return 0.5 * float(np.abs(cross).sum())


def _median_nn(pts: np.ndarray) -> float:
    if len(pts) < 2:
        return float("nan")
    dist, _ = cKDTree(pts).query(pts, k=2)
    return float(np.median(dist[:, 1]))


def _edge_set(xy_tris) -> set[tuple[int, int]]:
    edges = set()
    for tri in xy_tris:
        a, b, c = (int(tri[0]), int(tri[1]), int(tri[2]))
        for u, v in ((a, b), (b, c), (c, a)):
            edges.add((u, v) if u < v else (v, u))
    return edges


def _input_corner_angles(poly: Polygon) -> list[tuple[float, float, float]]:
    """``(x, y, interior_deg)`` for every shoreline vertex."""
    rings = [np.asarray(poly.exterior.coords, dtype=float)]
    rings.extend(np.asarray(hole.coords, dtype=float) for hole in poly.interiors)
    out = []
    for ring in rings:
        if len(ring) >= 2 and np.allclose(ring[0], ring[-1]):
            ring = ring[:-1]
        n = len(ring)
        if n < 3:
            continue
        for i in range(n):
            prev = ring[(i - 1) % n]
            cur = ring[i]
            nxt = ring[(i + 1) % n]
            u = prev - cur
            v = nxt - cur
            nu = float(np.hypot(u[0], u[1]))
            nv = float(np.hypot(v[0], v[1]))
            if nu < 1.0e-8 or nv < 1.0e-8:
                continue
            cos = float(np.dot(u, v) / (nu * nv))
            ang = math.degrees(math.acos(max(-1.0, min(1.0, cos))))
            out.append((float(cur[0]), float(cur[1]), ang))
    return out


def _quality_except_corners(mesh: Mesh, corners, limit_deg: float, feature_lines=None) -> tuple[float, float]:
    """Minimum angle and maximum edge-length ratio, skipping sharp corners / feature slivers."""
    xy = mesh.xy
    p = xy[mesh.triangles]
    ab = np.hypot(p[:, 0, 0] - p[:, 1, 0], p[:, 0, 1] - p[:, 1, 1])
    bc = np.hypot(p[:, 1, 0] - p[:, 2, 0], p[:, 1, 1] - p[:, 2, 1])
    ca = np.hypot(p[:, 2, 0] - p[:, 0, 0], p[:, 2, 1] - p[:, 0, 1])
    longest = np.maximum(np.maximum(ab, bc), ca)
    shortest = np.minimum(np.minimum(ab, bc), ca)
    ratio = longest / np.maximum(shortest, 1.0e-9)
    angles = _triangle_min_angles(xy, mesh.triangles)
    sharp = [c for c in corners if c[2] < limit_deg]
    keep = np.ones(len(mesh.triangles), dtype=bool)
    feat = None
    if feature_lines:
        parts = [LineString(np.asarray(c, dtype=float)[:, :2]) for c in feature_lines if c is not None and len(c) >= 2]
        if parts:
            feat = parts[0] if len(parts) == 1 else shapely.union_all(parts)
    for i, tri in enumerate(mesh.triangles):
        if angles[i] >= limit_deg and ratio[i] <= 4.0:
            continue
        verts = xy[tri]
        # Collinear samples on a constrained shore/crest make zero-area needles; not a fan.
        if feat is not None:
            dist = np.asarray(shapely.distance(shapely.points(verts[:, 0], verts[:, 1]), feat), dtype=float)
            if float(np.max(dist)) <= 1.5:
                keep[i] = False
                continue
        if not sharp:
            continue
        for vx, vy in verts:
            for cx, cy, cang in sharp:
                if math.hypot(float(vx) - cx, float(vy) - cy) >= 1.0:
                    continue
                if angles[i] + 1.0 >= cang - 2.0:
                    keep[i] = False
                    break
            if not keep[i]:
                break
    if not np.any(keep):
        return 180.0, 1.0
    return float(angles[keep].min()), float(ratio[keep].max())


def _vertex_edge_ratio(xy: np.ndarray, tris: np.ndarray, mask: np.ndarray) -> float:
    """Largest (longest / shortest) incident-edge ratio on vertices in ``mask``."""
    if len(tris) == 0 or not np.any(mask):
        return float("nan")
    n = len(xy)
    max_e = np.zeros(n, dtype=float)
    min_e = np.full(n, np.inf, dtype=float)
    ends = (
        (tris[:, 0], tris[:, 1]),
        (tris[:, 1], tris[:, 2]),
        (tris[:, 2], tris[:, 0]),
    )
    for u, v in ends:
        length = np.hypot(xy[u, 0] - xy[v, 0], xy[u, 1] - xy[v, 1])
        np.maximum.at(max_e, u, length)
        np.maximum.at(max_e, v, length)
        np.minimum.at(min_e, u, length)
        np.minimum.at(min_e, v, length)
    sel = np.asarray(mask, dtype=bool) & np.isfinite(min_e) & (min_e > 1.0e-6)
    if not np.any(sel):
        return float("nan")
    return float(np.max(max_e[sel] / min_e[sel]))


def _max_edge_ratio(xy: np.ndarray, tris: np.ndarray) -> float:
    if len(tris) == 0:
        return float("nan")
    p = xy[tris]
    ab = np.hypot(p[:, 0, 0] - p[:, 1, 0], p[:, 0, 1] - p[:, 1, 1])
    bc = np.hypot(p[:, 1, 0] - p[:, 2, 0], p[:, 1, 1] - p[:, 2, 1])
    ca = np.hypot(p[:, 2, 0] - p[:, 0, 0], p[:, 2, 1] - p[:, 0, 1])
    longest = np.maximum(np.maximum(ab, bc), ca)
    shortest = np.minimum(np.minimum(ab, bc), ca)
    return float(np.max(longest / np.maximum(shortest, 1.0e-9)))


def _gwf_segments(mesh: Mesh) -> list[tuple[np.ndarray, np.ndarray]]:
    segs: list[tuple[np.ndarray, np.ndarray]] = []
    seen: set[tuple[int, int]] = set()
    for t in mesh.triangles:
        for a, b in ((int(t[0]), int(t[1])), (int(t[1]), int(t[2])), (int(t[2]), int(t[0]))):
            key = (a, b) if a < b else (b, a)
            if key in seen:
                continue
            seen.add(key)
            segs.append((mesh.xy[key[0]], mesh.xy[key[1]]))
    return segs


def _edge_on_gwf(p, q, segs, tol: float = 1.0) -> bool:
    """True when both endpoints lie on the same GWF edge segment."""
    for a, b in segs:
        ab = b - a
        lab2 = float(ab @ ab)
        if lab2 < 1.0e-12:
            continue

        def _t(x):
            return float(np.clip(((x - a) @ ab) / lab2, 0.0, 1.0))

        tp, tq = _t(p), _t(q)
        pp = a + tp * ab
        qq = a + tq * ab
        if np.hypot(*(p - pp)) <= tol and np.hypot(*(q - qq)) <= tol and abs(tp - tq) > 1.0e-6:
            return True
    return False


def _gwf_edge_coincidence_fraction(
    gwf: Mesh, swf: Mesh, lake: Polygon, *, stream_y: float | None = None, clear_m: float = 200.0
) -> float:
    """Fraction of SWF edges away from features that lie on a GWF triangle edge."""
    segs = _gwf_segments(gwf)
    seen: set[tuple[int, int]] = set()
    n_away = 0
    n_on = 0
    xmin, ymin, xmax, ymax = float(gwf.xy[:, 0].min()), float(gwf.xy[:, 1].min()), float(gwf.xy[:, 0].max()), float(
        gwf.xy[:, 1].max()
    )
    margin = 0.06 * max(xmax - xmin, ymax - ymin)
    for t in swf.triangles:
        for a, b in ((int(t[0]), int(t[1])), (int(t[1]), int(t[2])), (int(t[2]), int(t[0]))):
            key = (a, b) if a < b else (b, a)
            if key in seen:
                continue
            seen.add(key)
            mid = 0.5 * (swf.xy[a] + swf.xy[b])
            if mid[0] < xmin + margin or mid[0] > xmax - margin:
                continue
            if mid[1] < ymin + margin or mid[1] > ymax - margin:
                continue
            if float(lake.distance(Point(mid))) < clear_m:
                continue
            if stream_y is not None and abs(float(mid[1]) - stream_y) < clear_m:
                continue
            n_away += 1
            if _edge_on_gwf(swf.xy[a], swf.xy[b], segs):
                n_on += 1
    if n_away == 0:
        return 1.0
    return n_on / n_away


class SwfRefineTests(unittest.TestCase):
    def test_grade_reaches_regional_size(self):
        rings = grade_rings(50.0, 860.0)
        self.assertGreater(len(rings), 3)
        self.assertAlmostEqual(rings[-1][2], 860.0, delta=1.0)
        self.assertGreater(grade_width(50.0, 860.0), 1400.0)
        self.assertEqual(grade_width(800.0, 860.0), 0.0)

    def test_spacings_and_untouched_outside(self):
        mesh = _grid(400.0, 8000.0)
        h_reg = median_edge_length(mesh.xy, mesh.triangles)
        self.assertAlmostEqual(h_reg, 400.0, delta=1.0)
        lake = Polygon(
            [(3400.0 + i * 20.0, 3600.0) for i in range(61)]
            + [(4600.0, 4000.0), (3400.0, 4000.0)]
        )
        dams = [{"name": "Test Dam", "xy": (4000.0, 3590.0)}]
        stream = np.array([[2500.0, 7400.0], [5500.0, 7400.0]], dtype=float)
        refined, crests = refine_lakes(
            mesh,
            [{"polygon": lake, "dams": dams}],
            lake_h=50.0,
            dam_h=25.0,
            streams=[stream],
            stream_h=40.0,
        )

        # Free interior + fixed boundary/features; SWF must not stay glued to GWF edges.
        self.assertTrue(bool((~refined.fixed).any()), "SWF mesh should have free nodes for smoothing")
        self.assertTrue(bool(refined.fixed.any()), "SWF mesh should keep boundary/feature nodes fixed")
        self.assertLess(
            _gwf_edge_coincidence_fraction(mesh, refined, lake, stream_y=7400.0),
            0.35,
            "Away from features, most SWF edges should cross former GWF edges",
        )

        lake_pts = refined.xy[
            (refined.xy[:, 0] > 3700.0)
            & (refined.xy[:, 0] < 4300.0)
            & (refined.xy[:, 1] > 3720.0)
            & (refined.xy[:, 1] < 3880.0)
        ]
        self.assertGreater(len(lake_pts), 8)
        # Dyadic splits in the lake stay finer than the regional edge.
        self.assertGreater(_median_nn(lake_pts), 0.4 * 50.0)
        self.assertLess(_median_nn(lake_pts), h_reg)
        crest_line = LineString(np.asarray(straight_shore(lake, (4000.0, 3590.0)), dtype=float))
        cen_dam = refined.xy[refined.triangles].mean(axis=1)
        d_crest = np.asarray(shapely.distance(shapely.points(cen_dam[:, 0], cen_dam[:, 1]), crest_line), dtype=float)
        near_crest = (cen_dam[:, 0] > 3800.0) & (cen_dam[:, 0] < 4200.0) & (d_crest < 3.0 * 25.0)
        self.assertGreater(int(near_crest.sum()), 8)
        self.assertLess(_max_edge_ratio(refined.xy, refined.triangles[near_crest]), 4.0)
        self.assertTrue(crests)
        self.assertGreater(len(crests[0]["crest_xy"]), 4)

        width = grade_width(50.0, h_reg)

        edges = _edge_set(refined.triangles)
        node = cKDTree(refined.xy)
        self.assertGreater(
            _linked_fraction(
                node,
                edges,
                shoreline_chains(lake, 50.0, 25.0, [straight_shore(lake, (4000.0, 3590.0))]),
                closed=True,
                xy=refined.xy,
            ),
            0.9,
        )
        self.assertGreater(
            _linked_fraction(node, edges, [_stream_samples(stream, 40.0)], closed=False, xy=refined.xy),
            0.9,
        )

        cen = refined.xy[refined.triangles].mean(axis=1)
        d_lake = np.asarray(shapely.distance(shapely.points(cen[:, 0], cen[:, 1]), lake), dtype=float)
        lake_buf = (
            (cen[:, 1] > 4050.0)
            & (cen[:, 0] > 3600.0)
            & (cen[:, 0] < 4400.0)
            & (d_lake > 70.0)
            & (d_lake < width - 0.6 * h_reg)
        )
        self.assertGreater(int(lake_buf.sum()), 8)
        self.assertLess(_max_edge_ratio(refined.xy, refined.triangles[lake_buf]), 4.0)

        # Water side of the crest: one protected edge, so the angle bound applies.
        cen_all = refined.xy[refined.triangles].mean(axis=1)
        d_crest_all = np.asarray(
            shapely.distance(shapely.points(cen_all[:, 0], cen_all[:, 1]), crest_line), dtype=float
        )
        on_water = np.asarray(
            shapely.contains(lake, shapely.points(cen_all[:, 0], cen_all[:, 1])), dtype=bool
        )
        water_side = (
            on_water
            & (cen_all[:, 0] > 3800.0)
            & (cen_all[:, 0] < 4200.0)
            & (d_crest_all > 5.0)
            & (d_crest_all < 80.0)
        )
        self.assertGreater(int(water_side.sum()), 4)
        water_angles = _triangle_min_angles(refined.xy, refined.triangles[water_side])
        self.assertGreaterEqual(float(water_angles.min()), 20.0 - 0.05)

        stream_w = grade_width(40.0, h_reg)
        d_stream = np.abs(cen[:, 1] - 7400.0)
        stream_buf = (
            (cen[:, 0] > 3200.0)
            & (cen[:, 0] < 4800.0)
            & (d_stream > 30.0)
            & (d_stream < stream_w - 0.6 * h_reg)
        )
        self.assertGreater(int(stream_buf.sum()), 8)
        self.assertLess(_max_edge_ratio(refined.xy, refined.triangles[stream_buf]), 4.0)
        self.assertAlmostEqual(_mesh_area(refined), _mesh_area(mesh), delta=1.0)
        self.assertFalse(_has_crossing(refined))

    def test_stream_grade_meets_regional_without_long_triangles(self):
        """Fine stream against a coarse interior: no skinny seam at the grade."""
        h_fine = 50.0
        mesh = _grid(400.0, 6000.0)
        h_reg = regional_target_edge(mesh.xy, mesh.triangles, h_fine)
        self.assertAlmostEqual(h_reg, 400.0, delta=1.0)
        stream = np.array([[400.0, 3000.0], [5600.0, 3000.0]], dtype=float)
        refined, _crests = refine_lakes(
            mesh,
            [],
            lake_h=h_reg,
            dam_h=h_reg,
            streams=[stream],
            stream_h=h_fine,
        )
        self.assertTrue(bool((~refined.fixed).any()), "grade fill should leave free nodes")
        self.assertTrue(bool(refined.fixed.any()), "boundary and stream nodes stay fixed")
        xy = refined.xy
        line = LineString(stream)
        d_node = np.asarray(shapely.distance(shapely.points(xy[:, 0], xy[:, 1]), line), dtype=float)
        on_stream = d_node <= 1.5
        self.assertGreater(int(on_stream.sum()), 4)
        self.assertTrue(bool(np.all(refined.fixed[on_stream])))
        x0, x1 = 2200.0, 3800.0
        width = grade_width(h_fine, h_reg)
        band = (xy[:, 0] >= x0) & (xy[:, 0] <= x1) & (d_node >= 2.0 * h_fine) & (d_node <= width + 0.5 * h_reg)
        self.assertGreater(int(band.sum()), 8)
        self.assertFalse(bool(refined.fixed[band].any()), "new fill nodes stay free")
        # Unsmoothed grade is about 2. Laplacian and valence relief leave a few
        # transition vertices a little above that; a missed row is several times larger.
        ratio = _vertex_edge_ratio(xy, refined.triangles, band)
        self.assertLess(ratio, 2.6, f"grade-band longest/shortest incident edge is {ratio:.2f}")

        rings = grade_rings(h_fine, h_reg)
        worst = 0.0
        n_cross = 0
        n_regional = 0
        regional_worst = 0.0
        seen: set[tuple[int, int]] = set()
        for tri in refined.triangles:
            ids = (int(tri[0]), int(tri[1]), int(tri[2]))
            for u, v in ((ids[0], ids[1]), (ids[1], ids[2]), (ids[2], ids[0])):
                key = (u, v) if u < v else (v, u)
                if key in seen:
                    continue
                seen.add(key)
                mid = 0.5 * (xy[u] + xy[v])
                if float(mid[0]) < x0 or float(mid[0]) > x1:
                    continue
                du = float(d_node[u])
                dv = float(d_node[v])
                length = float(np.hypot(xy[u, 0] - xy[v, 0], xy[u, 1] - xy[v, 1]))
                far = max(du, dv)
                near = min(du, dv)
                if near <= 3.0 * h_fine and far > 3.0 * h_fine:
                    local = float(_spacing_from_rings(np.array([far]), rings, h_reg)[0])
                    worst = max(worst, length / max(local, 1.0))
                    n_cross += 1
                mid_d = 0.5 * (du + dv)
                if width - 0.5 * h_reg <= mid_d <= width + 0.5 * h_reg:
                    n_regional += 1
                    regional_worst = max(regional_worst, length)
        self.assertGreater(n_cross, 5)
        self.assertLessEqual(worst, 2.5, f"crossing edge is {worst:.2f} times the local size")
        self.assertGreater(n_regional, 5)
        self.assertLessEqual(
            regional_worst,
            2.0 * h_reg,
            f"first regional row has an edge of {regional_worst:.0f} m",
        )
        self.assertAlmostEqual(_mesh_area(refined), _mesh_area(mesh), delta=1.0)
        self.assertFalse(_has_crossing(refined))

    def test_short_crest_across_a_coarse_triangle_is_not_a_fan(self):
        # Woolwich: one ~25 m crest lying inside a single ~400 m triangle.
        # A fan from that crest out to a distant vertex would leave an angle
        # under 15 degrees or an edge more than about four times its neighbour.
        mesh = _grid(400.0, 2400.0)
        lake = Polygon(
            [
                (1050.0, 1000.0),
                (1075.0, 1000.0),
                (1300.0, 1700.0),
                (800.0, 1700.0),
            ]
        )
        refined, crests = refine_lakes(
            mesh,
            [{"polygon": lake, "dams": [{"name": "Woolwich", "xy": (1062.0, 980.0)}]}],
            lake_h=50.0,
            dam_h=25.0,
        )
        self.assertTrue(crests)
        crest = np.asarray(crests[0]["crest_xy"], dtype=float)
        self.assertGreaterEqual(len(crest), 2)
        span = float(np.max(np.hypot(crest[:, 0] - crest[0, 0], crest[:, 1] - crest[0, 1])))
        self.assertGreater(span, 10.0)
        self.assertLess(span, 40.0)
        self.assertTrue(bool((~refined.fixed).any()))
        self.assertAlmostEqual(_mesh_area(refined), _mesh_area(mesh), delta=1.0)
        self.assertFalse(_has_crossing(refined))
        crest = straight_shore(lake, (1062.0, 980.0))
        self.assertIsNotNone(crest)
        crest_line = LineString(np.asarray(crest, dtype=float))
        # Judge fan risk only near the short crest (not soft shore corners elsewhere).
        cen = refined.xy[refined.triangles].mean(axis=1)
        near = np.asarray(shapely.distance(shapely.points(cen[:, 0], cen[:, 1]), crest_line), dtype=float) < 80.0
        self.assertGreater(int(near.sum()), 2)
        ang, ratio = _quality_except_corners(
            Mesh(
                refined.xy,
                refined.fixed,
                refined.source,
                refined.triangles[near],
                refined.level,
            ),
            _input_corner_angles(lake),
            15.0,
            feature_lines=[crest],
        )
        # Soft shore corners may remain; reject true fans (needles or a crest edge
        # that reaches a distant coarse vertex).
        self.assertGreaterEqual(ang, 15.0)
        self.assertLessEqual(ratio, 6.0)
        for tri in refined.triangles[near]:
            verts = refined.xy[tri]
            for vx, vy in verts:
                d_crest = float(crest_line.distance(Point(vx, vy)))
                if d_crest <= 1.5:
                    continue
                # A fan tip: far from the short crest relative to crest length.
                self.assertLess(d_crest, 150.0)

    def test_crest_is_not_a_second_open_constraint(self):
        # Dual shore+crest sampling was packing sub-metre edges along dams.
        lake = Polygon(
            [(3400.0 + i * 20.0, 3600.0) for i in range(61)]
            + [(4600.0, 4000.0), (3400.0, 4000.0)]
        )
        crests, features, _lakes, crest_lines, streams = _collect_swf_features(
            [{"polygon": lake, "dams": [{"name": "Test Dam", "xy": (4000.0, 3590.0)}]}],
            [],
            lake_h=50.0,
            dam_h=25.0,
            stream_h=40.0,
            h_reg=400.0,
        )
        self.assertTrue(crests)
        self.assertTrue(crest_lines)
        self.assertEqual(streams, [])
        self.assertTrue(any(closed for _c, closed in features))
        self.assertFalse(any(not closed for _c, closed in features))

    def test_manual_crest_mask_is_not_a_stream(self):
        crest = np.array([[0.0, 0.0], [10.0, 0.0]])
        stream = np.array([[0.0, 20.0], [10.0, 20.0]])
        xy = np.array([[0.0, 0.0], [10.0, 0.0], [0.0, 20.0], [10.0, 20.0], [5.0, 10.0]])
        _shore, stream_m, dam = _feature_node_masks(xy, [(crest, False), (stream, False)], [crest])
        self.assertTrue(bool(dam[0] and dam[1]))
        self.assertFalse(bool(dam[2] or dam[3] or dam[4]))
        self.assertTrue(bool(stream_m[2] and stream_m[3]))
        self.assertFalse(bool(stream_m[0] or stream_m[1]))

    def test_lake_shore_nodes_are_not_fixed(self):
        """Nodes generated on the lake shore stay put and are not marked fixed."""
        mesh = _grid(200.0, 2000.0)
        lake = Polygon([(600.0, 600.0), (1400.0, 600.0), (1400.0, 1400.0), (600.0, 1400.0)])
        refined, _crests = refine_lakes(
            mesh,
            [{"polygon": lake, "dams": []}],
            lake_h=80.0,
            dam_h=80.0,
            smooth_iterations=2,
        )
        shore = LineString(lake.exterior.coords)
        dist = np.asarray(
            shapely.distance(shapely.points(refined.xy[:, 0], refined.xy[:, 1]), shore),
            dtype=float,
        )
        boundary = _boundary_vertex_mask(refined.xy, refined.triangles)
        on_shore = (dist <= 1.0) & ~boundary
        self.assertGreater(int(on_shore.sum()), 4)
        self.assertFalse(bool(refined.fixed[on_shore].any()))
        # Samples remain on the generated shoreline (not slid onto a neighbour).
        self.assertLess(float(dist[on_shore].max()), 1.0)

    def test_manual_crest_vertices_are_fixed_nodes(self):
        # Digitized bend must stay a node. Stream-style sampling fills longer segments.
        mesh = _grid(400.0, 2000.0)
        crest = np.array([[600.0, 1000.0], [800.0, 1120.0], [1000.0, 1000.0]], dtype=float)
        refined, crests = refine_lakes(
            mesh,
            [],
            lake_h=200.0,
            dam_h=50.0,
            manual_crests=[("Laurel", crest)],
            smooth_iterations=2,
        )
        stored = [row for row in crests if row["name"] == "Laurel"]
        self.assertEqual(len(stored), 1)
        samples = np.asarray(stored[0]["crest_xy"], dtype=float)
        self.assertGreater(len(samples), 3)
        tree = cKDTree(refined.xy)
        user = SOURCES.index("user")
        stream = SOURCES.index("stream")
        for x, y in crest:
            dist, i = tree.query([x, y])
            self.assertLessEqual(float(dist), 0.05)
            self.assertTrue(bool(refined.fixed[int(i)]))
            self.assertEqual(int(refined.source[int(i)]), user)
            self.assertEqual(int(refined.level[int(i)]), 0)
            self.assertNotEqual(int(refined.source[int(i)]), stream)
        # The bend is one of the stored samples, not dropped by even spacing along the whole crest.
        bend = np.hypot(samples[:, 0] - 800.0, samples[:, 1] - 1120.0)
        self.assertLessEqual(float(bend.min()), 1.0e-6)
        line = LineString(samples)
        on = [
            i
            for i, (x, y) in enumerate(refined.xy)
            if line.distance(Point(float(x), float(y))) <= 0.05 and bool(refined.fixed[i])
        ]
        self.assertGreaterEqual(len(on), len(samples))
        chainage = sorted(float(line.project(Point(refined.xy[i]))) for i in on)
        gaps = np.diff(chainage)
        self.assertLessEqual(float(gaps.max()), 50.0 * 1.05)

    def test_conestogo_like_crest_has_no_dam_needles(self):
        # Conestogo failure mode in miniature: ~200 m crest at dam_h=50 against
        # 400 m cells. Dual shore+crest constraints packed ~0.2 m edges / 2° fans.
        mesh = _grid(400.0, 2000.0)
        crest_x0, crest_x1, crest_y = 700.0, 900.0, 1000.0
        lake = Polygon(
            [
                (crest_x0, crest_y),
                (crest_x1, crest_y),
                (crest_x1 + 40.0, crest_y + 400.0),
                (crest_x0 - 40.0, crest_y + 400.0),
            ]
        )
        dam_xy = (0.5 * (crest_x0 + crest_x1), crest_y - 10.0)
        refined, crests = refine_lakes(
            mesh,
            [{"polygon": lake, "dams": [{"name": "Conestogo-like", "xy": dam_xy}]}],
            lake_h=100.0,
            dam_h=50.0,
            smooth_iterations=3,
        )
        self.assertTrue(crests)
        crest = np.asarray(crests[0]["crest_xy"], dtype=float)
        self.assertGreaterEqual(len(crest), 3)
        span = float(np.hypot(crest[-1, 0] - crest[0, 0], crest[-1, 1] - crest[0, 1]))
        self.assertGreaterEqual(span, 140.0)
        self.assertLess(span, 280.0)
        crest_line = LineString(np.asarray(straight_shore(lake, dam_xy), dtype=float))
        cen = refined.xy[refined.triangles].mean(axis=1)
        near = np.asarray(shapely.distance(shapely.points(cen[:, 0], cen[:, 1]), crest_line), dtype=float) < 80.0
        self.assertGreater(int(near.sum()), 4)
        ang, ratio = _quality_except_corners(
            Mesh(
                refined.xy,
                refined.fixed,
                refined.source,
                refined.triangles[near],
                refined.level,
            ),
            _input_corner_angles(lake),
            15.0,
            feature_lines=[crest],
        )
        self.assertGreaterEqual(ang, 15.0)
        self.assertLessEqual(ratio, 6.0)
        # No packed feature samples on the crest (the dual-constraint failure mode).
        on_crest = (
            np.asarray(
                shapely.distance(shapely.points(refined.xy[:, 0], refined.xy[:, 1]), crest_line), dtype=float
            )
            <= 1.5
        )
        pts = refined.xy[on_crest]
        self.assertGreaterEqual(len(pts), 3)
        nn = cKDTree(pts).query(pts, k=2)[0][:, 1]
        self.assertGreaterEqual(float(nn.min()), 8.0)
        self.assertFalse(_has_crossing(refined))

    def test_flip_refuses_rather_than_deleting_a_face(self):
        # Destination of the flip already has a triangle on the same side of
        # an edge. The flip must leave the two original triangles in place.
        from core.swf_refine import _AdjMesh

        xy = np.array(
            [
                [0.0, 0.0],  # 0
                [4.0, 0.0],  # 1
                [1.0, 2.0],  # 2  apex above edge 0-1
                [3.0, -2.0],  # 3  apex below edge 0-1
                [2.0, 0.5],  # 4  same side of edge 2-0 as apex 3
            ],
            dtype=float,
        )
        # Load the manifold pair first. The blocker is added afterwards:
        # construction sanitizes same-side stacks, which is the hole we are guarding.
        mesh = _AdjMesh(xy, np.array([[0, 1, 2], [0, 1, 3]], dtype=np.int64))
        mesh._add(2, 0, 4, check_manifold=False)
        self.assertFalse(mesh._flip(0, 1))
        kept = {frozenset(mesh.tris[t]) for t, flag in enumerate(mesh.alive) if flag}
        self.assertIn(frozenset((0, 1, 2)), kept)
        self.assertIn(frozenset((0, 1, 3)), kept)

    def test_seal_restores_a_one_triangle_hole(self):
        from core.swf_refine import _seal_missing_faces

        # Triangle 0-1-2 is missing. Each of its edges has one outside neighbour,
        # and every other edge at those three vertices is shared, so the hole
        # is a closed loop of its own.
        xy = np.array(
            [
                [0.0, 0.0],  # 0 A
                [3.0, 0.0],  # 1 B
                [1.5, 2.5],  # 2 C
                [1.5, -1.2],  # 3 P
                [-1.2, 1.2],  # 4 Q
                [4.2, 1.2],  # 5 R
                [-0.2, -0.8],  # 6
                [3.2, -0.8],  # 7
                [1.5, 3.6],  # 8
            ],
            dtype=float,
        )
        tris = np.array(
            [
                [0, 1, 3],
                [0, 4, 2],
                [1, 5, 2],
                [0, 3, 6],
                [0, 6, 4],
                [1, 3, 7],
                [1, 7, 5],
                [2, 4, 8],
                [2, 8, 5],
            ],
            dtype=np.int64,
        )
        sealed, n = _seal_missing_faces(xy, tris)
        self.assertEqual(n, 1)
        self.assertIn(frozenset((0, 1, 2)), {frozenset(t.tolist()) for t in sealed})

    def test_seal_restores_two_holes_that_share_a_vertex(self):
        from scipy.spatial import Delaunay

        from core.swf_refine import _point_in_mesh, _seal_missing_faces, mesh_gap_warnings

        # Two missing triangles meet at node 4 (a stream/shore junction). That
        # vertex has four boundary edges, which the degree-2 walker skipped.
        xy = np.array(
            [
                [0.0, 0.0],
                [10.0, 0.0],
                [10.0, 10.0],
                [0.0, 10.0],
                [5.0, 5.0],
                [4.0, 7.2],
                [6.0, 7.2],
                [4.0, 2.8],
                [6.0, 2.8],
            ],
            dtype=float,
        )
        holes = {frozenset((4, 5, 6)), frozenset((4, 7, 8))}
        kept = [t for t in Delaunay(xy).simplices if frozenset(int(i) for i in t) not in holes]
        self.assertEqual(len(Delaunay(xy).simplices) - len(kept), 2)
        tris = np.asarray(kept, dtype=np.int64)
        gaps = mesh_gap_warnings(xy, tris)
        self.assertEqual(len(gaps), 2)
        self.assertTrue(all(msg.startswith("Mesh gap of") for msg in gaps))
        sealed, n = _seal_missing_faces(xy, tris)
        self.assertEqual(n, 2)
        faces = {frozenset(t.tolist()) for t in sealed}
        self.assertIn(frozenset((4, 5, 6)), faces)
        self.assertIn(frozenset((4, 7, 8)), faces)
        self.assertEqual(mesh_gap_warnings(xy, sealed), [])
        self.assertTrue(_point_in_mesh(xy, sealed, 5.0, 6.5))
        self.assertTrue(_point_in_mesh(xy, sealed, 5.0, 3.5))

    def test_seal_fills_a_four_edge_hole(self):
        from scipy.spatial import Delaunay

        from core.swf_refine import _point_in_mesh, _seal_missing_faces

        xy = np.array(
            [
                [0.0, 0.0],
                [12.0, 0.0],
                [12.0, 12.0],
                [0.0, 12.0],
                [4.0, 4.0],
                [8.0, 4.0],
                [8.0, 8.0],
                [4.0, 8.0],
            ],
            dtype=float,
        )
        quad = {4, 5, 6, 7}
        kept = [t for t in Delaunay(xy).simplices if not set(int(i) for i in t) <= quad]
        sealed, n = _seal_missing_faces(xy, np.asarray(kept, dtype=np.int64))
        self.assertEqual(n, 2)
        self.assertTrue(_point_in_mesh(xy, sealed, 5.0, 6.0))
        self.assertTrue(_point_in_mesh(xy, sealed, 7.0, 6.0))
        self.assertFalse(_point_in_mesh(xy, sealed, -1.0, 6.0))

    def test_seal_orients_clockwise_faces_and_leaves_the_outline_open(self):
        from core.swf_refine import _seal_missing_faces

        xy = np.array([[0.0, 0.0], [4.0, 0.0], [4.0, 3.0], [0.0, 3.0]], dtype=float)
        tris = np.array([[0, 2, 1], [0, 2, 3]], dtype=np.int64)
        sealed, n = _seal_missing_faces(xy, tris)
        self.assertEqual(n, 0)
        self.assertEqual(len(sealed), 2)
        a, b, c = xy[sealed[:, 0]], xy[sealed[:, 1]], xy[sealed[:, 2]]
        area = 0.5 * ((b[:, 0] - a[:, 0]) * (c[:, 1] - a[:, 1]) - (b[:, 1] - a[:, 1]) * (c[:, 0] - a[:, 0]))
        self.assertTrue(np.all(area > 0.0))

    def test_sanitize_drops_same_side_and_nonmanifold_triangles(self):
        # Reproduce the MUT "Lines do not intersect" failure mode: one edge
        # shared by four triangles (three on the same side). Sanitize keeps the
        # largest triangle on each side of the edge.
        from core.swf_refine import _AdjMesh

        xy = np.array(
            [
                [0.0, 0.0],  # 0
                [10.0, 0.0],  # 1
                [5.0, 8.0],  # 2  + side
                [5.0, -8.0],  # 3  - side (largest; keep)
                [5.0, -2.0],  # 4  - side nested
                [5.0, -0.5],  # 5  - side nested needle
            ],
            dtype=float,
        )
        tris = np.array(
            [
                [0, 1, 2],
                [0, 1, 3],
                [0, 1, 4],
                [0, 1, 5],
            ],
            dtype=np.int64,
        )
        mesh = _AdjMesh(xy, tris)
        _xy, out = mesh.export()
        self.assertEqual(len(out), 2)
        kept = {frozenset(t.tolist()) for t in out}
        self.assertEqual(kept, {frozenset((0, 1, 2)), frozenset((0, 1, 3))})
        # Runtime _add must refuse a same-side stack on an existing edge.
        self.assertEqual(mesh._add(0, 1, 4), -1)

    def test_concave_ring_is_triangulated_without_crossings(self):
        from core.swf_refine import _ear_clip

        xy = np.array(
            [[0.0, 0.0], [4.0, 0.0], [4.0, 1.0], [1.0, 1.0], [1.0, 3.0], [4.0, 3.0], [4.0, 4.0], [0.0, 4.0]],
            dtype=float,
        )
        tris = _ear_clip(xy, list(range(len(xy))))
        self.assertGreaterEqual(len(tris), 6)
        self.assertFalse(_has_crossing(Mesh(xy, np.ones(len(xy), bool), np.zeros(len(xy), np.int8), np.asarray(tris, np.int64))))

    def test_regional_target_ignores_short_stream_edges(self):
        mesh = _grid(300.0, 900.0)
        # A strip of 50 m triangles, enough to pull the raw median below the 300 m grid.
        base = len(mesh.xy)
        extra = np.array([[1000.0 + i * 50.0, y] for i in range(12) for y in (0.0, 50.0)], dtype=float)
        xy = np.vstack([mesh.xy, extra])
        tris = [row for row in mesh.triangles]
        for i in range(11):
            a = base + 2 * i
            b = a + 1
            c = a + 2
            d = a + 3
            tris.append([a, c, b])
            tris.append([b, c, d])
        tris = np.asarray(tris, dtype=np.int64)
        raw = median_edge_length(xy, tris)
        target = regional_target_edge(xy, tris, 50.0)
        self.assertLess(raw, 200.0)
        self.assertAlmostEqual(target, 300.0, delta=1.0)

    def test_lake_edge_is_finer_than_the_lake_interior(self):
        lake = shapely.box(0.0, 0.0, 1000.0, 1000.0)
        coarse = shoreline_chains(lake, shore_target_m(200.0, 0.0), 50.0, [])
        fine = shoreline_chains(lake, shore_target_m(200.0, 40.0), 50.0, [])
        self.assertEqual(shore_target_m(200.0, 0.0), 200.0)
        self.assertEqual(shore_target_m(200.0, 40.0), 40.0)
        self.assertGreater(len(fine[0]), len(coarse[0]))

    def test_build_text_mentions_swf_mesh_only_when_built(self):
        import tempfile

        with tempfile.TemporaryDirectory() as tmp:
            project = Project(name="t", lat=43.0, lon=-80.7, output_folder=tmp)
            spec = MeshSpec(name="Regional")
            self.assertNotIn("swf mesh from gb", _swf_block(project, spec))
            self.assertIn("GroundElevation.list", _swf_block(project, spec))
            prefix = project.mesh_root / "Regional_swf" / "Regional_swf"
            prefix.parent.mkdir(parents=True)
            prefix.with_name(prefix.name + ".xyc").write_bytes(b"")
            text = _swf_block(project, spec)
            self.assertIn("swf mesh from gb", text)
            self.assertIn(r"..\..\2_mesh\Regional_swf\Regional_swf", text)
            self.assertIn("SWF_GroundElevation.list", text)
            spec.coincident_surface = True
            shared = _swf_block(project, spec)
            self.assertNotIn("swf mesh from gb", shared)
            self.assertIn("GroundElevation.list", shared)

    def test_drain_return_chooses_one_cell(self):
        s = FlowControlStructure(
            dam_name="Test Dam",
            lake_name="Test Lake",
            crest_m=339.24,
            crest_source="winter_level_m",
            x_up=8.0,
            y_up=0.0,
            z_up=336.0,
            x_down=10.0,
            y_down=0.0,
            z_down=99.0,
            crest_xy=((1.0, 2.0), (3.0, 2.0), (5.0, 2.0)),
        )
        text = instructions_text([s])
        self.assertEqual(text.count("choose cell at xyz"), 1)
        self.assertEqual(text.count("drain return name"), 1)
        self.assertIn("Test Dam", text)
        self.assertEqual(text.count("swf drain return"), 1)
        self.assertIn("8.000000 0.000000 336.000000", text)
        self.assertEqual(text.split("swf drain return")[1].split()[0], "339.240000")
        self.assertNotIn("1.000000 2.000000", text)

    def test_node_on_boundary_edge_is_spliced_into_the_ring(self):
        from core.mesh import triangulate
        from core.swf_refine import MIN_TRI_AREA, _boundary_rings

        xy = np.array(
            [[0.0, 0.0], [10.0, 0.0], [10.0, 10.0], [0.0, 10.0], [5.0, 0.0], [5.0, 5.0]],
            dtype=float,
        )
        mesh = Mesh(xy, np.ones(len(xy), dtype=bool), np.zeros(len(xy), dtype=np.int8))
        rings = [[0, 1, 2, 3]]
        out, warnings = triangulate(
            mesh,
            rings,
            Polygon([(0.0, 0.0), (10.0, 0.0), (10.0, 10.0), (0.0, 10.0)]),
            spacing=20.0,
            log=lambda *_a, **_k: None,
        )
        self.assertEqual(warnings, [])
        self.assertEqual(len(rings[0]), 5)
        self.assertEqual(out.n_nodes, 6)

        def vid(x, y) -> int:
            hit = np.where(np.isclose(out.xy[:, 0], x) & np.isclose(out.xy[:, 1], y))[0]
            self.assertEqual(len(hit), 1)
            return int(hit[0])

        a, b, mid = vid(0.0, 0.0), vid(10.0, 0.0), vid(5.0, 0.0)
        edges: set[tuple[int, int]] = set()
        for tri in out.triangles:
            verts = [int(v) for v in tri]
            for i in range(3):
                u, w = verts[i], verts[(i + 1) % 3]
                edges.add((u, w) if u < w else (w, u))
        self.assertNotIn(tuple(sorted((a, b))), edges)
        self.assertIn(tuple(sorted((a, mid))), edges)
        self.assertIn(tuple(sorted((mid, b))), edges)
        i = rings[0].index(mid)
        self.assertEqual({rings[0][(i - 1) % 5], rings[0][(i + 1) % 5]}, {a, b})
        for ring in _boundary_rings(out.xy, out.triangles):
            self.assertGreater(abs(float(Polygon(out.xy[ring]).area)), MIN_TRI_AREA)
        self.assertTrue(shapely.covers(Polygon(out.xy[rings[0]]), Point(5.0, 5.0)))

    def test_triangulate_names_the_pass_and_advances_progress(self):
        from core.mesh import triangulate

        notes: list[str] = []
        ticks: list[float] = []
        xy = np.array(
            [[0.0, 0.0], [10.0, 0.0], [10.0, 10.0], [0.0, 10.0], [4.0, 5.0]],
            dtype=float,
        )
        mesh = Mesh(xy, np.ones(len(xy), dtype=bool), np.zeros(len(xy), dtype=np.int8))
        triangulate(
            mesh,
            [[0, 1, 2, 3]],
            Polygon([(0.0, 0.0), (10.0, 0.0), (10.0, 10.0), (0.0, 10.0)]),
            spacing=20.0,
            log=notes.append,
            progress=ticks.append,
            progress_lo=55.0,
            progress_hi=65.0,
        )
        self.assertTrue(any("pass 1 of 7" in note and "triangulating 5 nodes" in note for note in notes))
        self.assertTrue(any(note.startswith("  Checking ") and "flat gaps" in note for note in notes))
        self.assertGreaterEqual(ticks[0], 55.0)
        self.assertLess(ticks[0], 65.0)
        self.assertAlmostEqual(ticks[-1], 65.0)

    def test_repair_drops_flat_triangle_and_keeps_the_outline(self):
        from core.mesh import repair_flat_planform
        from core.swf_refine import MIN_TRI_AREA

        xy = np.array(
            [[0.0, 0.0], [10.0, 0.0], [10.0, 10.0], [0.0, 10.0], [5.0, 1.0e-8]],
            dtype=float,
        )
        tris = np.array([[0, 1, 2], [0, 2, 3], [0, 1, 4]], dtype=np.int64)
        mesh = Mesh(xy, np.ones(len(xy), dtype=bool), np.zeros(len(xy), dtype=np.int8), tris)
        out, warnings = repair_flat_planform(mesh, log=lambda *_a, **_k: None)
        self.assertEqual(warnings, [])
        areas = []
        cover = []
        for tri in out.triangles:
            poly = Polygon(out.xy[tri])
            areas.append(poly.area)
            cover.append(poly)
        self.assertTrue(areas)
        self.assertTrue(all(area > MIN_TRI_AREA for area in areas))
        union = shapely.unary_union(cover)
        self.assertAlmostEqual(union.area, 100.0, delta=1.0e-6)
        self.assertTrue(union.covers(Point(5.0, 5.0)))

    def test_interior_node_is_left_unchanged(self):
        from core.mesh import repair_flat_planform

        xy = np.array([[0.0, 0.0], [10.0, 0.0], [0.0, 10.0], [3.0, 3.0]], dtype=float)
        tris = np.array([[0, 1, 3], [1, 2, 3], [2, 0, 3]], dtype=np.int64)
        mesh = Mesh(xy, np.ones(len(xy), dtype=bool), np.zeros(len(xy), dtype=np.int8), tris)
        out, warnings = repair_flat_planform(mesh, log=lambda *_a, **_k: None)
        self.assertEqual(warnings, [])
        self.assertEqual(
            {frozenset(int(v) for v in tri) for tri in out.triangles},
            {frozenset(int(v) for v in tri) for tri in tris},
        )
        self.assertTrue(np.allclose(out.xy, xy))

    def test_recover_splits_a_chord_at_the_vertex_on_it(self):
        from core.swf_refine import _AdjMesh

        xy = np.array([[0.0, 0.0], [10.0, 0.0], [5.0, 6.0], [5.0, 0.0]], dtype=float)
        mesh = _AdjMesh(xy, np.array([[0, 1, 2]], dtype=np.int64))
        mesh.recover(0, 1, 1.0)
        _xy, out = mesh.export()
        edges: set[tuple[int, int]] = set()
        for a, b, c in out:
            for u, v in ((int(a), int(b)), (int(b), int(c)), (int(c), int(a))):
                edges.add((u, v) if u < v else (v, u))
        self.assertNotIn((0, 1), edges)
        self.assertIn((0, 3), edges)
        self.assertIn((1, 3), edges)
        self.assertAlmostEqual(sum(Polygon(xy[[a, b, c]]).area for a, b, c in out), 30.0, delta=1.0e-6)


if __name__ == "__main__":
    unittest.main()
