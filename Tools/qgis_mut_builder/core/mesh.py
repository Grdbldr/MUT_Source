"""2D Delaunay triangle mesh of the regional model area, for MUT's ``2d mesh from gb`` instruction.

Fixed points lie along the regional boundary (every ``boundary_spacing_m``) and at optional user points; free points
fill the interior on a hexagonal lattice at ``target_element_size_m`` (legacy YAML may still give a count via
``interior_points``). Optional ranked streams (see ``streams.py``) add interior nodes and constrained edges, but those
stream nodes stay free so Laplacian smoothing can move them (only stream outlets that join the model boundary are
fixed, as boundary nodes). The Delaunay triangulation is clipped to the polygon formed by the boundary points; missing
boundary and stream edges are recovered by inserting midpoints (boundary midpoints fixed, stream midpoints free). Free
nodes may be moved by Laplacian smoothing. A node shared by more than six triangles may receive an extra free node
in that fan; the new node stays free so the relaxation that follows can move it. Nodes keep their ``fixed`` flag in
every output so later relaxation can respect it.
"""

from __future__ import annotations

import csv
import heapq
import json
import math
import struct
from dataclasses import asdict, dataclass, field
from pathlib import Path
from typing import Callable

import numpy as np
import shapely
from osgeo import gdal, ogr, osr
from scipy.spatial import Delaunay, cKDTree
from shapely import wkt as shapely_wkt
from shapely.geometry import LineString, MultiPolygon, Polygon

from .boundary import boundary_wkt
from .project import MeshSpec, Project

SOURCES = ("boundary", "interior", "user", "inserted", "stream")
EDGE_RECOVERY_PASSES = 6
# A node this close to a segment, strictly between its ends, lies on that edge.
# Matches ``swf_refine._EDGE_TOL``.
EDGE_ON_TOL = 1.0e-4
# Plan area at or below this is flat. Matches ``swf_refine.MIN_TRI_AREA``.
FLAT_TRI_AREA = 1.0e-4
LARGE_MESH_NODES = 500_000
GB_PATH_MAX = 80
NCHOS_HEADER = 80


def gb_path_too_long(slug: str, stream_levels: list[int] | None = None) -> str | None:
    """Error text when a Grid Builder path will be clipped by MUT's 80-character read.

    The mesh name is used twice (folder and file). Stream-level ``.nchos`` names are the
    longest lines. Returns None when every path fits.
    """
    rel = f"..\\..\\2_mesh\\{slug}\\{slug}"
    paths = [rel]
    for level in stream_levels or []:
        paths.append(f"{rel}.nchos.Stream level {int(level)}")
    if stream_levels:
        paths.append(f"{rel}.nchos.Streams")
        paths.append(f"{rel}.nchos.Outlet")
    longest = max(paths, key=len)
    if len(longest) <= GB_PATH_MAX:
        return None
    extra = len(longest) - 2 * len(slug)
    max_slug = max(1, (GB_PATH_MAX - extra) // 2)
    return (
        f"Mesh name '{slug}' is {len(slug)} characters and makes a {len(longest)}-character path "
        f"('{longest}'). MUT reads at most {GB_PATH_MAX} characters and would look for a clipped file. "
        f"Shorten the mesh name to {max_slug} characters or fewer."
    )

Chain = tuple[list[int], int]  # (node indices along a stream, downstream last; stream level)


@dataclass
class Mesh:
    xy: np.ndarray  # (n, 2) float64
    fixed: np.ndarray  # (n,) bool
    source: np.ndarray  # (n,) int8 index into SOURCES
    triangles: np.ndarray = field(default_factory=lambda: np.zeros((0, 3), dtype=np.int64))  # 0-based, CCW
    level: np.ndarray | None = None  # (n,) int8 stream level of the node, 0 = not on a stream

    def __post_init__(self) -> None:
        if self.level is None:
            self.level = np.zeros(len(self.xy), np.int8)

    @property
    def n_nodes(self) -> int:
        return len(self.xy)


@dataclass
class MeshResult:
    ok: bool = False
    mesh: Mesh | None = None
    interior_spacing_m: float = 0.0
    outputs: dict[str, Path] = field(default_factory=dict)
    stats: dict = field(default_factory=dict)
    warnings: list[str] = field(default_factory=list)


def mesh_outputs(project: Project, spec: MeshSpec) -> dict[str, Path]:
    folder = project.mesh_dir(spec)
    stem = spec.slug
    return {
        "folder": folder,
        "gb_prefix": folder / stem,
        "gpkg": folder / f"{stem}.gpkg",
        "xy_csv": folder / f"{stem}_xyCoord.csv",
        "idnode_csv": folder / f"{stem}_idNode.csv",
        "summary": folder / "mesh.json",
        "snippet": folder / "mut_snippet.txt",
    }


# ---------------------------------------------------------------- geometry


def model_polygon(project: Project) -> Polygon | MultiPolygon:
    """Regional boundary in the project CRS."""
    if not project.has_boundary or not project.boundary_file or not Path(project.boundary_file).exists():
        grid = project.regional_grid()
        return shapely.box(grid.xmin, grid.ymin, grid.xmax, grid.ymax)
    geom = shapely_wkt.loads(boundary_wkt(Path(project.boundary_file), project.epsg))
    geom = shapely.make_valid(geom)
    polys = [g for g in getattr(geom, "geoms", [geom]) if isinstance(g, (Polygon, MultiPolygon))]
    if not polys:
        raise ValueError("The model boundary contains no polygon")
    return shapely.unary_union(polys)


def _parts(geom) -> list[Polygon]:
    return [g for g in getattr(geom, "geoms", [geom]) if isinstance(g, Polygon) and not g.is_empty]


def _resample_ring(coords: np.ndarray, ds: float, tolerance: float = 0.0) -> np.ndarray:
    """Points along a closed ring: every ring vertex, with sides longer than ``ds`` split into equal pieces.

    ``tolerance`` > 0 first removes vertices with Douglas-Peucker (the mesh outline then stays within ``tolerance``
    of the ring); 0 drops only duplicate and collinear vertices, so mesh edges lie exactly on the ring.
    """
    ring = shapely.LinearRing(coords)
    simple = shapely.simplify(ring, max(tolerance, 1e-6 * ds), preserve_topology=True)
    corners = np.asarray(simple.coords)[:-1]
    if len(corners) < 3:
        corners = np.asarray(ring.coords)[:-1]
    out = []
    for a, b in zip(corners, np.roll(corners, -1, axis=0)):
        n = max(1, math.ceil(np.hypot(*(b - a)) / ds - 1e-9))
        t = np.arange(n)[:, None] / n
        out.append(a + t * (b - a))
    return np.vstack(out)


def boundary_points(
    polygon, ds: float, tolerance: float = 0.0
) -> tuple[np.ndarray, list[np.ndarray], Polygon | MultiPolygon]:
    """Fixed points on every exterior ring and hole; returns (points, rings of point indices, mesh polygon).

    The mesh polygon joins the boundary points with straight sides; triangles are clipped to it. With
    ``tolerance`` 0 it is the model boundary itself.
    """
    pts: list[np.ndarray] = []
    rings: list[np.ndarray] = []
    parts = []
    start = 0
    for part in _parts(polygon):
        shell = _resample_ring(np.asarray(part.exterior.coords), ds, tolerance)
        holes = [_resample_ring(np.asarray(h.coords), ds, tolerance) for h in part.interiors]
        holes = [h for h in holes if len(h) >= 3]
        for ring in [shell] + holes:
            pts.append(ring)
            rings.append(np.arange(start, start + len(ring)))
            start += len(ring)
        parts.append(Polygon(shell, holes))
    if not pts:
        raise ValueError("The model boundary is empty")
    mesh_poly = shapely.make_valid(MultiPolygon(parts) if len(parts) > 1 else parts[0])
    return np.vstack(pts), rings, mesh_poly


def _hex_lattice(polygon, h: float) -> np.ndarray:
    xmin, ymin, xmax, ymax = polygon.bounds
    c = polygon.centroid
    dy = h * math.sqrt(3.0) / 2.0
    j0, j1 = math.floor((ymin - c.y) / dy) - 1, math.ceil((ymax - c.y) / dy) + 1
    i0, i1 = math.floor((xmin - c.x) / h) - 1, math.ceil((xmax - c.x) / h) + 1
    jj, ii = np.mgrid[j0 : j1 + 1, i0 : i1 + 1]
    x = c.x + (ii + 0.5 * (jj % 2)) * h
    y = c.y + jj * dy
    return np.column_stack([x.ravel(), y.ravel()])


def _lattice_inside(polygon, h: float, fixed_tree: cKDTree | None) -> np.ndarray:
    pts = _hex_lattice(polygon, h)
    inner = polygon.buffer(-0.5 * h)
    if inner.is_empty:
        return np.zeros((0, 2))
    pts = pts[shapely.contains_xy(inner, pts[:, 0], pts[:, 1])]
    if fixed_tree is not None and len(pts):
        dist, _ = fixed_tree.query(pts, k=1)
        pts = pts[dist >= 0.5 * h]
    return pts


def estimated_spacing(area_m2: float, n: int) -> float:
    """Hexagonal-lattice spacing giving ``n`` points over ``area_m2``."""
    return math.sqrt(2.0 * area_m2 / (math.sqrt(3.0) * max(n, 1)))


def estimated_count(area_m2: float, h: float) -> int:
    """Approximate hexagonal-lattice point count for spacing ``h`` over ``area_m2``."""
    return max(1, int(round(2.0 * area_m2 / (math.sqrt(3.0) * max(h, 1.0e-9) ** 2))))


def effective_target_spacing(spec: MeshSpec, area_m2: float) -> float:
    """Regional interior lattice spacing from ``target_element_size_m``, or legacy ``interior_points``."""
    if float(spec.target_element_size_m) > 0.0:
        return float(spec.target_element_size_m)
    return estimated_spacing(area_m2, spec.interior_points)


def points_at_spacing(
    polygon, h: float, fixed_xy: np.ndarray | None = None
) -> tuple[np.ndarray, float]:
    """Free points on a hexagonal lattice of spacing ``h`` inside ``polygon``; returns (points, spacing).

    Lattice points closer than half the spacing to any of ``fixed_xy`` are dropped.
    """
    tree = cKDTree(fixed_xy) if fixed_xy is not None and len(fixed_xy) else None
    return _lattice_inside(polygon, h, tree), float(h)


def interior_points(polygon, n: int, fixed_xy: np.ndarray | None = None) -> tuple[np.ndarray, float]:
    """About ``n`` free points on a hexagonal lattice inside ``polygon``; returns (points, spacing).

    Lattice points closer than half the spacing to any of ``fixed_xy`` are dropped.
    Prefer ``points_at_spacing`` when the target is a metre size rather than a count.
    """
    tree = cKDTree(fixed_xy) if fixed_xy is not None and len(fixed_xy) else None
    h0 = estimated_spacing(polygon.area, n)
    best_pts, best_h = _lattice_inside(polygon, h0, tree), h0
    lo, hi = 0.3 * h0, 2.0 * h0
    for _ in range(25):
        if abs(len(best_pts) - n) <= max(1, n // 200):
            break
        mid = 0.5 * (lo + hi)
        pts = _lattice_inside(polygon, mid, tree)
        if abs(len(pts) - n) < abs(len(best_pts) - n):
            best_pts, best_h = pts, mid
        if len(pts) > n:
            lo = mid
        else:
            hi = mid
    return best_pts, best_h


def user_points(path: Path, epsg: int, polygon) -> np.ndarray:
    """Points (and vertices of any line/polygon features) from a vector file, in ``epsg``, inside ``polygon``.

    CSV files need x/y columns (x, xcoord, easting, lon, ...) and are taken to be in ``epsg`` unless they carry a CRS.
    """
    options = []
    if path.suffix.lower() == ".csv":
        options = [
            "X_POSSIBLE_NAMES=x,xcoord,x_coord,easting,east,lon,longitude",
            "Y_POSSIBLE_NAMES=y,ycoord,y_coord,northing,north,lat,latitude",
            "KEEP_GEOM_COLUMNS=NO",
        ]
    ds = gdal.OpenEx(str(path), gdal.OF_VECTOR, open_options=options)
    if ds is None:
        raise RuntimeError(f"Cannot open fixed point file {path}")
    layer = ds.GetLayer(0)
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(epsg)
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    srs = layer.GetSpatialRef()
    transform = None
    if srs is not None:
        src = srs.Clone()
        src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
        if not src.IsSame(dst):
            transform = osr.CoordinateTransformation(src, dst)
    xy = []
    for feat in layer:
        geom = feat.GetGeometryRef()
        if geom is None:
            continue
        geom = geom.Clone()
        if transform is not None:
            geom.Transform(transform)
        g = shapely_wkt.loads(geom.ExportToWkt())
        xy.extend(shapely.get_coordinates(g)[:, :2].tolist())
    if not xy:
        return np.zeros((0, 2))
    arr = np.unique(np.asarray(xy, dtype=float), axis=0)
    return arr[shapely.contains_xy(polygon, arr[:, 0], arr[:, 1])]


def _resample_path(line: LineString, anchors: list[float], ds: float) -> np.ndarray:
    """Points along ``line`` at every anchor distance, with the stretches between split into pieces up to ``ds``."""
    pos = np.unique(np.clip(np.asarray(anchors, float), 0.0, line.length))
    out = [pos[:1]]
    for a, b in zip(pos[:-1], pos[1:]):
        if b - a < 1e-6:
            continue
        n = max(1, math.ceil((b - a) / ds - 1e-9))
        out.append(a + (b - a) * np.arange(1, n + 1) / n)
    return shapely.get_coordinates(shapely.line_interpolate_point(line, np.concatenate(out)))


def stream_points(
    paths: list,
    mesh_poly,
    bxy: np.ndarray,
    rings: list[list[int]],
    ds: float,
    ds_boundary: float,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, list[Chain], np.ndarray]:
    """Nodes along ranked streams (``streams.StreamPath``) inside the mesh polygon.

    Paths are resampled every ``ds`` with nodes at every junction and end; nodes of different streams closer than
    ``ds / 4`` merge (the lower level keeps its position); outlets on the boundary join the boundary rings (``rings``
    is updated in place) and become fixed boundary nodes; other stream nodes within ``ds_boundary / 4`` of the
    boundary are dropped. Remaining stream nodes are free during smoothing (edges along the chains are still
    recovered so streams stay in the triangulation topology).

    Returns (boundary points, boundary levels, stream points, chains, stream point levels); chain indices refer to
    the boundary points followed by the stream points.
    """
    blevel = np.zeros(len(bxy), np.int8)
    paths = sorted(paths, key=lambda p: p.level)
    if not paths:
        return bxy, blevel, np.zeros((0, 2)), [], np.zeros(0, np.int8)
    lines = [LineString(p.coords) for p in paths]
    ends = shapely.points(np.array([c for p in paths for c in (p.coords[0], p.coords[-1])]))
    anchors = [[0.0, ln.length] for ln in lines]
    tree = shapely.STRtree(lines)
    pts_idx, line_idx = tree.query(shapely.buffer(ends, 0.5), predicate="intersects")
    for k, j in zip(pts_idx, line_idx):
        if k // 2 != j:
            anchors[j].append(lines[j].project(ends[k]))

    pts, lev, chains_local = [], [], []
    for p, ln, anc in zip(paths, lines, anchors):
        xy = _resample_path(ln, anc, ds)
        chains_local.append((list(range(len(pts), len(pts) + len(xy))), p.level))
        pts.extend(xy.tolist())
        lev.extend([p.level] * len(xy))
    pts, lev = np.asarray(pts), np.asarray(lev, np.int8)

    # Merge nearby nodes: union-find keeping the lowest level (then first) node as representative.
    parent = np.arange(len(pts))

    def find(i: int) -> int:
        while parent[i] != i:
            parent[i] = parent[parent[i]]
            i = parent[i]
        return i

    order_key = lev.astype(np.int64) * len(pts) + np.arange(len(pts))
    for i, j in sorted(cKDTree(pts).query_pairs(0.25 * ds), key=lambda ij: min(order_key[ij[0]], order_key[ij[1]])):
        ri, rj = find(i), find(j)
        if ri != rj:
            if order_key[rj] < order_key[ri]:
                ri, rj = rj, ri
            parent[rj] = ri
    rep = np.array([find(i) for i in range(len(pts))])
    reps = np.unique(rep)
    rep_level = np.zeros(len(pts), np.int8)
    for i in range(len(pts)):
        r = rep[i]
        rep_level[r] = lev[i] if rep_level[r] == 0 else min(rep_level[r], lev[i])

    # Outlets on the boundary join the rings; other nodes close to the boundary are dropped.
    boundary = mesh_poly.boundary
    dist = shapely.distance(shapely.points(pts[reps]), boundary)
    target = np.full(len(pts), -2, np.int64)  # -2 stream node, -1 dropped, >= 0 boundary index
    btree = cKDTree(bxy)
    seg_ring, seg_pos, seg_a, seg_b = [], [], [], []
    for r, ring in enumerate(rings):
        for k in range(len(ring)):
            seg_ring.append(r)
            seg_pos.append(k)
            seg_a.append(bxy[ring[k]])
            seg_b.append(bxy[ring[(k + 1) % len(ring)]])
    seg_a, seg_b = np.asarray(seg_a), np.asarray(seg_b)
    new_b: list[np.ndarray] = []
    inserts: dict[tuple[int, int], list[tuple[float, int]]] = {}
    tol_on = 1e-6 * ds + 1e-6
    for r_i, d in zip(reps, dist):
        if d < tol_on:
            near_d, near_i = btree.query(pts[r_i])
            if near_d < 0.25 * ds_boundary:
                target[r_i] = int(near_i)
            else:
                ab = seg_b - seg_a
                t = np.clip(((pts[r_i] - seg_a) * ab).sum(axis=1) / np.maximum((ab * ab).sum(axis=1), 1e-30), 0, 1)
                s = int(np.argmin(np.hypot(*(seg_a + t[:, None] * ab - pts[r_i]).T)))
                idx = len(bxy) + len(new_b)
                new_b.append(pts[r_i])
                inserts.setdefault((seg_ring[s], seg_pos[s]), []).append((float(t[s]), idx))
                target[r_i] = idx
        elif d < 0.25 * ds_boundary:
            target[r_i] = -1
    if new_b:
        bxy = np.vstack([bxy, new_b])
        blevel = np.zeros(len(bxy), np.int8)
        by_ring: dict[int, list[tuple[int, list[int]]]] = {}
        for (r, k), items in inserts.items():
            by_ring.setdefault(r, []).append((k, [i for _, i in sorted(items)]))
        for r, items in by_ring.items():
            ring = list(rings[r])
            for k, ids in sorted(items, reverse=True):
                ring[k + 1 : k + 1] = ids
            rings[r] = ring
    keep = [r for r in reps if target[r] == -2]
    for n, r in enumerate(keep):
        target[r] = len(bxy) + n
    sxy = pts[keep] if keep else np.zeros((0, 2))
    slevel = rep_level[keep] if keep else np.zeros(0, np.int8)
    for r in reps:
        if 0 <= target[r] < len(bxy):
            b = int(target[r])
            blevel[b] = rep_level[r] if blevel[b] == 0 else min(blevel[b], rep_level[r])

    # Chains in final indices, split where nodes were dropped or a link leaves the mesh polygon.
    all_xy = np.vstack([bxy, sxy]) if len(sxy) else bxy
    inside = mesh_poly.buffer(1e-6 * ds)
    chains: list[Chain] = []
    for local, level in chains_local:
        ids: list[int] = []
        for i in local:
            t = int(target[rep[i]])
            if t < 0:
                if len(ids) > 1:
                    chains.append((ids, level))
                ids = []
                continue
            if ids and ids[-1] == t:
                continue
            if ids and not shapely.covered_by(LineString([all_xy[ids[-1]], all_xy[t]]), inside):
                if len(ids) > 1:
                    chains.append((ids, level))
                ids = []
            ids.append(t)
        if len(ids) > 1:
            chains.append((ids, level))
    return bxy, blevel, sxy, chains, slevel


def densify_chains(xy: np.ndarray, chains: list[Chain], step: float) -> np.ndarray:
    """Points every ``step`` along the stream chains (for keeping the interior lattice off the streams)."""
    out = []
    for ids, _ in chains:
        c = xy[ids]
        for a, b in zip(c[:-1], c[1:]):
            n = max(1, math.ceil(np.hypot(*(b - a)) / step))
            out.append(a + (b - a) * (np.arange(n) / n)[:, None])
        out.append(c[-1:])
    return np.vstack(out) if out else np.zeros((0, 2))


# ---------------------------------------------------------------- triangulation


def _orient_ccw(xy: np.ndarray, tris: np.ndarray) -> np.ndarray:
    a, b, c = xy[tris[:, 0]], xy[tris[:, 1]], xy[tris[:, 2]]
    cross = (b[:, 0] - a[:, 0]) * (c[:, 1] - a[:, 1]) - (b[:, 1] - a[:, 1]) * (c[:, 0] - a[:, 0])
    tris = tris.copy()
    flip = cross < 0
    tris[flip, 1], tris[flip, 2] = tris[flip, 2], tris[flip, 1].copy()
    return tris


def _areas(xy: np.ndarray, tris: np.ndarray) -> np.ndarray:
    a, b, c = xy[tris[:, 0]], xy[tris[:, 1]], xy[tris[:, 2]]
    return 0.5 * ((b[:, 0] - a[:, 0]) * (c[:, 1] - a[:, 1]) - (b[:, 1] - a[:, 1]) * (c[:, 0] - a[:, 0]))


def _edge_set(tris: np.ndarray) -> set[tuple[int, int]]:
    e = np.vstack([tris[:, [0, 1]], tris[:, [1, 2]], tris[:, [2, 0]]])
    e.sort(axis=1)
    return set(map(tuple, e.tolist()))


def _on_segment(xy: np.ndarray, v: int, a: int, b: int, edge_tol: float) -> float | None:
    """Parameter of node ``v`` along ``a``–``b`` when it lies on that open segment."""
    pa = xy[a]
    pb = xy[b]
    ab = pb - pa
    length2 = float(ab[0] * ab[0] + ab[1] * ab[1])
    if length2 <= 1.0e-18:
        return None
    p = xy[v]
    t = float(((p[0] - pa[0]) * ab[0] + (p[1] - pa[1]) * ab[1]) / length2)
    if t <= 1.0e-6 or t >= 1.0 - 1.0e-6:
        return None
    proj = pa + t * ab
    if float(np.hypot(p[0] - proj[0], p[1] - proj[1])) > edge_tol:
        return None
    return t


def _nodes_on_segment(xy, tree, a: int, b: int, ban: set[int], edge_tol: float) -> list[int]:
    """Nodes strictly on segment ``a``–``b``, ordered from ``a`` toward ``b``."""
    pa = xy[a]
    pb = xy[b]
    length = float(np.hypot(*(pb - pa)))
    if length <= 1.0e-9:
        return []
    mid = 0.5 * (pa + pb)
    hits: list[tuple[float, int]] = []
    for raw in tree.query_ball_point(mid, 0.5 * length + edge_tol):
        v = int(raw)
        if v in ban:
            continue
        t = _on_segment(xy, v, a, b, edge_tol)
        if t is None:
            continue
        hits.append((t, v))
    hits.sort()
    return [v for _t, v in hits]


def _splice_sequence(xy, seq: list[int], closed: bool, tree, edge_tol: float) -> list[int]:
    """Insert nodes that lie on ``seq`` into that polyline, in parameter order."""
    if len(seq) < 2:
        return [int(i) for i in seq]
    members = {int(i) for i in seq}
    m = len(seq)
    limit = m if closed else m - 1
    extra: list[list[tuple[float, int]]] = [[] for _ in range(limit)]
    for k in range(limit):
        i = int(seq[k])
        j = int(seq[(k + 1) % m])
        for v in _nodes_on_segment(xy, tree, i, j, members, edge_tol):
            t = _on_segment(xy, v, i, j, edge_tol)
            if t is None:
                continue
            extra[k].append((t, v))
            members.add(v)
    if not any(extra):
        return [int(i) for i in seq]
    out: list[int] = []
    for k in range(m):
        out.append(int(seq[k]))
        if k < limit and extra[k]:
            extra[k].sort()
            out.extend(v for _t, v in extra[k])
    return out


def _splice_constraints(xy, rings: list[list[int]], chains: list[Chain], edge_tol: float = EDGE_ON_TOL) -> None:
    """Split ring and chain edges at nodes that already lie on them."""
    if len(xy) == 0 or (not rings and not chains):
        return
    tree = cKDTree(np.asarray(xy, dtype=float))
    xy = np.asarray(xy, dtype=float)
    for r, ring in enumerate(rings):
        rings[r] = _splice_sequence(xy, list(ring), True, tree, edge_tol)
    for c, (ids, level) in enumerate(chains):
        chains[c] = (_splice_sequence(xy, list(ids), False, tree, edge_tol), level)


def _ccw_directed_edge(tri, a: int, b: int) -> tuple[int, int, int] | None:
    """CCW direction of undirected edge ``a``–``b`` in ``tri``, and the opposite vertex."""
    verts = [int(tri[0]), int(tri[1]), int(tri[2])]
    for i in range(3):
        u = verts[i]
        w = verts[(i + 1) % 3]
        if {u, w} == {a, b}:
            return u, w, verts[(i + 2) % 3]
    return None


def _same_side_conflict(xy, tris, u: int, v: int, apex: int, min_area: float) -> bool:
    """True when triangle ``u v apex`` is flat or sits on the same side of ``uv`` as an existing triangle."""
    pa, pb, pc = xy[u], xy[v], xy[apex]
    ou = (pb[0] - pa[0]) * (pc[1] - pa[1]) - (pb[1] - pa[1]) * (pc[0] - pa[0])
    if abs(ou) <= 2.0 * min_area:
        return True
    for tri in tris:
        verts = (int(tri[0]), int(tri[1]), int(tri[2]))
        if u not in verts or v not in verts:
            continue
        old = next(w for w in verts if w != u and w != v)
        po = xy[old]
        ov = (pb[0] - pa[0]) * (po[1] - pa[1]) - (pb[1] - pa[1]) * (po[0] - pa[0])
        if ou * ov > 0.0:
            return True
    return False


def _split_covered_edges(xy, tris: np.ndarray, edge_tol: float, min_area: float) -> tuple[np.ndarray, int]:
    """Replace each triangle edge that hides a node with the two edges through that node."""
    if len(tris) == 0 or len(xy) == 0:
        return tris, 0
    tree = cKDTree(xy)
    n_split = 0
    skipped: set[tuple[int, int]] = set()
    for _ in range(len(xy) + 1):
        if len(tris) == 0:
            break
        tris = _orient_ccw(xy, tris)
        edge_parents: dict[tuple[int, int], list[int]] = {}
        for ti, tri in enumerate(tris):
            verts = (int(tri[0]), int(tri[1]), int(tri[2]))
            for i in range(3):
                u, w = verts[i], verts[(i + 1) % 3]
                key = (u, w) if u < w else (w, u)
                edge_parents.setdefault(key, []).append(ti)
        split_key = None
        mids: list[int] = []
        for key, parents in edge_parents.items():
            if key in skipped:
                continue
            found = _nodes_on_segment(xy, tree, key[0], key[1], {key[0], key[1]}, edge_tol)
            # An apex of every triangle on this edge is that triangle itself, not a chord.
            usable = [
                m
                for m in found
                if any(m not in (int(v) for v in tris[ti]) for ti in parents)
            ]
            if usable:
                split_key = key
                mids = usable
                break
        if split_key is None:
            break
        a, b = split_key
        parents = edge_parents[split_key]
        parent_set = set(parents)
        kept = [tris[i] for i in range(len(tris)) if i not in parent_set]
        children: list[list[int]] = []
        replaced = False
        for ti in parents:
            verts = {int(v) for v in tris[ti]}
            use = [m for m in mids if m not in verts]
            if not use:
                area = abs(float(_areas(xy, tris[ti : ti + 1])[0]))
                if area > min_area:
                    kept.append(tris[ti])
                else:
                    replaced = True
                continue
            directed = _ccw_directed_edge(tris[ti], a, b)
            if directed is None:
                kept.append(tris[ti])
                continue
            u, w, apex = directed
            ordered = use if (u, w) == (a, b) else list(reversed(use))
            chain = [u, *ordered, w]
            accepted: list[list[int]] = []
            for p, q in zip(chain, chain[1:]):
                if _same_side_conflict(xy, kept + children + accepted, p, q, apex, min_area):
                    continue
                accepted.append([p, q, apex])
            if not accepted:
                area = abs(float(_areas(xy, tris[ti : ti + 1])[0]))
                if area > min_area:
                    kept.append(tris[ti])
                    continue
            children.extend(accepted)
            replaced = True
        if not replaced:
            skipped.add(split_key)
            continue
        skipped.clear()
        n_split += 1
        tris = np.asarray(kept + children, dtype=np.int64) if kept or children else np.zeros((0, 3), dtype=np.int64)
    return np.asarray(tris, dtype=np.int64), n_split


def _count_covered_edges(xy, tris: np.ndarray, edge_tol: float) -> int:
    """How many triangle edges still hide a node.

    Edge parents are collected in one pass. Scanning every triangle again for
    every edge is quadratic and stalls a large mesh.
    """
    if len(tris) == 0:
        return 0
    tree = cKDTree(xy)
    parents: dict[tuple[int, int], list[tuple[int, int, int]]] = {}
    for tri in tris:
        verts = (int(tri[0]), int(tri[1]), int(tri[2]))
        for i in range(3):
            u, w = verts[i], verts[(i + 1) % 3]
            key = (u, w) if u < w else (w, u)
            parents.setdefault(key, []).append(verts)
    n = 0
    for (a, b), users in parents.items():
        found = _nodes_on_segment(xy, tree, a, b, {a, b}, edge_tol)
        if any(m not in verts for m in found for verts in users):
            n += 1
    return n


def repair_flat_planform(
    mesh: Mesh,
    *,
    edge_tol: float = EDGE_ON_TOL,
    min_area: float = FLAT_TRI_AREA,
    log=None,
) -> tuple[Mesh, list[str]]:
    """Split edges that hide a node, then drop triangles with no plan area.

    Node coordinates are unchanged. A node a fraction of a millimetre off an edge
    is treated as on that edge; a node far enough to make a real triangle is left
    where it is.
    """
    log = log or (lambda _msg: None)
    warnings: list[str] = []
    xy = np.asarray(mesh.xy, dtype=float)
    tris = np.array(mesh.triangles, dtype=np.int64, copy=True)
    if len(tris) == 0:
        return mesh, warnings
    log(f"  Checking {len(tris):,} triangles for nodes that lie on an edge and for flat gaps…")
    tris, n_split = _split_covered_edges(xy, tris, edge_tol, min_area)
    n_drop = 0
    if len(tris):
        tris = _orient_ccw(xy, tris)
        keep = np.abs(_areas(xy, tris)) > min_area
        n_drop = int(np.count_nonzero(~keep))
        tris = tris[keep]
    if n_split or n_drop:
        log(f"  Planform repair: split {n_split} edge(s), removed {n_drop} flat triangle(s)")
    left = _count_covered_edges(xy, tris, edge_tol) if len(tris) else 0
    if left:
        warnings.append(f"{left} mesh edge(s) still contain a node; check the mesh for a flat gap")
    if len(tris):
        n_flat = int(np.count_nonzero(np.abs(_areas(xy, tris)) <= min_area))
        if n_flat:
            warnings.append(f"{n_flat} triangle(s) still have plan area at or below {min_area:g} m²")
    out = Mesh(
        xy,
        np.asarray(mesh.fixed, dtype=bool),
        np.asarray(mesh.source, dtype=np.int8),
        triangles=np.ascontiguousarray(tris, dtype=np.int64),
        level=None if mesh.level is None else np.asarray(mesh.level, dtype=np.int8),
    )
    return out, warnings


def _delaunay_clipped(xy: np.ndarray, polygon, min_area: float) -> np.ndarray:
    tri = Delaunay(xy)
    tris = tri.simplices.astype(np.int64)
    cen = xy[tris].mean(axis=1)
    keep = shapely.contains_xy(polygon, cen[:, 0], cen[:, 1])
    tris = _orient_ccw(xy, tris[keep])
    return tris[_areas(xy, tris) > min_area]


def triangulate(
    mesh: Mesh,
    rings: list[list[int]],
    polygon,
    spacing: float,
    log=print,
    chains: list[Chain] | None = None,
    progress: Callable[[float], None] | None = None,
    progress_lo: float = 0.0,
    progress_hi: float = 0.0,
) -> tuple[Mesh, list[str]]:
    """Delaunay triangulation clipped to ``polygon``; missing boundary and stream edges are recovered by midpoints.

    Boundary (ring) midpoints are fixed; stream (chain) midpoints are free. ``rings`` are closed and ``chains`` open
    sequences of node indices; both are updated in place. When ``progress_hi > progress_lo``, ``progress`` advances
    across the recovery passes and the flat-triangle check.
    """
    warnings: list[str] = []
    chains = chains if chains is not None else []
    progress = progress or (lambda _pct: None)
    min_area = 1e-9 * spacing * spacing
    n_passes = EDGE_RECOVERY_PASSES + 1
    span = progress_hi > progress_lo

    def _at(frac: float) -> None:
        if span:
            progress(progress_lo + (progress_hi - progress_lo) * frac)

    for attempt in range(n_passes):
        _at(attempt / (n_passes + 1))
        log(
            f"  Constrained Delaunay pass {attempt + 1} of {n_passes}: "
            f"triangulating {mesh.n_nodes:,} nodes and clipping them to the boundary…"
        )
        # A node already on a constraint edge becomes part of that edge, so the
        # chord across it is not recovered and does not leave a zero-area gap.
        _splice_constraints(mesh.xy, rings, chains)
        tris = _delaunay_clipped(mesh.xy, polygon, min_area)
        edges = _edge_set(tris)
        missing: list[tuple[str, int, int]] = []
        # Do not bisect edges already at or below the local spacing. Collinear shore
        # samples otherwise densify without bound across smooth passes (sub-metre needles).
        min_bisect = max(float(spacing), 1.0e-6)
        for r, ring in enumerate(rings):
            for k in range(len(ring)):
                i, j = ring[k], ring[(k + 1) % len(ring)]
                if (min(i, j), max(i, j)) in edges:
                    continue
                if float(np.hypot(*(mesh.xy[i] - mesh.xy[j]))) <= min_bisect:
                    continue
                missing.append(("ring", r, k))
        for c, (ids, _) in enumerate(chains):
            for k in range(len(ids) - 1):
                i, j = ids[k], ids[k + 1]
                if (min(i, j), max(i, j)) in edges:
                    continue
                if float(np.hypot(*(mesh.xy[i] - mesh.xy[j]))) <= min_bisect:
                    continue
                missing.append(("chain", c, k))
        if not missing:
            break
        n_ring = sum(1 for m in missing if m[0] == "ring")
        n_chain = len(missing) - n_ring
        if attempt == EDGE_RECOVERY_PASSES:
            if n_ring:
                warnings.append(f"{n_ring} boundary edge(s) could not be recovered; check the mesh along the boundary")
            if n_chain:
                warnings.append(f"{n_chain} stream edge(s) could not be recovered; check the mesh along the streams")
            break
        log(f"  Recovering {n_ring} boundary and {n_chain} stream edge(s) by inserting midpoints")
        new_xy, new_fixed, new_level, inserts = [], [], [], {}
        n = mesh.n_nodes
        for kind, r, k in missing:
            ids = rings[r] if kind == "ring" else chains[r][0]
            i, j = ids[k], ids[(k + 1) % len(ids)]
            new_xy.append(0.5 * (mesh.xy[i] + mesh.xy[j]))
            new_fixed.append(kind == "ring")  # only model-boundary midpoints stay fixed
            new_level.append(0 if kind == "ring" else chains[r][1])
            inserts.setdefault((kind, r), []).append((k, n))
            n += 1
        mesh = Mesh(
            np.vstack([mesh.xy, new_xy]),
            np.concatenate([mesh.fixed, np.asarray(new_fixed, bool)]),
            np.concatenate([mesh.source, np.full(len(new_xy), SOURCES.index("inserted"), np.int8)]),
            level=np.concatenate([mesh.level, np.asarray(new_level, np.int8)]),
        )
        for (kind, r), items in inserts.items():
            ids = list(rings[r] if kind == "ring" else chains[r][0])
            for k, idx in sorted(items, reverse=True):
                ids.insert(k + 1, idx)
            if kind == "ring":
                rings[r] = ids
            else:
                chains[r] = (ids, chains[r][1])
    mesh.triangles = tris
    _at(n_passes / (n_passes + 1))
    mesh, repair_warnings = repair_flat_planform(mesh, log=log)
    warnings.extend(repair_warnings)
    _at(1.0)
    return _drop_unused(mesh, rings, chains), warnings


def _drop_unused(mesh: Mesh, rings: list[list[int]], chains: list[Chain] | None = None) -> Mesh:
    used = np.zeros(mesh.n_nodes, bool)
    used[mesh.triangles.ravel()] = True
    if used.all():
        return mesh
    new_id = np.cumsum(used) - 1
    for r, ring in enumerate(rings):
        rings[r] = [int(new_id[i]) for i in ring if used[i]]
    for c, (ids, level) in enumerate(chains or []):
        chains[c] = ([int(new_id[i]) for i in ids if used[i]], level)
    return Mesh(mesh.xy[used], mesh.fixed[used], mesh.source[used], new_id[mesh.triangles], mesh.level[used])


def smooth(
    mesh: Mesh,
    rings: list[list[int]],
    polygon,
    spacing: float,
    iterations: int,
    log=print,
    is_canceled: Callable[[], bool] = lambda: False,
    chains: list[Chain] | None = None,
    tolerance_m: float = 0.01,
    progress: Callable[[float], None] | None = None,
    progress_lo: float = 0.0,
    progress_hi: float = 0.0,
) -> tuple[Mesh, list[str], dict]:
    """Laplacian smoothing of free nodes (fixed nodes never move), re-triangulating after each pass.

    Stops when the largest free-node move is below ``tolerance_m`` or ``iterations`` passes have run.
    When ``progress_hi > progress_lo``, ``progress`` is advanced through that percent span each pass.
    """
    warnings: list[str] = []
    moved = 0.0
    passes = 0
    converged = False
    progress = progress or (lambda _pct: None)
    n_iter = max(1, iterations)
    span = progress_hi > progress_lo

    def _tick(done: int) -> None:
        if span:
            progress(progress_lo + (progress_hi - progress_lo) * done / n_iter)

    for it in range(n_iter):
        if is_canceled():
            raise InterruptedError("Run canceled")
        tris = mesh.triangles
        n = mesh.n_nodes
        e = np.vstack([tris[:, [0, 1]], tris[:, [1, 2]], tris[:, [2, 0]]])
        e = np.vstack([e, e[:, ::-1]])
        e = np.unique(e, axis=0)
        sums = np.zeros((n, 2))
        np.add.at(sums, e[:, 0], mesh.xy[e[:, 1]])
        counts = np.bincount(e[:, 0], minlength=n).astype(float)
        free = ~mesh.fixed & (counts > 0)
        target = mesh.xy.copy()
        target[free] = sums[free] / counts[free, None]
        inside = shapely.contains_xy(polygon, target[:, 0], target[:, 1])
        move = free & inside
        moved = float(np.hypot(*(target[move] - mesh.xy[move]).T).max()) if move.any() else 0.0
        xy = mesh.xy.copy()
        xy[move] = target[move]
        mesh = Mesh(xy, mesh.fixed, mesh.source, level=mesh.level)
        mesh, w = triangulate(mesh, rings, polygon, spacing, log, chains)
        warnings = w
        passes = it + 1
        log(f"  Smoothing pass {passes}/{iterations}: largest move {moved:,.4f} m (tol {tolerance_m:g} m)")
        _tick(passes)
        if moved < tolerance_m:
            converged = True
            log(f"  Smoothing converged after {passes} pass(es) (largest move {moved:,.4f} m < {tolerance_m:g} m)")
            break
    else:
        log(
            f"  Smoothing stopped at max {passes} pass(es) "
            f"(largest move {moved:,.4f} m, tol {tolerance_m:g} m)"
        )
    if span:
        progress(progress_hi)
    info = {
        "passes": passes,
        "max_iterations": int(iterations),
        "tolerance_m": float(tolerance_m),
        "last_move_m": float(moved),
        "converged": converged,
    }
    return mesh, warnings, info


# A new triangle thinner than this (twice the signed area, m²) is rejected.
_VALENCE_MIN_CROSS = 1.0e-8
_VALENCE_CLEARANCE = 0.20  # new node vs shortest edge of the peeled fan


def _excess(count: int) -> int:
    return count - 6 if count > 6 else 0


def _ek(a: int, b: int) -> tuple[int, int]:
    return (a, b) if a < b else (b, a)


def _cross(a, b, c) -> float:
    return float((b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]))


def _cross_len(a, b) -> float:
    return float(np.hypot(b[0] - a[0], b[1] - a[1]))


def _constraint_edges(rings: list[list[int]] | None, chains: list[Chain] | None) -> set[tuple[int, int]]:
    """Boundary ring edges and stream-chain edges. Valence edits must not delete these."""
    locked: set[tuple[int, int]] = set()
    for ring in rings or []:
        if len(ring) < 2:
            continue
        seq = [int(i) for i in ring]
        for a, b in zip(seq, seq[1:] + seq[:1]):
            if a != b:
                locked.add(_ek(a, b))
    for ids, _level in chains or []:
        seq = [int(i) for i in ids]
        for a, b in zip(seq, seq[1:]):
            if a != b:
                locked.add(_ek(a, b))
    return locked


def boundary_edges(triangles) -> set[tuple[int, int]]:
    """Edges that belong to exactly one triangle (the mesh outer boundary and holes)."""
    counts: dict[tuple[int, int], int] = {}
    for a, b, c in triangles:
        for u, v in ((int(a), int(b)), (int(b), int(c)), (int(c), int(a))):
            if u == v:
                continue
            key = _ek(u, v)
            counts[key] = counts.get(key, 0) + 1
    return {key for key, n in counts.items() if n == 1}


def edges_along_polylines(xy, triangles, polylines, tol: float = 1.0) -> set[tuple[int, int]]:
    """Mesh edges whose ends and midpoint all lie within ``tol`` of a polyline.

    A chord that cuts across a bend has a midpoint off the line, so it stays unlocked.
    """
    lines = []
    for coords in polylines or []:
        arr = np.asarray(coords, dtype=float)
        if arr.ndim != 2 or len(arr) < 2:
            continue
        lines.append(LineString(np.asarray(arr[:, :2], dtype=float)))
    if not lines or len(triangles) == 0:
        return set()
    geom = shapely.unary_union(lines) if len(lines) > 1 else lines[0]
    if geom is None or geom.is_empty:
        return set()
    edges: list[tuple[int, int]] = []
    seen: set[tuple[int, int]] = set()
    for a, b, c in triangles:
        for u, v in ((int(a), int(b)), (int(b), int(c)), (int(c), int(a))):
            if u == v:
                continue
            key = _ek(u, v)
            if key not in seen:
                seen.add(key)
                edges.append(key)
    if not edges:
        return set()
    idx = np.asarray(edges, dtype=np.int64)
    pts = np.asarray(xy, dtype=float)
    end_a = pts[idx[:, 0]]
    end_b = pts[idx[:, 1]]
    mid = 0.5 * (end_a + end_b)
    near = (
        shapely.dwithin(geom, shapely.points(end_a), tol)
        & shapely.dwithin(geom, shapely.points(end_b), tol)
        & shapely.dwithin(geom, shapely.points(mid), tol)
    )
    return {edges[i] for i in np.flatnonzero(np.asarray(near, dtype=bool))}


def relieve_high_valence(
    mesh: Mesh,
    locked_edges: set[tuple[int, int]] | None = None,
    log: Callable[[str], None] = print,
) -> tuple[Mesh, dict]:
    """Insert a free node into fans of more than six triangles when that lowers the excess.

    Excess is ``sum(max(0, triangles_at_node - 6))``. The new node is ``source="inserted"`` and
    ``fixed=False``. Locked edges (boundary, shore, stream) are not deleted. Connectivity is rewritten
    in place; this does not rebuild a Delaunay triangulation.
    """
    log = log or (lambda _msg: None)
    locked = set(locked_edges or ())
    xy = np.array(mesh.xy, dtype=float, copy=True)
    if mesh.n_nodes == 0 or len(mesh.triangles) == 0:
        info = {"inserted": 0, "flips": 0, "over_connected": 0, "max_triangles": 0, "excess": 0}
        log("  Valence relief: inserted 0 free node(s); 0 node(s) still shared by more than 6 triangles (max 0)")
        return mesh, info

    tris: list[list[int]] = []
    alive: list[bool] = []
    deg: list[int] = [0] * mesh.n_nodes
    node_tris: list[set[int]] = [set() for _ in range(mesh.n_nodes)]
    edge_tris: dict[tuple[int, int], list[int]] = {}
    for a, b, c in np.asarray(mesh.triangles, dtype=np.int64):
        a, b, c = int(a), int(b), int(c)
        ti = len(tris)
        tris.append([a, b, c])
        alive.append(True)
        for n in (a, b, c):
            node_tris[n].add(ti)
            deg[n] += 1
        for e in (_ek(a, b), _ek(b, c), _ek(c, a)):
            edge_tris.setdefault(e, []).append(ti)
    high: set[int] = {i for i, d in enumerate(deg) if d > 6}
    fixed = [bool(v) for v in np.asarray(mesh.fixed, dtype=bool)]
    source = [int(v) for v in np.asarray(mesh.source, dtype=np.int8)]
    level_in = np.zeros(mesh.n_nodes, np.int8) if mesh.level is None else np.asarray(mesh.level, dtype=np.int8)
    level = [int(v) for v in level_in]
    inserted_src = SOURCES.index("inserted")

    def set_deg(n: int, new: int) -> None:
        deg[n] = new
        if new > 6:
            high.add(n)
        else:
            high.discard(n)

    def unlink(ti: int) -> None:
        a, b, c = tris[ti]
        alive[ti] = False
        for n in (a, b, c):
            node_tris[n].discard(ti)
            set_deg(n, deg[n] - 1)
        for e in (_ek(a, b), _ek(b, c), _ek(c, a)):
            lst = edge_tris.get(e)
            if not lst:
                continue
            try:
                lst.remove(ti)
            except ValueError:
                pass
            if not lst:
                edge_tris.pop(e, None)

    def link_at(ti: int, a: int, b: int, c: int) -> None:
        if _cross(xy[a], xy[b], xy[c]) < 0.0:
            b, c = c, b
        tris[ti] = [a, b, c]
        alive[ti] = True
        for n in (a, b, c):
            node_tris[n].add(ti)
            set_deg(n, deg[n] + 1)
        for e in (_ek(a, b), _ek(b, c), _ek(c, a)):
            edge_tris.setdefault(e, []).append(ti)

    def new_slot() -> int:
        ti = len(tris)
        tris.append([0, 0, 0])
        alive.append(False)
        return ti

    def add_node(p) -> int:
        nonlocal xy
        xy = np.vstack([xy, np.asarray(p, dtype=float)])
        deg.append(0)
        node_tris.append(set())
        fixed.append(False)
        source.append(inserted_src)
        level.append(0)
        return len(deg) - 1

    def ordered_link(v: int):
        succ: dict[int, int] = {}
        ntri = 0
        for ti in node_tris[v]:
            a, b, c = tris[ti]
            if v == a:
                frm, to = b, c
            elif v == b:
                frm, to = c, a
            elif v == c:
                frm, to = a, b
            else:
                continue
            succ[frm] = to
            ntri += 1
        if ntri == 0 or len(succ) != ntri:
            return None
        values = set(succ.values())
        starts = [n for n in succ if n not in values]
        if not starts:
            start = next(iter(succ))
            ring: list[int] = []
            x: int | None = start
            for _ in range(ntri):
                if x is None:
                    return None
                ring.append(x)
                x = succ.get(x)
            if x != start or len(ring) != ntri:
                return None
            return ring, True
        if len(starts) != 1:
            return None
        ring = []
        x = starts[0]
        seen: set[int] = set()
        while x is not None and x not in seen:
            seen.add(x)
            ring.append(x)
            x = succ.get(x)
        if len(ring) != ntri + 1:
            return None
        return ring, False

    def find_tri(v: int, a: int, b: int) -> int | None:
        for ti in node_tris[v]:
            verts = tris[ti]
            if a in verts and b in verts:
                return ti
        return None

    def try_split(v: int) -> bool:
        d = deg[v]
        if d <= 6:
            return False
        link = ordered_link(v)
        if link is None:
            return False
        ring, interior = link
        if interior:
            if len(ring) != d:
                return False
        elif len(ring) != d + 1:
            return False
        k = 3 if d == 7 else 4
        if (interior and len(ring) < k + 1) or (not interior and len(ring) < k + 1):
            return False
        nslots = d if interior else len(ring) - k
        pv = xy[v]
        best = None
        for s in range(nslots):
            if interior:
                arc = [ring[(s + i) % d] for i in range(k + 1)]
            else:
                arc = ring[s : s + k + 1]
            if len(set(arc)) != k + 1 or v in arc:
                continue
            if any(_ek(v, arc[i]) in locked for i in range(1, k)):
                continue
            h0, h1 = arc[0], arc[-1]
            new_deg = k + 2
            v_new = d - k + 2
            before = _excess(d) + _excess(deg[h0]) + _excess(deg[h1])
            after = _excess(v_new) + _excess(deg[h0] + 1) + _excess(deg[h1] + 1) + _excess(new_deg)
            if after >= before:
                continue
            tri_ids = []
            missing = False
            for i in range(k):
                ti = find_tri(v, arc[i], arc[i + 1])
                if ti is None:
                    missing = True
                    break
                tri_ids.append(ti)
            if missing or len(set(tri_ids)) != k:
                continue
            centre = xy[arc].mean(axis=0)
            p = 0.5 * pv + 0.5 * centre
            lengths = [_cross_len(pv, xy[arc[0]])]
            for i in range(k):
                lengths.append(_cross_len(xy[arc[i]], xy[arc[i + 1]]))
                lengths.append(_cross_len(pv, xy[arc[i + 1]]))
            short = min(lengths)
            if short <= _VALENCE_MIN_CROSS:
                continue
            if float(np.min(np.hypot(xy[:, 0] - p[0], xy[:, 1] - p[1]))) < _VALENCE_CLEARANCE * short:
                continue
            if any(_cross(p, xy[arc[i]], xy[arc[i + 1]]) <= _VALENCE_MIN_CROSS for i in range(k)):
                continue
            if _cross(pv, xy[arc[0]], p) <= _VALENCE_MIN_CROSS or _cross(pv, p, xy[arc[-1]]) <= _VALENCE_MIN_CROSS:
                continue
            area = 0.0
            for i in range(k):
                area += abs(_cross(pv, xy[arc[i]], xy[arc[i + 1]]))
            if best is None or area > best[0]:
                best = (area, arc, p, tri_ids)
        if best is None:
            return False
        _area, arc, p, tri_ids = best
        pid = add_node(p)
        for i, ti in enumerate(tri_ids):
            unlink(ti)
            link_at(ti, pid, arc[i], arc[i + 1])
        link_at(new_slot(), v, arc[0], pid)
        link_at(new_slot(), v, pid, arc[-1])
        return True

    def try_flip() -> bool:
        best = None
        seen: set[tuple[int, int]] = set()
        for v in list(high):
            for ti in list(node_tris[v]):
                a0, b0, c0 = tris[ti]
                for u, w in ((a0, b0), (b0, c0), (c0, a0)):
                    key = _ek(u, w)
                    if key in seen or key in locked:
                        continue
                    seen.add(key)
                    tlist = edge_tris.get(key)
                    if not tlist or len(tlist) != 2:
                        continue
                    t0, t1 = tlist
                    opp = next(x for x in tris[t0] if x != key[0] and x != key[1])
                    opp2 = next(x for x in tris[t1] if x != key[0] and x != key[1])
                    if opp == opp2:
                        continue
                    a, b = key
                    before = _excess(deg[a]) + _excess(deg[b]) + _excess(deg[opp]) + _excess(deg[opp2])
                    after = (
                        _excess(deg[a] - 1)
                        + _excess(deg[b] - 1)
                        + _excess(deg[opp] + 1)
                        + _excess(deg[opp2] + 1)
                    )
                    if after >= before:
                        continue
                    side_a = _cross(xy[a], xy[b], xy[opp])
                    side_b = _cross(xy[a], xy[b], xy[opp2])
                    if side_a * side_b >= 0.0:
                        continue
                    left = _cross(xy[opp], xy[opp2], xy[a])
                    right = _cross(xy[opp], xy[opp2], xy[b])
                    if left * right >= 0.0:
                        continue
                    tri_a = [opp, opp2, a] if left > 0.0 else [opp, a, opp2]
                    tri_b = [opp, opp2, b] if right > 0.0 else [opp, b, opp2]
                    if (
                        _cross(xy[tri_a[0]], xy[tri_a[1]], xy[tri_a[2]]) <= _VALENCE_MIN_CROSS
                        or _cross(xy[tri_b[0]], xy[tri_b[1]], xy[tri_b[2]]) <= _VALENCE_MIN_CROSS
                    ):
                        continue
                    gain = before - after
                    if best is None or gain > best[0]:
                        best = (gain, t0, t1, tri_a, tri_b)
        if best is None:
            return False
        _gain, t0, t1, tri_a, tri_b = best
        unlink(t0)
        unlink(t1)
        link_at(t0, tri_a[0], tri_a[1], tri_a[2])
        link_at(t1, tri_b[0], tri_b[1], tri_b[2])
        return True

    initial_excess = sum(_excess(d) for d in deg)
    cap = max(1, initial_excess)
    heap: list[tuple[int, int]] = []
    blocked: set[int] = set()
    for u in high:
        heapq.heappush(heap, (-deg[u], u))
    splits = 0
    flips = 0
    ops = 0
    capped = False
    while ops < cap:
        did_split = False
        while heap:
            neg, v = heapq.heappop(heap)
            if v in blocked or v >= len(deg) or deg[v] != -neg or deg[v] <= 6:
                continue
            if try_split(v):
                did_split = True
                splits += 1
                ops += 1
                blocked.clear()
                heap.clear()
                for u in list(high):
                    heapq.heappush(heap, (-deg[u], u))
                break
            blocked.add(v)
        if did_split:
            continue
        if ops >= cap or not try_flip():
            if ops >= cap and high:
                capped = True
            break
        flips += 1
        ops += 1
        blocked.clear()
        heap.clear()
        for u in list(high):
            heapq.heappush(heap, (-deg[u], u))
    if capped:
        log("  Valence relief stopped early; some nodes are still shared by more than 6 triangles")

    out_tris = [t for t, on in zip(tris, alive) if on]
    n = len(xy)
    fixed_a = np.asarray(fixed, dtype=bool)
    source_a = np.asarray(source, dtype=np.int8)
    level_a = np.asarray(level, dtype=np.int8)
    # New nodes are appended as free inserts. Guard the length in case a caller passed a short flag array.
    if len(fixed_a) < n:
        fixed_a = np.concatenate([fixed_a, np.zeros(n - len(fixed_a), dtype=bool)])
    out = Mesh(
        np.ascontiguousarray(xy, dtype=np.float64),
        fixed_a,
        source_a,
        triangles=np.ascontiguousarray(out_tris, dtype=np.int64) if out_tris else np.zeros((0, 3), dtype=np.int64),
        level=level_a,
    )
    counts = np.bincount(out.triangles.ravel(), minlength=n) if len(out.triangles) else np.zeros(n, dtype=int)
    over = int(np.count_nonzero(counts > 6))
    max_tri = int(counts.max()) if n else 0
    info = {
        "inserted": int(splits),
        "flips": int(flips),
        "over_connected": over,
        "max_triangles": max_tri,
        "excess": int(sum(_excess(int(c)) for c in counts)),
    }
    log(
        f"  Valence relief: inserted {splits:,} free node(s); "
        f"{over:,} node(s) still shared by more than 6 triangles (max {max_tri})"
    )
    return out, info


def relax_free_nodes(
    mesh: Mesh,
    polygon,
    iterations: int,
    tolerance_m: float = 0.01,
    log: Callable[[str], None] = print,
    is_canceled: Callable[[], bool] = lambda: False,
) -> tuple[Mesh, dict]:
    """Laplacian move of free nodes on the current triangles.

    A move that flips a triangle or leaves ``polygon`` is rejected. The triangulation is not rebuilt,
    so a node inserted by :func:`relieve_high_valence` stays free and can move.
    """
    log = log or (lambda _msg: None)
    n_iter = max(0, int(iterations))
    xy = np.array(mesh.xy, dtype=float, copy=True)
    tris = np.asarray(mesh.triangles, dtype=np.int64)
    fixed = np.asarray(mesh.fixed, dtype=bool)
    info = {
        "passes": 0,
        "max_iterations": n_iter,
        "tolerance_m": float(tolerance_m),
        "last_move_m": 0.0,
        "converged": n_iter == 0,
    }
    if n_iter == 0 or mesh.n_nodes == 0 or len(tris) == 0 or not np.any(~fixed):
        return mesh, info
    n = len(xy)
    nbrs: list[set[int]] = [set() for _ in range(n)]
    inc: list[list[int]] = [[] for _ in range(n)]
    for ti, (a, b, c) in enumerate(tris):
        a, b, c = int(a), int(b), int(c)
        inc[a].append(ti)
        inc[b].append(ti)
        inc[c].append(ti)
        nbrs[a].update((b, c))
        nbrs[b].update((a, c))
        nbrs[c].update((a, b))
    nbr_ix = [np.asarray(sorted(s), dtype=np.int64) for s in nbrs]
    free = np.flatnonzero(~fixed)
    moved = 0.0
    passes = 0
    converged = False
    for it in range(n_iter):
        if is_canceled():
            raise InterruptedError("Run canceled")
        moved = 0.0
        for i in free:
            nb = nbr_ix[int(i)]
            if len(nb) == 0:
                continue
            target = xy[nb].mean(axis=0)
            if polygon is not None and not bool(shapely.contains_xy(polygon, float(target[0]), float(target[1]))):
                continue
            old = xy[i].copy()
            dist = float(np.hypot(target[0] - old[0], target[1] - old[1]))
            if dist <= 0.0:
                continue
            xy[i] = target
            bad = False
            for ti in inc[int(i)]:
                a, b, c = tris[ti]
                if _cross(xy[a], xy[b], xy[c]) <= _VALENCE_MIN_CROSS:
                    bad = True
                    break
            if bad:
                xy[i] = old
                continue
            if dist > moved:
                moved = dist
        passes = it + 1
        log(
            f"  Valence relaxation pass {passes}/{n_iter}: "
            f"largest move {moved:,.4f} m (tol {tolerance_m:g} m)"
        )
        if moved < float(tolerance_m):
            converged = True
            log(
                f"  Valence relaxation converged after {passes} pass(es) "
                f"(largest move {moved:,.4f} m < {tolerance_m:g} m)"
            )
            break
    else:
        log(
            f"  Valence relaxation stopped at max {passes} pass(es) "
            f"(largest move {moved:,.4f} m, tol {tolerance_m:g} m)"
        )
    info.update({"passes": passes, "last_move_m": float(moved), "converged": converged})
    out = Mesh(
        np.ascontiguousarray(xy, dtype=np.float64),
        fixed,
        np.asarray(mesh.source, dtype=np.int8),
        triangles=np.ascontiguousarray(tris, dtype=np.int64),
        level=None if mesh.level is None else np.asarray(mesh.level, dtype=np.int8),
    )
    return out, info


def quality(mesh: Mesh) -> dict:
    xy, tris = mesh.xy, mesh.triangles
    if not len(tris):
        return {"nodes": mesh.n_nodes, "elements": 0}
    a, b, c = xy[tris[:, 0]], xy[tris[:, 1]], xy[tris[:, 2]]
    la, lb, lc = np.hypot(*(b - c).T), np.hypot(*(c - a).T), np.hypot(*(a - b).T)

    def angle(opp, s1, s2):
        return np.degrees(np.arccos(np.clip((s1**2 + s2**2 - opp**2) / (2 * s1 * s2), -1.0, 1.0)))

    angles = np.column_stack([angle(la, lb, lc), angle(lb, lc, la), angle(lc, la, lb)])
    min_ang = angles.min(axis=1)
    area = _areas(xy, tris)
    edges = np.concatenate([la, lb, lc])
    return {
        "nodes": int(mesh.n_nodes),
        "elements": int(len(tris)),
        "fixed_nodes": int(mesh.fixed.sum()),
        "free_nodes": int((~mesh.fixed).sum()),
        "nodes_by_source": {s: int((mesh.source == i).sum()) for i, s in enumerate(SOURCES)},
        "min_angle_deg": float(min_ang.min()),
        "mean_min_angle_deg": float(min_ang.mean()),
        "max_angle_deg": float(angles.max()),
        "elements_min_angle_below_20_percent": float(100.0 * (min_ang < 20.0).mean()),
        "area_m2": {"min": float(area.min()), "max": float(area.max()), "mean": float(area.mean()), "total": float(area.sum())},
        "edge_length_m": {"min": float(edges.min()), "max": float(edges.max()), "mean": float(edges.mean())},
    }


def element_min_angles(mesh: Mesh) -> np.ndarray:
    xy, tris = mesh.xy, mesh.triangles
    a, b, c = xy[tris[:, 0]], xy[tris[:, 1]], xy[tris[:, 2]]
    la, lb, lc = np.hypot(*(b - c).T), np.hypot(*(c - a).T), np.hypot(*(a - b).T)
    cosines = [
        (lb**2 + lc**2 - la**2) / (2 * lb * lc),
        (lc**2 + la**2 - lb**2) / (2 * lc * la),
        (la**2 + lb**2 - lc**2) / (2 * la * lb),
    ]
    return np.degrees(np.arccos(np.clip(np.max(cosines, axis=0), -1.0, 1.0)))


# ---------------------------------------------------------------- writers


def _fortran_record(handle, data: bytes) -> None:
    marker = struct.pack("<i", len(data))
    handle.write(marker + data + marker)


def write_gridbuilder(mesh: Mesh, prefix: Path, title: str = "") -> list[Path]:
    """Grid Builder ``.grd/.xyc/.in3/.ean`` (Fortran unformatted sequential, 4-byte record markers, 1-based ids)."""
    prefix.parent.mkdir(parents=True, exist_ok=True)
    grd, xyc, in3, ean = (prefix.with_name(prefix.name + ext) for ext in (".grd", ".xyc", ".in3", ".ean"))
    grd.write_text(
        f"{title or prefix.name}\n"
        f"{mesh.n_nodes} nodes, {len(mesh.triangles)} triangles (MUT Model Builder Delaunay mesh)\n",
        encoding="utf-8",
    )
    with open(xyc, "wb") as f:
        _fortran_record(f, struct.pack("<i", mesh.n_nodes))
        _fortran_record(f, np.ascontiguousarray(mesh.xy, dtype="<f8").tobytes())
    with open(in3, "wb") as f:
        _fortran_record(f, struct.pack("<i", len(mesh.triangles)))
        _fortran_record(f, np.ascontiguousarray(mesh.triangles + 1, dtype="<i4").tobytes())
    with open(ean, "wb") as f:
        _fortran_record(f, np.ones(len(mesh.triangles), dtype="<i4").tobytes())
    return [grd, xyc, in3, ean]


def read_gridbuilder(prefix: Path) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    """(xy, 1-based triangles, zones) read back from Grid Builder files."""

    def records(path: Path) -> list[bytes]:
        data, out, pos = path.read_bytes(), [], 0
        while pos < len(data):
            (n,) = struct.unpack_from("<i", data, pos)
            out.append(data[pos + 4 : pos + 4 + n])
            if struct.unpack_from("<i", data, pos + 4 + n)[0] != n:
                raise ValueError(f"Bad record marker in {path}")
            pos += 8 + n
        return out

    def ext(e: str) -> Path:
        return prefix.with_name(prefix.name + e)

    xr = records(ext(".xyc"))
    n = struct.unpack("<i", xr[0])[0]
    xy = np.frombuffer(xr[1], dtype="<f8").reshape(n, 2)
    tr = records(ext(".in3"))
    ne = struct.unpack("<i", tr[0])[0]
    tris = np.frombuffer(tr[1], dtype="<i4").reshape(ne, 3)
    zones = np.frombuffer(records(ext(".ean"))[0], dtype="<i4")
    return xy, tris, zones


def write_gpkg(mesh: Mesh, path: Path, epsg: int) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    if path.exists():
        path.unlink()
    driver = ogr.GetDriverByName("GPKG")
    ds = driver.CreateDataSource(str(path))
    srs = osr.SpatialReference()
    srs.ImportFromEPSG(epsg)

    nodes = ds.CreateLayer("nodes", srs, ogr.wkbPoint)
    fields = (("id", ogr.OFTInteger), ("fixed", ogr.OFTInteger), ("source", ogr.OFTString), ("stream_level", ogr.OFTInteger))
    for name, kind in fields:
        nodes.CreateField(ogr.FieldDefn(name, kind))
    defn = nodes.GetLayerDefn()
    nodes.StartTransaction()
    for i, ((x, y), fx, src, lev) in enumerate(zip(mesh.xy, mesh.fixed, mesh.source, mesh.level), start=1):
        feat = ogr.Feature(defn)
        feat.SetField("id", i)
        feat.SetField("fixed", int(fx))
        feat.SetField("source", SOURCES[int(src)])
        feat.SetField("stream_level", int(lev))
        pt = ogr.Geometry(ogr.wkbPoint)
        pt.AddPoint_2D(float(x), float(y))
        feat.SetGeometry(pt)
        nodes.CreateFeature(feat)
    nodes.CommitTransaction()

    elements = ds.CreateLayer("elements", srs, ogr.wkbPolygon)
    for name, kind in (("id", ogr.OFTInteger), ("n1", ogr.OFTInteger), ("n2", ogr.OFTInteger), ("n3", ogr.OFTInteger)):
        elements.CreateField(ogr.FieldDefn(name, kind))
    elements.CreateField(ogr.FieldDefn("area", ogr.OFTReal))
    elements.CreateField(ogr.FieldDefn("min_angle", ogr.OFTReal))
    defn = elements.GetLayerDefn()
    areas = _areas(mesh.xy, mesh.triangles)
    angles = element_min_angles(mesh)
    elements.StartTransaction()
    for e, tri in enumerate(mesh.triangles):
        feat = ogr.Feature(defn)
        feat.SetField("id", e + 1)
        for k in range(3):
            feat.SetField(f"n{k + 1}", int(tri[k]) + 1)
        feat.SetField("area", float(areas[e]))
        feat.SetField("min_angle", float(angles[e]))
        ring = ogr.Geometry(ogr.wkbLinearRing)
        for k in (0, 1, 2, 0):
            ring.AddPoint_2D(float(mesh.xy[tri[k], 0]), float(mesh.xy[tri[k], 1]))
        poly = ogr.Geometry(ogr.wkbPolygon)
        poly.AddGeometry(ring)
        feat.SetGeometry(poly)
        elements.CreateFeature(feat)
    elements.CommitTransaction()
    ds = None
    return path


def write_csvs(mesh: Mesh, xy_path: Path, idnode_path: Path) -> tuple[Path, Path]:
    with open(xy_path, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["id", "xcoord", "ycoord", "fixed", "source", "stream_level"])
        for i, ((x, y), fx, src, lev) in enumerate(zip(mesh.xy, mesh.fixed, mesh.source, mesh.level), start=1):
            w.writerow([i, f"{x:.4f}", f"{y:.4f}", int(fx), SOURCES[int(src)], int(lev)])
    with open(idnode_path, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["POINTA", "POINTB", "POINTC"])
        w.writerows((mesh.triangles + 1).tolist())
    return xy_path, idnode_path


def write_nchos(path: Path, header: str, mask: np.ndarray) -> Path:
    """Node selection for MUT ``choose gb nodes``: an 80-character header record, then one logical per node."""
    with open(path, "wb") as f:
        _fortran_record(f, header[:NCHOS_HEADER].ljust(NCHOS_HEADER).encode("ascii", "replace"))
        _fortran_record(f, np.where(mask, -1, 0).astype("<i4").tobytes())
    return path


def nodes_on_mesh_boundary(mesh: Mesh) -> np.ndarray:
    """True for nodes on the mesh outer boundary (``source==boundary`` or incident to a boundary edge)."""
    n = mesh.n_nodes
    mask = np.zeros(n, dtype=bool)
    if n == 0:
        return mask
    mask |= mesh.source == SOURCES.index("boundary")
    tris = mesh.triangles
    if tris is None or len(tris) == 0:
        return mask
    counts: dict[tuple[int, int], int] = {}
    for a, b, c in tris:
        for u, v in ((int(a), int(b)), (int(b), int(c)), (int(c), int(a))):
            e = (u, v) if u < v else (v, u)
            counts[e] = counts.get(e, 0) + 1
    for (u, v), cnt in counts.items():
        if cnt == 1:
            mask[u] = True
            mask[v] = True
    return mask


def outlet_node_mask(
    mesh: Mesh,
    chains: list[Chain] | None = None,
    outlet_indices: list[int] | None = None,
) -> np.ndarray:
    """Downstream ends of level-1 streams that lie on the mesh outer boundary (critical-depth SWBC).

    Prefer explicit ``outlet_indices`` (mapped streams: last boundary node on each level-1 chain) or the
    last node of each level-1 ``chains`` entry (embedded remesh; downstream last) when that node is on
    the boundary. Does **not** flag every level-1 node that happens to lie on the domain edge (a river
    hugging the boundary would otherwise become a string of critical-depth cells).

    When neither ``outlet_indices`` nor ``chains`` is supplied, returns an empty mask — callers that
    only have mesh CSVs must recompute outlets from stream paths (see ``mut_build._ensure_outlet_nchos``).
    """
    n = mesh.n_nodes
    mask = np.zeros(n, dtype=bool)
    if n == 0 or mesh.level is None:
        return mask
    on_bnd = nodes_on_mesh_boundary(mesh)
    if outlet_indices is not None:
        for i in outlet_indices:
            if 0 <= int(i) < n and on_bnd[int(i)] and int(mesh.level[int(i)]) == 1:
                mask[int(i)] = True
        return mask
    if chains is not None:
        for ids, level in chains:
            if int(level) != 1 or not ids:
                continue
            i = int(ids[-1])
            if 0 <= i < n and on_bnd[i] and int(mesh.level[i]) == 1:
                mask[i] = True
        return mask
    return mask


def nchos_files(
    mesh: Mesh,
    prefix: Path,
    chains: list[Chain] | None = None,
    outlet_indices: list[int] | None = None,
) -> dict[str, Path]:
    """``.nchos.Stream level k``, ``.nchos.Streams``, and ``.nchos.Outlet`` (downstream level-1 ends on boundary)."""
    for old in prefix.parent.glob(prefix.name + ".nchos.*"):
        old.unlink()
    out: dict[str, Path] = {}
    levels = sorted(int(v) for v in np.unique(mesh.level) if v > 0)
    if not levels:
        return out
    for k in levels:
        name = f"Stream level {k}"
        out[f"nchos_level{k}"] = write_nchos(prefix.with_name(f"{prefix.name}.nchos.{name}"), name, mesh.level == k)
    out["nchos_streams"] = write_nchos(prefix.with_name(f"{prefix.name}.nchos.Streams"), "Streams", mesh.level > 0)
    outlet = outlet_node_mask(mesh, chains=chains, outlet_indices=outlet_indices)
    if outlet.any():
        out["nchos_outlet"] = write_nchos(prefix.with_name(f"{prefix.name}.nchos.Outlet"), "Outlet", outlet)
    return out


def mut_snippet(
    project: Project,
    spec: MeshSpec,
    stream_levels: list[int] | None = None,
    *,
    has_outlet: bool = False,
) -> str:
    """MUT instructions for a model folder two levels below the project folder (e.g. ``3_models/<model>``)."""
    rel = f"..\\..\\2_mesh\\{spec.slug}\\{spec.slug}"
    text = (
        f"! Delaunay mesh '{spec.name}' from MUT Model Builder; the path assumes the model folder is\n"
        f"! two levels below {project.output_path} (edit it otherwise; MUT reads at most {GB_PATH_MAX} characters).\n"
        "nodal control volumes\n"
        "2d mesh from gb\n"
        f"{rel}\n"
    )
    if stream_levels:
        text += (
            "\n! Stream nodes: one flag per mesh node, so use them in the 'tmplt' or 'swf' active domain (not in a\n"
            "! layered GWF domain). With nodal control volumes 'choose cells from gb nodes' picks the SWF cells:\n"
            "!   active domain\n!   swf\n!   clear chosen cells\n"
        )
        for k in stream_levels:
            text += f"!   choose cells from gb nodes\n!   {rel}.nchos.Stream level {k}\n"
        text += f"!   choose cells from gb nodes\n!   {rel}.nchos.Streams\n"
        if has_outlet:
            text += (
                f"! Critical-depth outlet (downstream level-1 ends on the mesh boundary only):\n"
                f"!   choose cells from gb nodes\n!   {rel}.nchos.Outlet\n"
            )
    return text


def write_outputs(
    project: Project,
    spec: MeshSpec,
    result: MeshResult,
    network=None,
    chains: list[Chain] | None = None,
    outlet_indices: list[int] | None = None,
) -> dict[str, Path]:
    out = mesh_outputs(project, spec)
    mesh = result.mesh
    out["folder"].mkdir(parents=True, exist_ok=True)
    files = write_gridbuilder(mesh, out["gb_prefix"], spec.name)
    outputs = {"gb_" + p.suffix[1:]: p for p in files}
    outputs["gpkg"] = write_gpkg(mesh, out["gpkg"], project.epsg)
    if network is not None:
        from .streams import write_streams

        write_streams(network, out["gpkg"], project.epsg)
    outputs.update(nchos_files(mesh, out["gb_prefix"], chains=chains, outlet_indices=outlet_indices))
    outputs["xy_csv"], outputs["idnode_csv"] = write_csvs(mesh, out["xy_csv"], out["idnode_csv"])
    levels = sorted(int(v) for v in np.unique(mesh.level) if v > 0)
    has_outlet = "nchos_outlet" in outputs
    out["snippet"].write_text(mut_snippet(project, spec, levels, has_outlet=has_outlet), encoding="utf-8")
    outputs["snippet"] = out["snippet"]
    summary = {
        "mesh": asdict(spec),
        "crs": f"EPSG:{project.epsg}",
        "interior_spacing_m": result.interior_spacing_m,
        "outputs": {k: str(v) for k, v in outputs.items()},
        "stats": result.stats,
        "warnings": result.warnings,
    }
    if network is not None:
        summary["streams"] = network.summary()
    n_outlet = int(outlet_node_mask(mesh, chains=chains).sum()) if levels else 0
    if n_outlet and isinstance(result.stats.get("streams"), dict):
        result.stats["streams"]["outlet_nodes"] = n_outlet
    out["summary"].write_text(json.dumps(summary, indent=2), encoding="utf-8")
    outputs["summary"] = out["summary"]
    return outputs


# ---------------------------------------------------------------- driver


def _shortest_side(xy: np.ndarray, rings) -> float:
    sides = [np.hypot(*(xy[np.roll(r, -1)] - xy[r]).T).min() for r in rings if len(r) > 1]
    return float(min(sides)) if sides else 0.0


def preview(project: Project, spec: MeshSpec) -> dict:
    """Area, interior spacing estimate and boundary point count, without building the mesh."""
    polygon = model_polygon(project)
    bxy, rings, mesh_poly = boundary_points(polygon, spec.boundary_spacing_m, spec.boundary_tolerance_m)
    h = effective_target_spacing(spec, mesh_poly.area)
    n_interior = estimated_count(mesh_poly.area, h)
    return {
        "area_km2": mesh_poly.area / 1e6,
        "boundary_points": int(len(bxy)),
        "shortest_boundary_side_m": _shortest_side(bxy, rings),
        "interior_spacing_m": h,
        "interior_points": n_interior,
        "total_points": int(len(bxy) + n_interior),
    }


def streams_preview_path(project: Project, spec: MeshSpec) -> Path:
    return project.mesh_root / "_streams" / f"{spec.slug}_preview.gpkg"


def preview_streams(
    project: Project,
    spec: MeshSpec,
    log: Callable[[str], None] = print,
    is_canceled: Callable[[], bool] | None = None,
    refresh: bool = False,
):
    """Find and rank the streams for ``spec`` without meshing; returns (StreamNetwork, preview GeoPackage)."""
    from .streams import find_streams, write_streams

    if spec.streams is None:
        raise ValueError("The mesh has no stream options")
    polygon = model_polygon(project)
    _, _, mesh_poly = boundary_points(polygon, spec.boundary_spacing_m, spec.boundary_tolerance_m)
    ds = spec.streams.spacing_m or spec.boundary_spacing_m
    network = find_streams(project, spec.streams, mesh_poly, ds, log, refresh, is_canceled)
    path = streams_preview_path(project, spec)
    path.unlink(missing_ok=True)
    write_streams(network, path, project.epsg)
    nodes = sum(max(1, math.ceil(p.length_m / ds)) for p in network.paths)
    log(f"About {nodes:,} stream nodes at {ds:g} m spacing; preview: {path}")
    return network, path


def build_mesh(
    project: Project,
    spec: MeshSpec,
    log: Callable[[str], None] = print,
    progress: Callable[[float], None] | None = None,
    is_canceled: Callable[[], bool] | None = None,
) -> MeshResult:
    """Build the mesh, write GB files, GeoPackage, CSVs, ``mesh.json`` and ``mut_snippet.txt``; save the project."""
    progress = progress or (lambda pct: None)
    is_canceled = is_canceled or (lambda: False)
    result = MeshResult()

    def warn(msg: str) -> None:
        result.warnings.append(msg)
        log(f"WARNING: {msg}")

    polygon = model_polygon(project)
    bxy, rings_arr, mesh_poly = boundary_points(polygon, spec.boundary_spacing_m, spec.boundary_tolerance_m)
    target_h = effective_target_spacing(spec, mesh_poly.area)
    log(
        f"Mesh '{spec.name}': boundary spacing {spec.boundary_spacing_m:g} m, "
        f"target element size {target_h:g} m"
    )
    if spec.boundary_tolerance_m > 0:
        log(f"  Boundary simplified with tolerance {spec.boundary_tolerance_m:g} m")
    rings = [list(map(int, r)) for r in rings_arr]
    offset = float(shapely.hausdorff_distance(mesh_poly.boundary, polygon.boundary))
    shortest = _shortest_side(bxy, rings_arr)
    result.stats["boundary"] = {
        "points": int(len(bxy)),
        "rings": len(rings),
        "tolerance_m": spec.boundary_tolerance_m,
        "max_offset_from_model_boundary_m": offset,
        "shortest_side_m": shortest,
    }
    log(f"  Boundary: {len(bxy):,} fixed points on {len(rings)} ring(s), area {mesh_poly.area / 1e6:,.2f} km2")
    log(f"  Mesh outline is within {offset:,.2f} m of the model boundary; shortest boundary side {shortest:,.1f} m")
    if shortest < 0.1 * spec.boundary_spacing_m:
        warn(
            f"The model boundary has sides as short as {shortest:,.1f} m, which give small cells there; set a boundary "
            "simplification tolerance to remove fine detail"
        )
    progress(5)

    network = None
    blevel = np.zeros(len(bxy), np.int8)
    sxy, slevel, chains = np.zeros((0, 2)), np.zeros(0, np.int8), []
    if spec.streams is not None:
        from .streams import find_streams

        ds_stream = spec.streams.spacing_m or spec.boundary_spacing_m
        network = find_streams(project, spec.streams, mesh_poly, ds_stream, log, is_canceled=is_canceled)
        for msg in network.warnings:
            log(f"  {msg}")
        bxy, blevel, sxy, chains, slevel = stream_points(
            network.paths, mesh_poly, bxy, rings, ds_stream, spec.boundary_spacing_m
        )
        outlets = int((blevel > 0).sum())
        result.stats["streams"] = {
            **network.summary(),
            "spacing_m": ds_stream,
            "stream_nodes": int(len(sxy)),
            "boundary_nodes_on_streams": outlets,
            "chains": len(chains),
        }
        log(f"  Streams: {len(sxy):,} free nodes along {len(chains):,} chain(s), {outlets} on the boundary")
    if is_canceled():
        raise InterruptedError("Run canceled")
    progress(10)

    uxy = np.zeros((0, 2))
    if spec.fixed_points_file:
        path = Path(spec.fixed_points_file)
        if not path.exists():
            raise FileNotFoundError(f"Fixed point file not found: {path}")
        uxy = user_points(path, project.epsg, mesh_poly)
        if len(uxy):
            tree = cKDTree(bxy)
            dist, _ = tree.query(uxy, k=1)
            close = dist < 0.25 * spec.boundary_spacing_m
            if close.any():
                warn(f"{int(close.sum())} fixed point(s) closer than {0.25 * spec.boundary_spacing_m:g} m to the boundary were skipped")
                uxy = uxy[~close]
            if len(uxy) and len(sxy):
                ds_stream = result.stats["streams"]["spacing_m"]
                dist, _ = cKDTree(sxy).query(uxy, k=1)
                close = dist < 0.25 * ds_stream
                if close.any():
                    warn(f"{int(close.sum())} fixed point(s) closer than {0.25 * ds_stream:g} m to a stream node were skipped")
                    uxy = uxy[~close]
        log(f"  Fixed user points: {len(uxy):,} inside the boundary ({path.name})")
    if is_canceled():
        raise InterruptedError("Run canceled")

    avoid = uxy
    if chains:
        step = 0.25 * min(result.stats["streams"]["spacing_m"], target_h)
        avoid = np.vstack([uxy, densify_chains(np.vstack([bxy, sxy]), chains, step)])
    ixy, h = points_at_spacing(mesh_poly, target_h, avoid)
    result.interior_spacing_m = h
    spec.target_element_size_m = h
    spec.interior_points = max(1, len(ixy))
    log(f"  Interior: {len(ixy):,} free points on a hexagonal lattice, spacing {h:,.1f} m")
    if len(uxy) > 1:
        pairs = cKDTree(uxy).query_pairs(0.1 * h)
        if pairs:
            warn(f"{len(pairs)} pair(s) of fixed points are closer than {0.1 * h:,.1f} m; expect thin triangles there")
    if len(ixy) == 0:
        warn("No interior points fit inside the boundary; reduce the target element size")
    progress(30)

    xy = np.vstack([bxy, sxy, uxy, ixy])
    if len(xy) > LARGE_MESH_NODES:
        warn(f"{len(xy):,} nodes: triangulation and MUT runs will be slow")
    source = np.concatenate(
        [
            np.full(len(bxy), SOURCES.index("boundary"), np.int8),
            np.full(len(sxy), SOURCES.index("stream"), np.int8),
            np.full(len(uxy), SOURCES.index("user"), np.int8),
            np.full(len(ixy), SOURCES.index("interior"), np.int8),
        ]
    )
    # Only model-boundary and explicit user points stay fixed; stream and interior nodes move when smoothed.
    fixed = (source == SOURCES.index("boundary")) | (source == SOURCES.index("user"))
    level = np.concatenate([blevel, slevel, np.zeros(len(uxy) + len(ixy), np.int8)]).astype(np.int8)
    mesh = Mesh(xy, fixed, source, level=level)
    spacing = min(h, spec.boundary_spacing_m, result.stats.get("streams", {}).get("spacing_m", math.inf))
    log("  Constrained Delaunay triangulation…")
    mesh, w = triangulate(
        mesh,
        rings,
        mesh_poly,
        spacing,
        log,
        chains,
        progress=progress,
        progress_lo=32.0,
        progress_hi=58.0,
    )
    result.stats["initial"] = quality(mesh)
    log(f"  Delaunay: {len(mesh.triangles):,} triangles, minimum angle {result.stats['initial']['min_angle_deg']:.1f} deg")
    progress(60)

    log(
        f"  Laplacian smoothing (max {spec.smoothing_iterations} pass(es), "
        f"tol {spec.smoothing_tolerance_m:g} m)…"
    )
    mesh, w, smooth_info = smooth(
        mesh,
        rings,
        mesh_poly,
        spacing,
        spec.smoothing_iterations,
        log,
        is_canceled,
        chains,
        tolerance_m=spec.smoothing_tolerance_m,
    )
    result.stats["smoothed"] = quality(mesh)
    result.stats["smoothing"] = smooth_info
    log(
        f"  Smoothed: minimum angle {result.stats['smoothed']['min_angle_deg']:.1f} deg "
        f"({smooth_info['passes']} pass(es), "
        f"{'converged' if smooth_info['converged'] else 'max iterations'})"
    )
    for msg in w:
        warn(msg)
    log("  Relieving nodes shared by more than 6 triangles…")
    mesh, valence_info = relieve_high_valence(mesh, _constraint_edges(rings, chains), log=log)
    mesh, relax_info = relax_free_nodes(
        mesh,
        mesh_poly,
        spec.smoothing_iterations,
        spec.smoothing_tolerance_m,
        log=log,
        is_canceled=is_canceled,
    )
    result.stats["valence"] = {**valence_info, "relaxation": relax_info}
    from .swf_refine import seal_mesh_faces

    mesh = seal_mesh_faces(mesh, log)
    progress(80)

    final = quality(mesh)
    result.stats["final"] = final
    covered = final["area_m2"]["total"] / mesh_poly.area if mesh_poly.area else 0.0
    if abs(covered - 1.0) > 1e-3:
        warn(f"Triangles cover {100 * covered:.2f}% of the boundary polygon")
    result.mesh = mesh
    result.ok = final["elements"] > 0
    if chains:
        edges = _edge_set(mesh.triangles)
        on = sum((min(a, b), max(a, b)) in edges for ids, _ in chains for a, b in zip(ids[:-1], ids[1:]))
        total = sum(len(ids) - 1 for ids, _ in chains)
        result.stats["streams"]["edges_on_streams"] = f"{on} of {total}"
        result.stats["streams"]["nodes_by_level"] = {
            str(k): int((mesh.level == k).sum()) for k in sorted(set(mesh.level.tolist())) if k > 0
        }
    log("  Writing regional mesh layers (Grid Builder, GeoPackage, CSVs)…")
    result.outputs = write_outputs(project, spec, result, network, chains=chains)
    progress(95)
    levels = list(range(1, int(spec.streams.levels) + 1)) if spec.streams is not None and chains else []
    too_long = gb_path_too_long(spec.slug, levels)
    if too_long:
        warn(too_long)
    spec.status = "built" if result.ok else "defined"
    if network is not None and result.ok:
        spec.stream_mode = "embedded"
        # Remesh with embedded stream edges supersedes a prior CLN-on-existing-mesh export.
        spec.cln_xyz_file = ""
    elif result.ok and spec.stream_mode == "embedded":
        spec.stream_mode = "none"
    log("  Saving project and mesh settings…")
    project.set_mesh(spec)
    project.save()
    progress(100)
    log(
        f"Done: {final['nodes']:,} nodes ({final['fixed_nodes']:,} fixed), {final['elements']:,} triangles; "
        f"files in {mesh_outputs(project, spec)['folder']}"
    )
    return result
