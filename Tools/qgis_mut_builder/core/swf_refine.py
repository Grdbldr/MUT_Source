"""Local SWF mesh, finer than the regional GWF mesh, around control-stage dams and streams.

The SWF mesh is an independent size-field triangulation of the model polygon.
It keeps the GWF outer-boundary nodes and forces the lake shore, dam crest and
ranked streams as constrained edges, but it does not inherit the GWF triangle
edges. Free interior nodes come from one spacing that grows by 1.5 with
distance from the nearest shore, stream or dam crest, out to the regional edge
length, so the graded mesh and the regional interior meet without a row of long
triangles. Those nodes are Delaunay-triangulated with only the feature
constraints, then Laplacian-smoothed. The regional GWF mesh is not rewritten.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import shapely
from osgeo import ogr, osr
from scipy.spatial import Delaunay, cKDTree
from shapely.geometry import LineString, MultiLineString, MultiPolygon, Point, Polygon

from .mesh import (
    SOURCES,
    Mesh,
    _orient_ccw,
    boundary_edges,
    edges_along_polylines,
    relax_free_nodes,
    relieve_high_valence,
    repair_flat_planform,
    smooth,
    triangulate,
    write_gridbuilder,
)
from .project import MeshSpec, Project

DAM_BAND_HALF_M = 50.0  # 100 m band, about four 25 m cells
CREST_ANGLE_DEG = 25.0
CREST_SEARCH_M = 150.0
MIN_TRI_AREA = 1.0e-4
GRADE_RATIO = 1.5
GRADE_MATCH = 0.85  # already this close to the regional edge: no buffer
POINT_CLEAR = 0.45  # drop a fill point closer than this fraction of its spacing
MIN_ANGLE_DEG = 20.0
ANGLE_PASSES = 12
SPLIT_RATIO = 1.5  # split a protected edge only while it is longer than this times its spacing
STEINER_CLEAR = 0.5  # keep a new point this fraction of the local edge from other points
# A flat needle's long-edge midpoint is closer than half the short side, but
# still this far from the crest. Cap the clearance so that split is kept.
STEINER_CLEAR_CAP_M = 20.0
# Stop adding points once a cavity has gained this many per triangle it started with.
STEINER_CAP_FACTOR = 2


def grade_rings(h_fine: float, h_reg: float) -> list[tuple[float, float, float]]:
    """Rings ``(inner_m, outer_m, spacing_m)`` outside a feature.

    Empty when ``h_fine`` is already at least ``GRADE_MATCH`` of the regional edge.
    Each ring is one spacing thick and the spacing grows by ``GRADE_RATIO`` until
    it reaches ``h_reg``.
    """
    h_fine = float(h_fine)
    h_reg = float(h_reg)
    if h_fine <= 0.0 or h_reg <= 0.0 or h_fine >= GRADE_MATCH * h_reg:
        return []
    rings: list[tuple[float, float, float]] = []
    h = h_fine
    inner = 0.0
    for _ in range(32):
        spacing = min(h, h_reg)
        outer = inner + spacing
        rings.append((inner, outer, spacing))
        if spacing >= h_reg * (1.0 - 1.0e-9):
            break
        inner = outer
        h = min(h_reg, h * GRADE_RATIO)
    return rings


def grade_width(h_fine: float, h_reg: float) -> float:
    rings = grade_rings(h_fine, h_reg)
    return float(rings[-1][1]) if rings else 0.0


def _dam_ring_start(dam_h: float, h_reg: float) -> float:
    """Spacing of the first ring outside the flat dam band.

    The band is already filled at ``dam_h``. The next ring is one grade step
    coarser, and it never starts above the regional edge.
    """
    return min(float(h_reg), float(dam_h) * GRADE_RATIO)


def _dam_grade_reach(dam_h: float, h_reg: float) -> float:
    """Distance from the crest to the outside of the graded dam rings."""
    return DAM_BAND_HALF_M + grade_width(_dam_ring_start(dam_h, h_reg), h_reg)


def _edge_lengths(xy: np.ndarray, tris: np.ndarray) -> np.ndarray:
    if len(tris) == 0:
        return np.zeros(0)
    a = xy[tris[:, 0]]
    b = xy[tris[:, 1]]
    c = xy[tris[:, 2]]
    return np.concatenate(
        [
            np.hypot(a[:, 0] - b[:, 0], a[:, 1] - b[:, 1]),
            np.hypot(b[:, 0] - c[:, 0], b[:, 1] - c[:, 1]),
            np.hypot(c[:, 0] - a[:, 0], c[:, 1] - a[:, 1]),
        ]
    )


def median_edge_length(xy: np.ndarray, tris: np.ndarray) -> float:
    """Median triangle-edge length. Shared edges are counted once per triangle."""
    lengths = _edge_lengths(xy, tris)
    if len(lengths) == 0:
        return 0.0
    return float(np.median(lengths))


def regional_target_edge(xy: np.ndarray, tris: np.ndarray, fine_m: float) -> float:
    """Median regional edge, leaving out edges as short as the stream or lake spacing.

    Embedded stream edges would otherwise set the target near the stream size.
    """
    lengths = _edge_lengths(xy, tris)
    if len(lengths) == 0:
        return 0.0
    coarse = lengths[lengths > max(float(fine_m) * 1.5, 0.0)]
    if len(coarse) < 30:
        return float(np.median(lengths))
    return float(np.median(coarse))


def swf_mesh_dir(project: Project, spec: MeshSpec) -> Path:
    return project.mesh_root / f"{spec.slug}_swf"


def swf_mesh_prefix(project: Project, spec: MeshSpec) -> Path:
    folder = swf_mesh_dir(project, spec)
    stem = f"{spec.slug}_swf"
    return folder / stem


def swf_mesh_ready(project: Project, spec: MeshSpec) -> bool:
    """True when a separate finer SWF Grid Builder mesh should be loaded.

    A ground-surface mesh (``coincident_surface``) is the planform for both domains,
    so a leftover ``2_mesh/<slug>_swf`` folder is not used.
    """
    if getattr(spec, "coincident_surface", False):
        return False
    prefix = swf_mesh_prefix(project, spec)
    return prefix.with_name(prefix.name + ".xyc").is_file()


def shore_target_m(lake_h: float, edge_h: float | None) -> float:
    """Shoreline spacing. ``edge_h`` <= 0 or missing uses the lake interior size."""
    if edge_h is not None and float(edge_h) > 0.0:
        return float(edge_h)
    return float(lake_h)


def dam_crests_path(project: Project, spec: MeshSpec) -> Path:
    if getattr(spec, "coincident_surface", False):
        return project.mesh_dir(spec) / "dam_crests.json"
    return swf_mesh_dir(project, spec) / "dam_crests.json"


def load_dam_crests(project: Project, spec: MeshSpec) -> dict[str, list[tuple[float, float]]]:
    """Dam name → crest sample coordinates written beside the SWF mesh."""
    path = dam_crests_path(project, spec)
    if not path.is_file():
        return {}
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return {}
    out: dict[str, list[tuple[float, float]]] = {}
    for row in data.get("dams") or []:
        if not isinstance(row, dict):
            continue
        name = str(row.get("name") or "").strip()
        pts = []
        for xy in row.get("crest_xy") or []:
            if isinstance(xy, (list, tuple)) and len(xy) >= 2:
                pts.append((float(xy[0]), float(xy[1])))
        if name and pts:
            out[name] = pts
            out[name.casefold()] = pts
    return out


def load_regional_mesh(project: Project, spec: MeshSpec) -> Mesh:
    """Load a built GWF mesh from ``2_mesh/<slug>/`` CSVs (preferred) or Grid Builder files."""
    from .mesh import mesh_outputs, read_gridbuilder
    from .stream_map import load_mesh_from_csvs

    out = mesh_outputs(project, spec)
    if out["xy_csv"].is_file() and out["idnode_csv"].is_file():
        return load_mesh_from_csvs(out["xy_csv"], out["idnode_csv"])
    prefix = out["gb_prefix"]
    if not prefix.with_suffix(".xyc").is_file():
        raise FileNotFoundError(f"Built GWF mesh not found under {out['folder']}")
    xy, tris, _zones = read_gridbuilder(prefix)
    n = len(xy)
    return Mesh(
        xy=np.ascontiguousarray(xy, dtype=np.float64),
        fixed=np.ones(n, dtype=bool),
        source=np.zeros(n, dtype=np.int8),
        triangles=np.ascontiguousarray(np.asarray(tris, dtype=np.int64) - 1, dtype=np.int64),
    )


def surface_lakes(lakes_path: Path, epsg: int) -> list[dict]:
    """Every lake polygon from ``lakes.geojson`` as a refine group with no dam crest."""
    to_grid = _wgs84_to(epsg)
    return [{"polygon": poly, "dams": []} for _key, _name, poly in _load_lakes(lakes_path, to_grid)]


def refine_swf_if_dams(project: Project, spec: MeshSpec, mesh: Mesh, log, warn, progress=None) -> None:
    """Backward-compatible wrapper; prefer :func:`build_swf_mesh`."""
    build_swf_mesh(project, spec, mesh=mesh, log=log, warn=warn, progress=progress)


def build_swf_mesh(
    project: Project,
    spec: MeshSpec,
    mesh: Mesh | None = None,
    log=None,
    warn=None,
    progress=None,
) -> bool:
    """Write ``2_mesh/<slug>_swf`` by refining a copy of the regional GWF mesh.

    Requires at least one of: control-stage lakes, lake polygons, or ranked streams.
    Returns True when an SWF mesh was written.
    """
    log = log or (lambda _msg: None)
    warn = warn or (lambda _msg: None)
    progress = progress or (lambda _pct: None)
    edge_h = shore_target_m(float(spec.swf_lake_cell_m), float(spec.swf_lake_edge_cell_m))
    progress(2)
    if mesh is None:
        try:
            log("  Loading regional GWF mesh…")
            mesh = load_regional_mesh(project, spec)
        except (OSError, ValueError, FileNotFoundError) as exc:
            warn(f"SWF mesh skipped: {exc}")
            return False
    progress(8)

    opts = project.options
    inventory = project.output_path / "1_data" / "dams" / "control_structures.geojson"
    lakes_path = project.output_path / "1_data" / "surfaces" / "lakes.geojson"
    groups: list[dict] = []
    if opts.include_lakes and opts.include_dams and inventory.is_file() and lakes_path.is_file():
        try:
            groups = control_lakes(inventory, lakes_path, project.epsg)
        except (OSError, ValueError) as exc:
            warn(f"SWF control-lake matching skipped: {exc}")
    if opts.include_lakes and not groups and lakes_path.is_file():
        try:
            groups = surface_lakes(lakes_path, project.epsg)
            if groups:
                log(f"  SWF lakes: {len(groups)} polygon(s) without matched control-stage dams")
        except (OSError, ValueError) as exc:
            warn(f"SWF lake load skipped: {exc}")
    elif not opts.include_lakes:
        log("  Lakes are not included.")
    progress(12)

    lake_h = float(spec.swf_lake_cell_m)
    dam_h = float(spec.swf_dam_cell_m)
    if opts.include_streams:
        lines, stream_h = _ranked_streams(project, spec, log)
    else:
        lines, stream_h = [], float(spec.swf_stream_cell_m)
        log("  Streams are not included.")
    if not opts.include_dams:
        log("  Dams are not included.")
    from .manual_dams import manual_crest_lines

    manual = manual_crest_lines(project)
    if manual:
        nvert = sum(len(xy) for _name, xy in manual)
        log(f"  Manual dams: {len(manual)} crest(s), {nvert} digitized vertices")
    progress(15)
    if not groups and not lines and not manual:
        warn("SWF mesh skipped: need lakes.geojson, ranked streams, and/or a manual dam crest")
        return False

    xy = np.asarray(mesh.xy, dtype=float)
    tris = np.asarray(mesh.triangles, dtype=np.int64)
    fine_m = lake_h
    if lines:
        fine_m = min(fine_m, stream_h) if groups else stream_h
    h_reg = regional_target_edge(xy, tris, fine_m)
    shore_w = grade_width(lake_h, h_reg) if groups else 0.0
    stream_w = grade_width(stream_h, h_reg) if lines else 0.0
    log(
        f"  SWF refinement: {len(groups)} lake(s), lake {lake_h:g} m, lake edge {edge_h:g} m, "
        f"dam {dam_h:g} m, stream {stream_h:g} m, regional edge {h_reg:g} m, shore buffer {shore_w:g} m"
    )
    if lines and stream_w > 0.0:
        log(f"  SWF stream grade: {len(lines)} line(s) at {stream_h:g} m, buffer {stream_w:g} m")
    elif lines:
        log(
            f"  Ranked streams at {stream_h:g} m are already near the regional edge; "
            "stream corridors are not refined"
        )
    log("  SWF independent remesh: size-field fill and feature constraints (may take a while)…")
    progress(18)
    refined, crests = refine_lakes(
        mesh,
        groups,
        lake_h=lake_h,
        dam_h=dam_h,
        streams=lines,
        stream_h=stream_h,
        edge_h=edge_h,
        smooth_iterations=int(spec.smoothing_iterations),
        smooth_tolerance_m=float(spec.smoothing_tolerance_m),
        manual_crests=manual,
        log=log,
        progress=progress,
    )
    prefix = swf_mesh_prefix(project, spec)
    progress(92)
    log(f"  Writing SWF mesh layers to {prefix.parent.name}…")
    write_gridbuilder(refined, prefix, title=f"{spec.name} SWF")
    from .mesh import write_gpkg

    write_gpkg(refined, prefix.parent / f"{prefix.name}.gpkg", project.epsg)
    dam_crests_path(project, spec).write_text(
        json.dumps({"dams": crests}, indent=2) + "\n",
        encoding="utf-8",
    )
    progress(100)
    log(f"  SWF mesh: {refined.n_nodes:,} nodes, {len(refined.triangles):,} triangles in {prefix.parent.name}")
    return True


def control_lakes(inventory: Path, lakes_path: Path, epsg: int) -> list[dict]:
    """One entry per lake that contains a dam with ``control_m`` set."""
    to_grid = _wgs84_to(epsg)
    dams = []
    inv = json.loads(inventory.read_text(encoding="utf-8"))
    for feat in inv.get("features") or []:
        props = feat.get("properties") or {}
        if _finite(props.get("control_m")) is None:
            continue
        geom = feat.get("geometry") or {}
        if geom.get("type") != "Point":
            continue
        lon, lat = geom["coordinates"][:2]
        x, y = _xy(to_grid, float(lon), float(lat))
        dams.append(
            {
                "name": str(props.get("name") or "(unnamed dam)").strip() or "(unnamed dam)",
                "xy": (x, y),
                "lake_key": str(props.get("lake_osm_id") or props.get("lake") or "").strip(),
            }
        )
    if not dams:
        return []

    lakes = _load_lakes(lakes_path, to_grid)
    groups: dict[str, dict] = {}
    for dam in dams:
        hit = _match_dam_lake(dam, lakes)
        if hit is None:
            continue
        key, poly = hit
        bucket = groups.get(key)
        if bucket is None:
            bucket = {"polygon": poly, "dams": []}
            groups[key] = bucket
        bucket["dams"].append({"name": dam["name"], "xy": dam["xy"]})
    return list(groups.values())


def _polyline_key(coords) -> tuple:
    """Rounded coordinates so a crest chain matches the polyline it was copied from."""
    arr = np.asarray(coords, dtype=float)
    if arr.ndim != 2 or len(arr) == 0 or arr.shape[1] < 2:
        return ()
    return tuple((round(float(x), 3), round(float(y), 3)) for x, y in arr[:, :2])


def _pieces_in_polygon(samples: np.ndarray, polygon) -> list[np.ndarray]:
    """Portions of an open polyline that lie inside ``polygon``, including its boundary."""
    samples = np.asarray(samples, dtype=float)
    if len(samples) < 2:
        return []
    if polygon is None or polygon.is_empty:
        return [samples[:, :2]]
    try:
        hit = LineString(samples[:, :2]).intersection(polygon)
    except Exception:
        return [samples[:, :2]]
    if hit.is_empty:
        return []
    if hit.geom_type == "LineString":
        geoms = [hit]
    elif hit.geom_type == "MultiLineString":
        geoms = list(hit.geoms)
    elif hit.geom_type == "GeometryCollection":
        geoms = [g for g in hit.geoms if g.geom_type == "LineString"]
    else:
        return []
    pieces = []
    for geom in geoms:
        arr = np.asarray(geom.coords, dtype=float)
        if len(arr) >= 2:
            pieces.append(np.ascontiguousarray(arr[:, :2], dtype=float))
    return pieces


def _manual_crest_chains(manual_crests, dam_h: float, polygon) -> list[tuple[str, np.ndarray]]:
    """Crest vertices, plus samples at ``dam_h`` on longer segments, clipped to the mesh."""
    from .manual_dams import densify_line

    spacing = max(float(dam_h), 1.0)
    chains: list[tuple[str, np.ndarray]] = []
    for item in manual_crests or []:
        if isinstance(item, tuple) and len(item) >= 2 and isinstance(item[0], str):
            name, xy = str(item[0]), item[1]
        else:
            name, xy = "manual dam", item
        pts = np.asarray(xy, dtype=float)
        if pts.ndim != 2 or len(pts) < 2 or pts.shape[1] < 2:
            continue
        samples = densify_line(pts[:, :2], spacing)
        for piece in _pieces_in_polygon(samples, polygon):
            chains.append((name, piece))
    return chains


def _feature_node_masks(xy, features, dam_polylines=None):
    """Shore, stream, and manual-dam node masks.

    Open chains are streams unless they are a manual crest. A node that also
    lies on a ranked stream stays a stream node.
    """
    dam_keys = {_polyline_key(p) for p in (dam_polylines or [])}
    shore_lines = []
    stream_lines = []
    dam_lines = []
    for item in features or []:
        coords, closed = item[0], bool(item[1])
        if dam_keys and _polyline_key(coords) in dam_keys:
            dam_lines.append(coords)
        elif closed:
            shore_lines.append(coords)
        else:
            stream_lines.append(coords)
    shore = _nodes_near_polylines(xy, shore_lines, tol=1.0)
    stream = _nodes_near_polylines(xy, stream_lines, tol=1.0)
    dam = _nodes_near_polylines(xy, dam_lines, tol=1.0)
    dam = dam & ~stream
    return shore, stream, dam


def _release_lake_shore_nodes(mesh: Mesh, features, dam_polylines) -> Mesh:
    """Leave nodes generated on a lake shore unfixed.

    Those samples are held during smoothing, and shore re-embed does not slide
    or merge them, so they stay at the generated coordinates. Boundary, stream
    and dam nodes stay fixed.
    """
    if mesh is None or len(mesh.xy) == 0 or mesh.triangles is None or len(mesh.triangles) == 0:
        return mesh
    shore, stream, dam = _feature_node_masks(mesh.xy, features, dam_polylines)
    boundary = _boundary_vertex_mask(mesh.xy, mesh.triangles)
    n = len(mesh.fixed)

    def _fit(mask: np.ndarray) -> np.ndarray:
        mask = np.asarray(mask, dtype=bool)
        if len(mask) < n:
            mask = np.concatenate([mask, np.zeros(n - len(mask), dtype=bool)])
        return mask[:n]

    release = _fit(shore) & ~_fit(stream) & ~_fit(dam) & ~_fit(boundary)
    if not np.any(release):
        return mesh
    fixed = np.asarray(mesh.fixed, dtype=bool).copy()
    fixed[release] = False
    mesh.fixed = fixed
    return mesh


def refine_lakes(
    mesh: Mesh,
    lakes: list[dict],
    *,
    lake_h: float,
    dam_h: float,
    streams=None,
    stream_h: float | None = None,
    edge_h: float | None = None,
    extra_fixed: np.ndarray | None = None,
    manual_crests=None,
    smooth_iterations: int = 10,
    smooth_tolerance_m: float = 0.01,
    log=None,
    progress=None,
) -> tuple[Mesh, list[dict]]:
    """Build an SWF mesh independent of the GWF triangle skeleton.

    Keeps the GWF outer-boundary nodes and constrains shore, dam-crest and stream
    edges. Manual dam crests are open chains, like ranked streams: every digitized
    vertex is a fixed node, and a longer segment is sampled at ``dam_h``. Free
    interior nodes come from a graded size-field lattice (not GWF edge midpoints),
    so after remesh/smooth SWF edges routinely cross former GWF edges away from
    those features. The regional GWF mesh is not rewritten.
    """
    progress = progress or (lambda _pct: None)
    xy = np.asarray(mesh.xy, dtype=float)
    tris = np.asarray(mesh.triangles, dtype=np.int64)
    shore_h = shore_target_m(float(lake_h), edge_h)
    fine_parts = [float(lake_h), shore_h]
    if stream_h is not None and stream_h > 0.0:
        fine_parts.append(float(stream_h))
    fine_m = float(min(fine_parts))
    h_reg = regional_target_edge(xy, tris, fine_m)
    if stream_h is None or stream_h <= 0.0:
        stream_h = h_reg
    lines = []
    for item in streams or []:
        coords = _line_coords(item)
        if coords is not None:
            lines.append(coords)
    crests, features, lake_geoms, crest_lines, stream_chains = _collect_swf_features(
        lakes, lines, float(lake_h), float(dam_h), float(stream_h), h_reg, edge_h=shore_h
    )
    domain = _domain_polygon(xy, _boundary_rings(xy, tris))
    manual_chains = _manual_crest_chains(manual_crests, float(dam_h), domain)
    dam_polylines: list[np.ndarray] = []
    for name, samples in manual_chains:
        features.append((samples, False))
        dam_polylines.append(samples)
        crest_lines.append(LineString(samples))
        crests.append({"name": str(name), "crest_xy": [[float(x), float(y)] for x, y in samples]})
    if manual_crests and not manual_chains and log is not None:
        log("  Manual dam crests lie outside the mesh; no crest nodes were added")
    elif manual_chains and log is not None:
        n_pts = sum(len(samples) for _name, samples in manual_chains)
        log(f"  Manual dam crests: {len(manual_chains)} chain(s), {n_pts} fixed node(s)")
    progress(20)
    if not features:
        locked = _boundary_vertex_mask(xy, tris)
        source = np.full(len(xy), SOURCES.index("interior"), np.int8)
        source[locked] = SOURCES.index("boundary")
        progress(90)
        return (
            Mesh(
                xy=np.ascontiguousarray(xy, dtype=np.float64),
                fixed=np.asarray(locked, dtype=bool),
                source=np.asarray(source, dtype=np.int8),
                triangles=np.ascontiguousarray(tris, dtype=np.int64),
            ),
            crests,
        )
    if log is not None:
        n_shore = sum(1 for _c, closed in features if closed)
        n_open = len(features) - n_shore
        log(
            f"  SWF independent remesh: {len(lake_geoms)} lake(s), {n_shore} shore ring(s), "
            f"{n_open} crest/stream chain(s); dropping inherited GWF edges…"
        )
    out = _independent_swf_mesh(
        xy,
        tris,
        features,
        lake_geoms,
        crest_lines,
        stream_chains,
        float(lake_h),
        float(dam_h),
        float(stream_h),
        h_reg,
        log=log,
        progress=progress,
        edge_h=shore_h,
        extra_fixed=extra_fixed,
        dam_polylines=dam_polylines,
    )
    progress(68)
    if len(out.triangles) and int((~out.fixed).sum()) > 0 and smooth_iterations > 0:
        spacing = float(min(lake_h, dam_h, stream_h, shore_h, h_reg))
        out = _smooth_swf_mesh(
            out,
            features,
            spacing=spacing,
            iterations=smooth_iterations,
            tolerance_m=smooth_tolerance_m,
            log=log,
            progress=progress,
            dam_polylines=dam_polylines,
        )
    out = _release_lake_shore_nodes(out, features, dam_polylines)
    progress(90)
    if log is not None:
        log(
            f"  SWF nodes: {int(out.fixed.sum()):,} fixed (boundary/dam/stream), "
            f"{int((~out.fixed).sum()):,} free; lake shore nodes are not fixed"
        )
    return out, crests


def _ranked_streams(project: Project, spec: MeshSpec, log) -> tuple[list[np.ndarray], float]:
    """Ranked stream polylines and the SWF stream cell size for grading."""
    stream_h = float(spec.swf_stream_cell_m)
    try:
        from .cln_export import load_stream_paths

        paths = load_stream_paths(project, spec)
    except (OSError, ValueError):
        log("  No ranked streams; SWF grade follows the lakes only")
        return [], stream_h
    lines = []
    for path in paths:
        coords = _line_coords(path)
        if coords is not None:
            lines.append(coords)
    if not lines:
        log("  No ranked streams; SWF grade follows the lakes only")
    return lines, stream_h


def _line_coords(item) -> np.ndarray | None:
    coords = getattr(item, "coords", item)
    arr = np.asarray(coords, dtype=float)
    if arr.ndim != 2 or arr.shape[0] < 2 or arr.shape[1] < 2:
        return None
    return np.ascontiguousarray(arr[:, :2], dtype=float)


# A sample this close to an existing node is that node. Kept under 1 m so a
# shoreline sample still matches the node the linked-edge check looks up.
_NODE_TOL = 0.99
# Slide a vertex this mesh created onto a sample that landed beside it.
# Kept under the crest spacing so two samples are not merged.
_SLIDE_TOL = 32.0
# Height below which a point is treated as lying on an edge.
_EDGE_TOL = 1.0e-4
_GRADE_PASSES = 32
_REPAIR_PASSES = 8


def _seg_intersect(ax, ay, bx, by, cx, cy, dx, dy):
    """Intersection of segment AB with segment CD, or None."""
    rx, ry = bx - ax, by - ay
    sx, sy = dx - cx, dy - cy
    den = rx * sy - ry * sx
    if abs(den) < 1.0e-18:
        return None
    qx, qy = cx - ax, cy - ay
    t = (qx * sy - qy * sx) / den
    u = (qx * ry - qy * rx) / den
    if t < -1.0e-9 or t > 1.0 + 1.0e-9 or u < -1.0e-9 or u > 1.0 + 1.0e-9:
        return None
    t = 0.0 if t < 0.0 else (1.0 if t > 1.0 else t)
    return ax + t * rx, ay + t * ry


def _tri_shape(x0, y0, x1, y1, x2, y2):
    """``(angles at the three vertices, longest/shortest)``."""
    ab = math.hypot(x1 - x0, y1 - y0)
    bc = math.hypot(x2 - x1, y2 - y1)
    ca = math.hypot(x0 - x2, y0 - y2)

    def _ang(opposite, left, right):
        den = 2.0 * left * right
        if den <= 1.0e-18:
            return 0.0
        cos = (left * left + right * right - opposite * opposite) / den
        if cos < -1.0:
            cos = -1.0
        elif cos > 1.0:
            cos = 1.0
        return math.degrees(math.acos(cos))

    angles = (_ang(bc, ca, ab), _ang(ca, ab, bc), _ang(ab, bc, ca))
    longest = max(ab, bc, ca)
    shortest = max(min(ab, bc, ca), 1.0e-12)
    return angles, longest / shortest


def _spacing_from_rings(dist: np.ndarray, rings, h_reg: float) -> np.ndarray:
    """Ring size at each distance. Beyond the last ring the size is ``h_reg``."""
    out = np.full(dist.shape, float(h_reg), dtype=float)
    if not rings:
        return out
    for _inner, outer, spacing in reversed(rings):
        out[dist <= float(outer) + 1.0e-6] = float(spacing)
    return out


def _as_lines(parts) -> LineString | MultiLineString | None:
    geoms = []
    for part in parts or []:
        if isinstance(part, LineString):
            line = part
        else:
            arr = np.asarray(part, dtype=float)
            if arr.ndim != 2 or len(arr) < 2:
                continue
            line = LineString(arr[:, :2])
        if line.length > 0.0:
            geoms.append(line)
    if not geoms:
        return None
    if len(geoms) == 1:
        return geoms[0]
    return MultiLineString(geoms)


def _make_size_fn(crests, lakes, streams, dam_h, lake_h, stream_h, h_reg):
    """Size at a point: the finest 1.5 ring schedule of the crest, lake and streams.

    Distance to a lake polygon is zero inside it, so the lake interior stays at
    ``lake_h``. On the crest the size is ``dam_h`` and on a stream ``stream_h``.
    """
    parts = []
    crest_geom = _as_lines(crests)
    if crest_geom is not None:
        parts.append((crest_geom, grade_rings(float(dam_h), float(h_reg))))
    if lakes:
        lake_geom = lakes[0] if len(lakes) == 1 else shapely.union_all(lakes)
        parts.append((lake_geom, grade_rings(float(lake_h), float(h_reg))))
    stream_geom = _as_lines(streams)
    if stream_geom is not None:
        parts.append((stream_geom, grade_rings(float(stream_h), float(h_reg))))
    cap = float(h_reg)

    def size_at(pts: np.ndarray) -> np.ndarray:
        pts = np.asarray(pts, dtype=float)
        out = np.full(len(pts), cap, dtype=float)
        if len(pts) == 0 or not parts:
            return out
        located = shapely.points(pts[:, 0], pts[:, 1])
        for geom, rings in parts:
            if not rings:
                continue
            dist = np.asarray(shapely.distance(located, geom), dtype=float)
            np.minimum(out, _spacing_from_rings(dist, rings, cap), out=out)
        return out

    return size_at


class _AdjMesh:
    """Triangle mesh with edge splits, constraint recovery and longest-edge bisection."""

    def __init__(self, xy, tris):
        xy = np.asarray(xy, dtype=float)
        self.xs = [float(p[0]) for p in xy]
        self.ys = [float(p[1]) for p in xy]
        self.n0 = len(self.xs)
        self.tris: list[tuple[int, int, int]] = []
        self.alive: list[bool] = []
        self.etris: dict[tuple[int, int], list[int]] = {}
        self.vtri: dict[int, set[int]] = {}
        self.bins: dict[tuple[int, int], list[int]] = {}
        self.lock_floor: dict[tuple[int, int], float] = {}
        self.hint = 0
        self.misses = 0
        for i in range(len(self.xs)):
            self._bin_add(i)
        for tri in np.asarray(tris, dtype=np.int64):
            # Load every triangle first; overlapping / non-manifold leftovers from
            # feature embed or force-merge are dropped by _sanitize_manifold so the
            # largest triangle on each side of an edge is kept.
            self._add(int(tri[0]), int(tri[1]), int(tri[2]), check_manifold=False)
        self._sanitize_manifold()

    @property
    def n_vert(self) -> int:
        return len(self.xs)

    def dist(self, a: int, b: int) -> float:
        return math.hypot(self.xs[a] - self.xs[b], self.ys[a] - self.ys[b])

    def _orient(self, a: int, b: int, c: int) -> float:
        return (self.xs[b] - self.xs[a]) * (self.ys[c] - self.ys[a]) - (self.ys[b] - self.ys[a]) * (
            self.xs[c] - self.xs[a]
        )

    def _orient_xy(self, a: int, b: int, x: float, y: float) -> float:
        return (self.xs[b] - self.xs[a]) * (y - self.ys[a]) - (self.ys[b] - self.ys[a]) * (x - self.xs[a])

    def _bin_add(self, i: int) -> None:
        key = (int(math.floor(self.xs[i])), int(math.floor(self.ys[i])))
        self.bins.setdefault(key, []).append(i)

    def _near_vertex(self, x: float, y: float, tol: float) -> int | None:
        ix = int(math.floor(x))
        iy = int(math.floor(y))
        reach = int(math.ceil(tol)) + 1
        best = None
        best_d = tol
        for dx in range(-reach, reach + 1):
            for dy in range(-reach, reach + 1):
                for i in self.bins.get((ix + dx, iy + dy), ()):
                    d = math.hypot(self.xs[i] - x, self.ys[i] - y)
                    if d <= tol and (best is None or d < best_d):
                        best = i
                        best_d = d
        return best

    def _slide_candidate(self, x: float, y: float, tol: float) -> int | None:
        """Nearest vertex this mesh created that can move onto ``(x, y)``."""
        ix = int(math.floor(x))
        iy = int(math.floor(y))
        reach = int(math.ceil(tol)) + 1
        best = None
        best_d = tol
        for dx in range(-reach, reach + 1):
            for dy in range(-reach, reach + 1):
                for i in self.bins.get((ix + dx, iy + dy), ()):
                    if i < self.n0 or not self.vtri.get(i):
                        continue
                    d = math.hypot(self.xs[i] - x, self.ys[i] - y)
                    if d > best_d:
                        continue
                    if self._boundary_vertex(i) or self._vertex_locked(i):
                        continue
                    best = i
                    best_d = d
        return best

    def _boundary_vertex(self, v: int) -> bool:
        seen = set()
        for t in self.vtri.get(v, ()):
            if not self.alive[t]:
                continue
            a, b, c = self.tris[t]
            for u, w in ((a, b), (b, c), (c, a)):
                if u != v and w != v:
                    continue
                other = w if u == v else u
                key = _ukey(v, other)
                if key in seen:
                    continue
                seen.add(key)
                n = sum(1 for s in self.etris.get(key, ()) if self.alive[s])
                if n < 2:
                    return True
        return False

    def _vertex_locked(self, v: int) -> bool:
        for t in self.vtri.get(v, ()):
            if not self.alive[t]:
                continue
            a, b, c = self.tris[t]
            for u, w in ((a, b), (b, c), (c, a)):
                if v not in (u, w):
                    continue
                other = w if u == v else u
                if _ukey(v, other) in self.lock_floor:
                    return True
        return False

    def _opposite(self, t: int, v: int) -> tuple[int, int]:
        a, b, c = self.tris[t]
        if a == v:
            return b, c
        if b == v:
            return c, a
        return a, b

    def _at_orient(self, x: float, y: float, u: int, w: int) -> float:
        return (self.xs[u] - x) * (self.ys[w] - y) - (self.ys[u] - y) * (self.xs[w] - x)

    def _flip_if_convex(self, u: int, v: int) -> bool:
        ts = [t for t in self.etris.get(_ukey(u, v), ()) if self.alive[t]]
        if len(ts) != 2 or _ukey(u, v) in self.lock_floor:
            return False
        a = self._apex(ts[0], u, v)
        w = self._apex(ts[1], u, v)
        if not _proper_cross(
            (self.xs[a], self.ys[a]),
            (self.xs[w], self.ys[w]),
            (self.xs[u], self.ys[u]),
            (self.xs[v], self.ys[v]),
        ):
            return False
        return self._flip(u, v)

    def _apply_slide(self, v: int, x: float, y: float) -> int:
        oldx, oldy = self.xs[v], self.ys[v]
        self.xs[v], self.ys[v] = float(x), float(y)
        old = (int(math.floor(oldx)), int(math.floor(oldy)))
        lst = self.bins.get(old)
        if lst and v in lst:
            lst.remove(v)
        self._bin_add(v)
        return v

    def _try_slide(self, x: float, y: float, dest: int | None = None) -> int | None:
        """Move a vertex this mesh created onto ``(x, y)``.

        Edges the vertex would cross are flipped first, so a sample that lands
        just outside the vertex star does not leave a needle. ``dest`` is a
        vertex already at ``(x, y)``; triangles that only collapse onto it are
        not treated as blockers.
        """
        v = self._slide_candidate(x, y, _SLIDE_TOL)
        if v is None or v == dest:
            return None
        if self._relocate(v, x, y, dest):
            return v
        return None

    def _relocate(self, v: int, x: float, y: float, dest: int | None = None) -> bool:
        x = float(x)
        y = float(y)
        for _ in range(24):
            blocker = None
            for t in list(self.vtri.get(v, ())):
                if not self.alive[t]:
                    continue
                u, w = self._opposite(t, v)
                pred = self._at_orient(x, y, u, w)
                if pred > 2.0 * MIN_TRI_AREA:
                    continue
                if dest is not None and dest in (u, w) and abs(pred) <= 1.0:
                    continue
                blocker = (u, w)
                break
            if blocker is None:
                self._apply_slide(v, x, y)
                return True
            u, w = blocker
            ts = [t for t in self.etris.get(_ukey(u, w), ()) if self.alive[t]]
            if len(ts) != 2:
                return False
            if _ukey(u, w) in self.lock_floor:
                # The sample lies on the line of this constraint. Flip an
                # unlocked edge out of the vertex so it no longer faces the
                # constraint, then test the slide again.
                rewired = False
                for p, q in ((v, u), (v, w)):
                    if _ukey(p, q) in self.lock_floor:
                        continue
                    if self._flip_if_convex(p, q):
                        rewired = True
                        break
                if rewired:
                    continue
            elif self._flip_if_convex(u, w):
                continue
            return False
        return False

    def _merge_ids(self, v: int, s: int) -> None:
        """Give ``v``'s triangles to ``s``. The two vertices already share a point."""
        moved_locks = []
        for key, floor in list(self.lock_floor.items()):
            a, b = key
            if a != v and b != v:
                continue
            na = s if a == v else a
            nb = s if b == v else b
            moved_locks.append((key, _ukey(na, nb) if na != nb else None, floor))
        for old, new, floor in moved_locks:
            self.lock_floor.pop(old, None)
            if new is None:
                continue
            prev = self.lock_floor.get(new)
            if prev is None or floor < prev:
                self.lock_floor[new] = floor
        for t in list(self.vtri.get(v, ())):
            if not self.alive[t]:
                continue
            a, b, c = self.tris[t]
            self._kill(t)
            if s in (a, b, c):
                continue
            na = s if a == v else a
            nb = s if b == v else b
            nc = s if c == v else c
            self._add(na, nb, nc)
        key = (int(math.floor(self.xs[v])), int(math.floor(self.ys[v])))
        lst = self.bins.get(key)
        if lst and v in lst:
            lst.remove(v)

    def _absorb_nearby(self, s: int) -> bool:
        """Merge a free vertex that grading left beside sample ``s``."""
        x, y = self.xs[s], self.ys[s]
        moved = self._try_slide(x, y, dest=s)
        if moved is None or moved == s:
            return False
        self._merge_ids(moved, s)
        return True

    def _collapse_onto(self, v: int, s: int) -> bool:
        """Merge free vertex ``v`` into ``s`` when the triangles stay valid."""
        if v == s or not self.vtri.get(v) or not self.vtri.get(s):
            return False
        if not self._relocate(v, self.xs[s], self.ys[s], dest=s):
            return False
        self._merge_ids(v, s)
        return True

    def _force_merge(self, v: int, s: int) -> bool:
        """Merge ``v`` into ``s`` without a geometric slide (packed feature samples)."""
        if v == s or not self.vtri.get(v):
            return False
        self.xs[v] = self.xs[s]
        self.ys[v] = self.ys[s]
        self._merge_ids(v, s)
        return True

    def _add_vertex(self, x: float, y: float) -> int:
        i = len(self.xs)
        self.xs.append(float(x))
        self.ys.append(float(y))
        self._bin_add(i)
        return i

    def _add(self, a: int, b: int, c: int, *, check_manifold: bool = True) -> int:
        area2 = self._orient(a, b, c)
        if area2 < 0.0:
            b, c = c, b
            area2 = -area2
        if area2 <= 2.0 * MIN_TRI_AREA:
            return -1
        a, b, c = int(a), int(b), int(c)
        key3 = frozenset((a, b, c))
        for t_exist in self.vtri.get(a, ()):
            if self.alive[t_exist] and frozenset(self.tris[t_exist]) == key3:
                return t_exist
        if check_manifold:
            for u, v, apex in ((a, b, c), (b, c, a), (c, a, b)):
                existing = [t for t in self.etris.get(_ukey(u, v), ()) if self.alive[t]]
                if len(existing) >= 2:
                    return -1
                if len(existing) == 1:
                    old_apex = self._apex(existing[0], u, v)
                    # Same-side pair = overlapping coverage; MUT NCV then fails
                    # "Lines do not intersect" because both incenters sit on one
                    # side of the shared edge.
                    if self._orient(u, v, apex) * self._orient(u, v, old_apex) > 0.0:
                        return -1
        t = len(self.tris)
        self.tris.append((a, b, c))
        self.alive.append(True)
        for u, v in ((a, b), (b, c), (c, a)):
            self.etris.setdefault(_ukey(u, v), []).append(t)
        for v in (a, b, c):
            self.vtri.setdefault(int(v), set()).add(t)
        self.hint = t
        return t

    def _sanitize_manifold(self) -> int:
        """Keep at most one triangle per side of each edge; drop overlaps.

        Feature recovery / force-merge can stack several triangles on the same
        edge (non-manifold) or two on the same side (nested needle). MUT node-
        centred geometry requires a proper manifold: the incenter–incenter
        segment must cross the shared edge. Returns the number of triangles killed.
        """
        killed = 0
        changed = True
        while changed:
            changed = False
            for key, lst in list(self.etris.items()):
                alive = [t for t in lst if t < len(self.alive) and self.alive[t]]
                if len(alive) < 2:
                    continue
                u, v = key
                pos: list[int] = []
                neg: list[int] = []
                for t in alive:
                    apex = self._apex(t, u, v)
                    side = self._orient(u, v, apex)
                    if side > 0.0:
                        pos.append(t)
                    elif side < 0.0:
                        neg.append(t)
                    else:
                        self._kill(t)
                        killed += 1
                        changed = True
                for group in (pos, neg):
                    if len(group) <= 1:
                        continue
                    group.sort(key=lambda t: abs(self._orient(*self.tris[t])), reverse=True)
                    for t in group[1:]:
                        if self.alive[t]:
                            self._kill(t)
                            killed += 1
                            changed = True
        return killed

    def _kill(self, t: int) -> None:
        if t < 0 or t >= len(self.alive) or not self.alive[t]:
            return
        self.alive[t] = False
        a, b, c = self.tris[t]
        for u, v in ((a, b), (b, c), (c, a)):
            key = _ukey(u, v)
            lst = self.etris.get(key)
            if not lst:
                continue
            try:
                lst.remove(t)
            except ValueError:
                pass
            if not lst:
                del self.etris[key]
        for v in (a, b, c):
            bucket = self.vtri.get(v)
            if bucket:
                bucket.discard(t)

    def _has_edge(self, a: int, b: int) -> bool:
        return bool(self.etris.get(_ukey(a, b)))

    def _apex(self, t: int, u: int, v: int) -> int:
        a, b, c = self.tris[t]
        if a != u and a != v:
            return a
        if b != u and b != v:
            return b
        return c

    def _neighbor(self, t: int, u: int, v: int) -> int | None:
        for s in self.etris.get(_ukey(u, v), ()):
            if s != t and self.alive[s]:
                return s
        return None

    def _is_frozen(self, u: int, v: int) -> bool:
        floor = self.lock_floor.get(_ukey(u, v))
        if floor is None:
            return False
        return self.dist(u, v) <= float(floor) + 1.0e-4

    def _lock(self, a: int, b: int, floor: float) -> None:
        if a == b:
            return
        key = _ukey(a, b)
        prev = self.lock_floor.get(key)
        if prev is None or floor < prev:
            self.lock_floor[key] = float(floor)

    def _seg_dist(self, x: float, y: float, u: int, v: int):
        x0, y0 = self.xs[u], self.ys[u]
        dx, dy = self.xs[v] - x0, self.ys[v] - y0
        length2 = dx * dx + dy * dy
        if length2 <= 1.0e-18:
            return math.hypot(x - x0, y - y0), x0, y0
        t = ((x - x0) * dx + (y - y0) * dy) / length2
        if t < 0.0:
            t = 0.0
        elif t > 1.0:
            t = 1.0
        px = x0 + t * dx
        py = y0 + t * dy
        return math.hypot(x - px, y - py), px, py

    def locate(self, x: float, y: float) -> int | None:
        """Triangle containing ``(x, y)``, or None when it is outside the mesh."""
        n = len(self.tris)
        if n == 0:
            return None
        t = self.hint if 0 <= self.hint < n and self.alive[self.hint] else -1
        if t < 0:
            t = self._any_alive()
        if t is None:
            return None
        for _ in range(n + 8):
            if not self.alive[t]:
                t = self._any_alive()
                if t is None:
                    return None
            a, b, c = self.tris[t]
            lab = self._orient_xy(a, b, x, y)
            lbc = self._orient_xy(b, c, x, y)
            lca = self._orient_xy(c, a, x, y)
            if (
                lab >= -_EDGE_TOL * max(self.dist(a, b), 1.0)
                and lbc >= -_EDGE_TOL * max(self.dist(b, c), 1.0)
                and lca >= -_EDGE_TOL * max(self.dist(c, a), 1.0)
            ):
                self.hint = t
                return t
            sab = lab / max(self.dist(a, b), 1.0e-9)
            sbc = lbc / max(self.dist(b, c), 1.0e-9)
            sca = lca / max(self.dist(c, a), 1.0e-9)
            if sab <= sbc and sab <= sca:
                nxt = self._neighbor(t, a, b)
            elif sbc <= sca:
                nxt = self._neighbor(t, b, c)
            else:
                nxt = self._neighbor(t, c, a)
            if nxt is None:
                break
            t = nxt
        return self._locate_brute(x, y)

    def _any_alive(self) -> int | None:
        for i in range(len(self.alive) - 1, -1, -1):
            if self.alive[i]:
                return i
        return None

    def _locate_brute(self, x: float, y: float) -> int | None:
        for t, flag in enumerate(self.alive):
            if not flag:
                continue
            a, b, c = self.tris[t]
            if (
                self._orient_xy(a, b, x, y) >= -_EDGE_TOL * max(self.dist(a, b), 1.0)
                and self._orient_xy(b, c, x, y) >= -_EDGE_TOL * max(self.dist(b, c), 1.0)
                and self._orient_xy(c, a, x, y) >= -_EDGE_TOL * max(self.dist(c, a), 1.0)
            ):
                self.hint = t
                return t
        return None

    def _discard_last_vertex(self, m: int) -> None:
        """Drop a vertex that was added and then not used (a refused edge split)."""
        if m != len(self.xs) - 1 or self.vtri.get(m):
            return
        key = (int(math.floor(self.xs[m])), int(math.floor(self.ys[m])))
        lst = self.bins.get(key)
        if lst and m in lst:
            lst.remove(m)
            if not lst:
                del self.bins[key]
        self.xs.pop()
        self.ys.pop()

    def _split_edge_at(self, u: int, v: int, x: float, y: float) -> int:
        """Insert ``(x, y)`` on edge ``uv`` and split every triangle that used it.

        Returns -1 when the replacement faces cannot be written. The edge is
        left as it was: deleting a parent and then refusing the new triangle
        (same-side guard) would leave a one-triangle hole.
        """
        du = math.hypot(self.xs[u] - x, self.ys[u] - y)
        dv = math.hypot(self.xs[v] - x, self.ys[v] - y)
        if du <= _NODE_TOL:
            return u
        if dv <= _NODE_TOL:
            return v
        key = _ukey(u, v)
        parents = [t for t in self.etris.get(key, ()) if self.alive[t]]
        if not parents:
            return self._add_vertex(x, y)
        saved = [tuple(int(i) for i in self.tris[t]) for t in parents]
        m = self._add_vertex(x, y)
        ignore = set(parents)
        planned: list[tuple[int, int]] = []
        for t in parents:
            apex = self._apex(t, u, v)
            if not self._can_place(u, m, apex, ignore) or not self._can_place(m, v, apex, ignore):
                self._discard_last_vertex(m)
                return -1
            planned.append((t, apex))
        floor = self.lock_floor.get(key)
        made: list[int] = []
        for t, apex in planned:
            self._kill(t)
            t1 = self._add(u, m, apex)
            t2 = self._add(m, v, apex)
            if t1 < 0 or t2 < 0:
                for s in made:
                    self._kill(s)
                if t1 >= 0:
                    self._kill(t1)
                if t2 >= 0:
                    self._kill(t2)
                for a, b, c in saved:
                    self._add(a, b, c)
                self._discard_last_vertex(m)
                return -1
            made.extend((t1, t2))
        if floor is not None:
            self.lock_floor.pop(key, None)
            self.lock_floor[_ukey(u, m)] = floor
            self.lock_floor[_ukey(m, v)] = floor
        return m

    def split_edge(self, u: int, v: int) -> int:
        """Bisect edge ``uv`` at its midpoint."""
        return self._split_edge_at(u, v, 0.5 * (self.xs[u] + self.xs[v]), 0.5 * (self.ys[u] + self.ys[v]))

    def insert(self, x: float, y: float, slide: bool = True) -> int | None:
        """Insert ``(x, y)``. A point on an edge splits that edge; one inside splits one triangle.

        ``slide`` moves a nearby vertex this mesh created onto the sample. Lake
        shores pass ``slide=False`` so nodes generated around the lake stay put.
        """
        found = self._near_vertex(x, y, _NODE_TOL)
        if found is not None:
            return found
        if slide:
            slid = self._try_slide(x, y)
            if slid is not None:
                return slid
        t = self.locate(x, y)
        if t is None:
            return None
        a, b, c = self.tris[t]
        for u, v in ((a, b), (b, c), (c, a)):
            dist, px, py = self._seg_dist(x, y, u, v)
            if dist <= _EDGE_TOL:
                m = self._split_edge_at(u, v, px, py)
                return None if m < 0 else m
        m = self._add_vertex(x, y)
        self._kill(t)
        self._add(a, b, m)
        self._add(b, c, m)
        self._add(c, a, m)
        return m

    def _between(self, a: int, v: int, b: int) -> bool:
        """True when ``v`` lies on segment ``ab``, strictly between the ends."""
        ax, ay = self.xs[a], self.ys[a]
        bx, by = self.xs[b], self.ys[b]
        vx, vy = self.xs[v], self.ys[v]
        dx, dy = bx - ax, by - ay
        length2 = dx * dx + dy * dy
        if length2 <= 1.0e-18:
            return False
        t = ((vx - ax) * dx + (vy - ay) * dy) / length2
        if t <= 1.0e-6 or t >= 1.0 - 1.0e-6:
            return False
        px, py = ax + t * dx, ay + t * dy
        return math.hypot(vx - px, vy - py) <= _EDGE_TOL

    def _leaving(self, a: int, b: int):
        """First vertex or edge of the star of ``a`` met by segment ``ab``."""
        bx, by = self.xs[b], self.ys[b]
        for t in list(self.vtri.get(a, ())):
            if not self.alive[t]:
                continue
            tri = self.tris[t]
            if tri[0] == a:
                u, v = tri[1], tri[2]
            elif tri[1] == a:
                u, v = tri[2], tri[0]
            else:
                u, v = tri[0], tri[1]
            ou = self._orient_xy(a, u, bx, by)
            ov = self._orient_xy(a, v, bx, by)
            if abs(ou) <= _EDGE_TOL * max(self.dist(a, u), 1.0) and self._between(a, u, b):
                return ("vertex", u)
            if abs(ov) <= _EDGE_TOL * max(self.dist(a, v), 1.0) and self._between(a, v, b):
                return ("vertex", v)
            if ou >= -_EDGE_TOL * max(self.dist(a, u), 1.0) and ov <= _EDGE_TOL * max(self.dist(a, v), 1.0):
                return ("edge", u, v, t)
        return None

    def _can_flip(self, a: int, w: int | None, u: int, v: int) -> bool:
        if w is None or a == w:
            return False
        return _proper_cross(
            (self.xs[a], self.ys[a]),
            (self.xs[w], self.ys[w]),
            (self.xs[u], self.ys[u]),
            (self.xs[v], self.ys[v]),
        )

    def _flip(self, u: int, v: int) -> bool:
        ts = [t for t in self.etris.get(_ukey(u, v), ()) if self.alive[t]]
        if len(ts) != 2:
            return False
        a = self._apex(ts[0], u, v)
        w = self._apex(ts[1], u, v)
        if abs(self._orient(a, u, w)) <= 2.0 * MIN_TRI_AREA or abs(self._orient(a, w, v)) <= 2.0 * MIN_TRI_AREA:
            return False
        # Refuse before deleting. _add rejects a face that would sit on the
        # same side of an edge as a triangle already there (MUT NCV then
        # reports "Lines do not intersect"). Killing first and then refusing
        # leaves that face as a one-triangle hole.
        ignore = set(ts)
        if not self._can_place(a, u, w, ignore) or not self._can_place(a, w, v, ignore):
            return False
        saved = [tuple(int(i) for i in self.tris[t]) for t in ts]
        self._kill(ts[0])
        self._kill(ts[1])
        t1 = self._add(a, u, w)
        t2 = self._add(a, w, v)
        if t1 < 0 or t2 < 0:
            if t1 >= 0:
                self._kill(t1)
            if t2 >= 0:
                self._kill(t2)
            for p, q, r in saved:
                self._add(p, q, r)
            return False
        return True

    def _nodes_on_edge(self, a: int, b: int) -> list[int]:
        """Vertices strictly on segment ``ab``, ordered from ``a`` toward ``b``."""
        ax, ay = float(self.xs[a]), float(self.ys[a])
        bx, by = float(self.xs[b]), float(self.ys[b])
        dx, dy = bx - ax, by - ay
        length2 = dx * dx + dy * dy
        if length2 <= 1.0e-18:
            return []
        xs = np.asarray(self.xs, dtype=float)
        ys = np.asarray(self.ys, dtype=float)
        t = ((xs - ax) * dx + (ys - ay) * dy) / length2
        dist = np.hypot(xs - (ax + t * dx), ys - (ay + t * dy))
        mask = (t > 1.0e-6) & (t < 1.0 - 1.0e-6) & (dist <= _EDGE_TOL)
        mask[a] = False
        mask[b] = False
        ids = np.flatnonzero(mask)
        if len(ids) == 0:
            return []
        return [int(i) for i in ids[np.argsort(t[ids])]]

    def _can_place(self, a: int, b: int, c: int, ignore: set[int]) -> bool:
        """True when triangle ``abc`` can be added without a flat face or a same-side stack."""
        area2 = abs(self._orient(a, b, c))
        if area2 <= 2.0 * MIN_TRI_AREA:
            return False
        for u, v, apex in ((a, b, c), (b, c, a), (c, a, b)):
            existing = [t for t in self.etris.get(_ukey(u, v), ()) if self.alive[t] and t not in ignore]
            if len(existing) >= 2:
                return False
            if len(existing) == 1:
                old = self._apex(existing[0], u, v)
                if self._orient(u, v, apex) * self._orient(u, v, old) > 0.0:
                    return False
        return True

    def _split_edge_through(self, u: int, v: int, m: int) -> bool:
        """Replace triangles on edge ``uv`` with the two triangles through existing vertex ``m``."""
        key = _ukey(u, v)
        parents = [t for t in self.etris.get(key, ()) if self.alive[t]]
        replacements = []
        for t in parents:
            apex = self._apex(t, u, v)
            if apex == m:
                continue
            replacements.append((t, apex))
        if not replacements:
            return False
        ignore = {t for t, _apex in replacements}
        for _t, apex in replacements:
            if not self._can_place(u, m, apex, ignore) or not self._can_place(m, v, apex, ignore):
                return False
        floor = self.lock_floor.pop(key, None)
        for t, apex in replacements:
            self._kill(t)
            self._add(u, m, apex)
            self._add(m, v, apex)
        if floor is not None:
            if self._has_edge(u, m):
                self.lock_floor[_ukey(u, m)] = floor
            if self._has_edge(m, v):
                self.lock_floor[_ukey(m, v)] = floor
        return True

    def recover(self, a: int, b: int, floor: float, steps: int = 0) -> None:
        """Make ``ab`` a mesh edge, splitting only edges the segment crosses."""
        if a == b or steps > 128:
            if steps > 128:
                self.misses += 1
            return
        if self._has_edge(a, b):
            # The chord is already an edge. A vertex on it would leave the two
            # half-edges and the chord as a zero-area boundary needle.
            on = self._nodes_on_edge(a, b)
            if on and self._split_edge_through(a, b, on[0]):
                self._lock(a, on[0], floor)
                self.recover(on[0], b, floor, steps + 1)
                return
            self._lock(a, b, floor)
            return
        hit = self._leaving(a, b)
        if hit is None:
            self.misses += 1
            return
        if hit[0] == "vertex":
            v = hit[1]
            if v == b:
                self._lock(a, b, floor)
                return
            self._lock(a, v, floor)
            self.recover(v, b, floor, steps + 1)
            return
        u, v, t = hit[1], hit[2], hit[3]
        nb = self._neighbor(t, u, v)
        w = self._apex(nb, u, v) if nb is not None else None
        if w is not None and not self._is_frozen(u, v) and self._can_flip(a, w, u, v) and self._flip(u, v):
            self.recover(a, b, floor, steps + 1)
            return
        pt = _seg_intersect(self.xs[a], self.ys[a], self.xs[b], self.ys[b], self.xs[u], self.ys[u], self.xs[v], self.ys[v])
        if pt is None:
            self.misses += 1
            return
        m = self._split_edge_at(u, v, pt[0], pt[1])
        if m < 0:
            self.misses += 1
            return
        if m == a or m == b:
            if m == b and self._has_edge(a, b):
                self._lock(a, b, floor)
            elif m != a:
                self.recover(m, b, floor, steps + 1)
            return
        if self._has_edge(a, m):
            self._lock(a, m, floor)
        self.recover(m, b, floor, steps + 1)

    def _longer_edge(self, u: int, v: int):
        """An edge of a triangle on ``uv`` that is strictly longer than ``uv``."""
        limit = self.dist(u, v) + 1.0e-8
        best = None
        best_l = limit
        for t in self.etris.get(_ukey(u, v), ()):
            if not self.alive[t]:
                continue
            a, b, c = self.tris[t]
            for p, q in ((a, b), (b, c), (c, a)):
                length = self.dist(p, q)
                if length > best_l:
                    best_l = length
                    best = (p, q)
        return best

    def lepp_bisect(self, u: int, v: int) -> bool:
        """Bisect ``uv``. Longer edges of its triangles are bisected first so the split conforms."""
        stack = [(int(u), int(v))]
        seen: dict[tuple[int, int], int] = {}
        did = False
        steps = 0
        while stack and steps < 64:
            steps += 1
            u, v = stack.pop()
            key = _ukey(u, v)
            seen[key] = seen.get(key, 0) + 1
            if not self._has_edge(u, v):
                continue
            if self._is_frozen(u, v):
                continue
            # A repeat means the propagation walked in a circle. Split this edge
            # directly; both neighbours are updated, so the mesh stays conforming.
            if seen[key] > 2:
                self.split_edge(u, v)
                did = True
                continue
            longer = self._longer_edge(u, v)
            if longer is not None:
                p, q = longer
                if self._is_frozen(p, q) or seen.get(_ukey(p, q), 0) > 2:
                    self.split_edge(u, v)
                    did = True
                    continue
                stack.append((u, v))
                stack.append((int(p), int(q)))
                continue
            self.split_edge(u, v)
            did = True
        if stack and self._has_edge(u, v) and not self._is_frozen(u, v):
            self.split_edge(u, v)
            did = True
        return did

    def _shape(self, t: int):
        a, b, c = self.tris[t]
        return _tri_shape(self.xs[a], self.ys[a], self.xs[b], self.ys[b], self.xs[c], self.ys[c])

    def _sharp_locked_corner(self, t: int, min_deg: float) -> bool:
        """True when the thin angle is the meeting of two constraint edges."""
        angles, _ratio = self._shape(t)
        i = int(np.argmin(angles))
        if angles[i] >= min_deg:
            return False
        verts = self.tris[t]
        v = verts[i]
        o1 = verts[(i + 1) % 3]
        o2 = verts[(i + 2) % 3]
        return _ukey(v, o1) in self.lock_floor and _ukey(v, o2) in self.lock_floor

    def edge_arrays(self):
        pairs = [key for key, lst in self.etris.items() if any(self.alive[t] for t in lst)]
        if not pairs:
            return np.zeros((0, 2), dtype=np.int64), np.zeros((0, 2)), np.zeros(0)
        idx = np.asarray(pairs, dtype=np.int64)
        p = np.column_stack([np.take(self.xs, idx[:, 0]), np.take(self.ys, idx[:, 0])])
        q = np.column_stack([np.take(self.xs, idx[:, 1]), np.take(self.ys, idx[:, 1])])
        lengths = np.hypot(p[:, 0] - q[:, 0], p[:, 1] - q[:, 1])
        return idx, 0.5 * (p + q), lengths

    def export(self):
        self._sanitize_manifold()
        keep = []
        for t, flag in enumerate(self.alive):
            if not flag:
                continue
            a, b, c = self.tris[t]
            if abs(self._orient(a, b, c)) <= 2.0 * MIN_TRI_AREA:
                continue
            keep.append((a, b, c))
        xy = np.column_stack([self.xs, self.ys]) if self.xs else np.zeros((0, 2))
        tris = np.asarray(keep, dtype=np.int64) if keep else np.zeros((0, 3), dtype=np.int64)
        return xy, tris


def _embed_polyline(mesh: _AdjMesh, coords, closed: bool, slide: bool = True) -> None:
    """Insert ``coords`` and force each consecutive pair to be a mesh edge."""
    pts = np.asarray(coords, dtype=float)
    if len(pts) < 2:
        return
    ids: list[int | None] = []
    for p in pts:
        vid = mesh.insert(float(p[0]), float(p[1]), slide=slide)
        if vid is None:
            ids.append(None)
            continue
        if ids and ids[-1] == vid:
            continue
        if ids and ids[-1] is not None:
            a = int(ids[-1])
            floor = SPLIT_RATIO * mesh.dist(a, vid)
            mesh.recover(a, vid, floor)
        ids.append(vid)
    if not closed or len(ids) < 3:
        return
    if ids[0] is None or ids[-1] is None or ids[0] == ids[-1]:
        return
    a = int(ids[-1])
    b = int(ids[0])
    mesh.recover(a, b, SPLIT_RATIO * mesh.dist(a, b))


def _grade_to_size(mesh: _AdjMesh, size_at, log=None, progress=None, progress_lo=0.0, progress_hi=0.0) -> bool:
    """Bisect every edge longer than ``SPLIT_RATIO`` times the size at its midpoint."""
    did = False
    budget = max(50000, 80 * max(mesh.n0, 1))
    progress = progress or (lambda _pct: None)
    span = progress_hi > progress_lo
    for pass_i in range(_GRADE_PASSES):
        if mesh.n_vert > mesh.n0 + budget:
            break
        idx, mids, lengths = mesh.edge_arrays()
        if len(idx) == 0:
            break
        sizes = size_at(mids)
        floors = np.array([mesh.lock_floor.get((int(a), int(b)), 0.0) for a, b in idx], dtype=float)
        limits = np.maximum(SPLIT_RATIO * sizes, floors)
        too = np.flatnonzero(lengths > limits + 1.0e-6)
        if len(too) == 0:
            break
        order = too[np.argsort(-lengths[too])]
        nsplit = 0
        for i in order:
            if mesh.n_vert > mesh.n0 + budget:
                break
            a, b = int(idx[i, 0]), int(idx[i, 1])
            if not mesh._has_edge(a, b) or mesh._is_frozen(a, b):
                continue
            if mesh.lepp_bisect(a, b):
                nsplit += 1
                did = True
        if nsplit == 0:
            break
        if log is not None and (pass_i == 0 or (pass_i + 1) % 4 == 0 or pass_i + 1 == _GRADE_PASSES):
            log(
                f"  SWF edge grading pass {pass_i + 1}/{_GRADE_PASSES}: "
                f"split {nsplit:,} edge(s), {mesh.n_vert:,} vertices"
            )
        if span:
            progress(progress_lo + (progress_hi - progress_lo) * (pass_i + 1) / _GRADE_PASSES)
    if span:
        progress(progress_hi)
    return did


def _collapse_short_free(mesh: _AdjMesh, limit: float = 16.0) -> bool:
    """Merge a short edge whose ends are not constraint samples."""
    did = False
    for key in list(mesh.etris.keys()):
        if not any(mesh.alive[t] for t in mesh.etris.get(key, ())):
            continue
        a, b = key
        if mesh.dist(a, b) > limit:
            continue
        if mesh._vertex_locked(a) or mesh._vertex_locked(b):
            continue
        v, s = (a, b) if a > b else (b, a)
        if v < mesh.n0 or mesh._boundary_vertex(v) or mesh._boundary_vertex(s):
            continue
        if mesh._collapse_onto(v, s):
            did = True
    return did


def _merge_feature_pair(mesh: _AdjMesh, on_feature: np.ndarray, a: int, b: int) -> bool:
    """Unlock and merge feature vertex ``a``/``b`` (higher index onto lower)."""
    if a == b or a >= len(on_feature) or b >= len(on_feature):
        return False
    if not (on_feature[a] and on_feature[b]):
        return False
    if mesh._boundary_vertex(a) or mesh._boundary_vertex(b):
        return False
    v, s = (a, b) if a > b else (b, a)
    saved = [(k, fl) for k, fl in list(mesh.lock_floor.items()) if v in k]
    for k, _fl in saved:
        mesh.lock_floor.pop(k, None)
    ok = mesh._collapse_onto(v, s)
    if not ok:
        ok = mesh._force_merge(v, s)
    if ok:
        on_feature[v] = False
        return True
    for k, fl in saved:
        mesh.lock_floor[k] = fl
    return False


def _collapse_short_feature(mesh: _AdjMesh, on_feature: np.ndarray, limit: float) -> bool:
    """Merge locked feature nodes that smooth/recovery packed closer than ``limit``.

    Model-boundary vertices are left alone. Densified crest/shore midpoints from
    repeated Delaunay edge recovery otherwise leave needle triangles. Uses both
    mesh edges and a spatial pair query so near-coincident samples that do not
    share an edge still merge.
    """
    if limit <= 0.0:
        return False
    if len(on_feature) < mesh.n_vert:
        on_feature = np.concatenate(
            [np.asarray(on_feature, dtype=bool), np.zeros(mesh.n_vert - len(on_feature), dtype=bool)]
        )
    did = False
    for key in list(mesh.etris.keys()):
        if not any(mesh.alive[t] for t in mesh.etris.get(key, ())):
            continue
        a, b = key
        if a >= len(on_feature) or b >= len(on_feature):
            continue
        if not (on_feature[a] and on_feature[b]):
            continue
        if mesh.dist(a, b) > limit:
            continue
        if _merge_feature_pair(mesh, on_feature, a, b):
            did = True
    ids = np.flatnonzero(on_feature[: mesh.n_vert])
    if len(ids) >= 2:
        pts = np.column_stack([np.take(mesh.xs, ids), np.take(mesh.ys, ids)])
        for i, j in cKDTree(pts).query_pairs(r=float(limit)):
            a, b = int(ids[int(i)]), int(ids[int(j)])
            if _merge_feature_pair(mesh, on_feature, a, b):
                did = True
    return did


def _lock_feature_edges(mesh: _AdjMesh, on_feature: np.ndarray) -> None:
    """Freeze edges whose ends both lie on a shore/crest/stream polyline."""
    if len(on_feature) < mesh.n_vert:
        on_feature = np.concatenate(
            [np.asarray(on_feature, dtype=bool), np.zeros(mesh.n_vert - len(on_feature), dtype=bool)]
        )
    for key in list(mesh.etris.keys()):
        if not any(mesh.alive[t] for t in mesh.etris.get(key, ())):
            continue
        a, b = key
        if a >= len(on_feature) or b >= len(on_feature):
            continue
        if not (on_feature[a] and on_feature[b]):
            continue
        if key not in mesh.lock_floor:
            mesh.lock_floor[key] = mesh.dist(a, b)


def _absorb_locked(mesh: _AdjMesh, skip: np.ndarray | None = None) -> bool:
    """Pull grading vertices that landed beside a sample onto that sample.

    Vertices marked in ``skip`` are not targets. Lake-shore samples are skipped
    so nodes generated around a lake are not snapped onto the shore.
    """
    did = False
    for _ in range(8):
        moved = False
        for s in range(mesh.n_vert):
            if skip is not None and s < len(skip) and bool(skip[s]):
                continue
            if not mesh._vertex_locked(s):
                continue
            if mesh._absorb_nearby(s):
                moved = True
                did = True
        if not moved:
            break
    return did


def _repair_skinny(mesh: _AdjMesh, min_deg: float = MIN_ANGLE_DEG, max_ratio: float = 4.0) -> bool:
    """Flip a non-constraint edge when that raises the smaller angle of the two triangles.

    Longest-edge bisection cannot open the apex of a needle, and repeating it
    fills the mesh with smaller copies of that needle. A flip of the edge
    opposite the apex rewires only the quad.
    """
    did = False
    for _ in range(_REPAIR_PASSES):
        flipped = 0
        for key in list(mesh.etris.keys()):
            ts = [t for t in mesh.etris.get(key, ()) if t < len(mesh.alive) and mesh.alive[t]]
            if len(ts) != 2:
                continue
            u, v = key
            a = mesh._apex(ts[0], u, v)
            w = mesh._apex(ts[1], u, v)
            old_a, old_r1 = mesh._shape(ts[0])
            old_b, old_r2 = mesh._shape(ts[1])
            old_ang = min(float(min(old_a)), float(min(old_b)))
            old_ratio = max(old_r1, old_r2)
            if old_ang >= min_deg and old_ratio <= max_ratio:
                continue
            if key in mesh.lock_floor:
                continue
            if mesh._sharp_locked_corner(ts[0], min_deg) or mesh._sharp_locked_corner(ts[1], min_deg):
                continue
            if not mesh._can_flip(a, w, u, v):
                continue
            new1, new_r1 = _tri_shape(mesh.xs[a], mesh.ys[a], mesh.xs[u], mesh.ys[u], mesh.xs[w], mesh.ys[w])
            new2, new_r2 = _tri_shape(mesh.xs[a], mesh.ys[a], mesh.xs[w], mesh.ys[w], mesh.xs[v], mesh.ys[v])
            new_ang = min(float(min(new1)), float(min(new2)))
            new_ratio = max(new_r1, new_r2)
            if new_ang <= old_ang + 0.2:
                continue
            if new_ratio > max(old_ratio, max_ratio) + 0.05 and new_ratio > old_ratio:
                continue
            if mesh._flip(u, v):
                flipped += 1
                did = True
        if flipped == 0:
            break
    return did


def _collect_swf_features(lakes, lines, lake_h, dam_h, stream_h, h_reg, edge_h=None):
    """Shore / crest / stream sample chains and crest metadata for SWF remesh."""
    crests: list[dict] = []
    crest_lines: list[LineString] = []
    shore_chains: list[np.ndarray] = []
    lake_geoms: list[Polygon] = []
    for lake in lakes:
        for poly in _polygon_parts(lake.get("polygon")):
            local_crests: list[LineString] = []
            for dam in lake.get("dams") or []:
                if float(poly.distance(Point(dam["xy"]))) > 80.0:
                    continue
                chain = straight_shore(poly, dam["xy"])
                if chain is None or len(chain) < 2:
                    continue
                line = LineString(chain)
                local_crests.append(line)
                crest_lines.append(line)
                samples = _resample(line, dam_h)
                crests.append({"name": dam["name"], "crest_xy": [[float(x), float(y)] for x, y in samples]})
            lake_geoms.append(poly)
            shore_h = shore_target_m(lake_h, edge_h)
            for chain in shoreline_chains(poly, shore_h, dam_h, [ln.coords for ln in local_crests]):
                shore_chains.append(chain)

    stream_chains: list[np.ndarray] = []
    if grade_width(stream_h, h_reg) > 0.0:
        for coords in lines:
            samples = _resample_span(coords, stream_h)
            if len(samples) >= 2:
                stream_chains.append(samples)
    # An inventory crest is already part of the shore ring at dam_h (see shoreline_chains).
    # Do not also constrain that face as an open chain: a second, slightly offset sample
    # set forces a ladder of sub-metre edges and fan needles along the dam face.
    # A digitized manual crest is a different line; refine_lakes adds it as its own chain.
    features: list[tuple[np.ndarray, bool]] = [(c, True) for c in shore_chains] + [
        (c, False) for c in stream_chains
    ]
    return crests, features, lake_geoms, crest_lines, stream_chains


def _domain_polygon(xy: np.ndarray, ring_ids: list[list[int]]):
    """Polygon (with holes) from boundary ring node indices."""
    if not ring_ids:
        return Polygon()
    try:
        poly = shapely.Polygon(xy[ring_ids[0]])
        for hole in ring_ids[1:]:
            poly = poly.difference(shapely.Polygon(xy[hole]))
        if not poly.is_valid:
            poly = shapely.make_valid(poly)
        return poly
    except Exception:
        return Polygon()


def _independent_swf_mesh(
    gwf_xy,
    gwf_tris,
    features,
    lake_geoms,
    crest_lines,
    stream_chains,
    lake_h,
    dam_h,
    stream_h,
    h_reg,
    log=None,
    progress=None,
    edge_h=None,
    extra_fixed=None,
    dam_polylines=None,
) -> Mesh:
    """Delaunay mesh: boundary + feature constraints; free nodes from the size field."""
    progress = progress or (lambda _pct: None)
    log = log or (lambda _msg: None)
    gwf_xy = np.asarray(gwf_xy, dtype=float)
    gwf_tris = np.asarray(gwf_tris, dtype=np.int64)
    boundary_rings = _boundary_rings(gwf_xy, gwf_tris)
    if not boundary_rings:
        raise ValueError("SWF remesh: regional mesh has no boundary ring")

    chunks: list[np.ndarray] = []
    rings: list[list[int]] = []
    for ring in boundary_rings:
        ids = [int(i) for i in ring]
        if len(ids) >= 2 and ids[0] == ids[-1]:
            ids = ids[:-1]
        if len(ids) < 3:
            continue
        start = sum(len(c) for c in chunks)
        chunks.append(gwf_xy[np.asarray(ids, dtype=np.int64)])
        rings.append(list(range(start, start + len(ids))))
    if not rings or not chunks:
        raise ValueError("SWF remesh: could not build boundary rings")
    xy = np.vstack(chunks)
    user_ids: list[int] = []
    if extra_fixed is not None and len(extra_fixed):
        before = len(xy)
        xy, added = _append_samples(xy, np.asarray(extra_fixed, dtype=float)[:, :2], 1.0, xy, list(range(len(xy))))
        user_ids = [i for i in added if i >= before]

    feature_rings: list[list[int]] = []
    feature_chains: list[tuple[list[int], int]] = []
    dam_keys = {_polyline_key(p) for p in (dam_polylines or [])}
    for coords, closed in features:
        arr = np.asarray(coords, dtype=float)
        if arr.ndim != 2 or len(arr) < 2:
            continue
        snap_ids = list(range(len(xy)))
        xy, ids = _append_samples(xy, arr[:, :2], 1.0, xy, snap_ids)
        # Drop consecutive duplicates after snapping.
        dedup: list[int] = []
        for i in ids:
            if not dedup or dedup[-1] != i:
                dedup.append(int(i))
        if closed and len(dedup) >= 3:
            feature_rings.append(dedup)
        elif (not closed) and len(dedup) >= 2:
            # Manual crest chains stay at level 0 so a recovered midpoint is not a stream node.
            chain_level = 0 if _polyline_key(arr[:, :2]) in dam_keys else 1
            feature_chains.append((dedup, chain_level))

    n_fixed = len(xy)
    polygon = _domain_polygon(xy, rings)
    if polygon.is_empty:
        raise ValueError("SWF remesh: empty domain polygon")
    progress(30)

    lake_polys = [(poly, None) for poly in lake_geoms]
    stream_lines = [LineString(c) for c in stream_chains if len(c) >= 2]
    shore_h = shore_target_m(lake_h, edge_h)
    log("  SWF size-field fill (one spacing, graded with distance)…")
    groups = _fill_groups(
        lake_polys,
        crest_lines,
        stream_lines,
        polygon,
        lake_h,
        dam_h,
        stream_h,
        h_reg,
        edge_h=shore_h,
    )
    constraint_parts = []
    for coords, _closed in features:
        arr = np.asarray(coords, dtype=float)
        if arr.ndim == 2 and len(arr) >= 2:
            constraint_parts.append(LineString(arr[:, :2]))
    constraints = _as_lines(constraint_parts)
    free_xy = _accept_groups(groups, xy, polygon, polygon.boundary, constraints, h_reg)
    progress(50)
    log(f"  SWF nodes: {n_fixed:,} fixed + {len(free_xy):,} free fill")

    if len(free_xy):
        xy = np.vstack([xy, np.asarray(free_xy, dtype=float)])
    fixed = np.zeros(len(xy), dtype=bool)
    fixed[:n_fixed] = True
    source = np.full(len(xy), SOURCES.index("interior"), np.int8)
    source[:n_fixed] = SOURCES.index("boundary")
    shore_nodes, stream_nodes, dam_nodes = _feature_node_masks(xy, features, dam_polylines)
    source[shore_nodes | dam_nodes] = SOURCES.index("user")
    source[stream_nodes] = SOURCES.index("stream")
    if user_ids:
        source[np.asarray(user_ids, dtype=int)] = SOURCES.index("user")
    fixed = fixed | shore_nodes | stream_nodes | dam_nodes
    level = np.zeros(len(xy), np.int8)
    level[stream_nodes] = 1
    work = Mesh(
        xy=np.ascontiguousarray(xy, dtype=np.float64),
        fixed=np.asarray(fixed, dtype=bool),
        source=np.asarray(source, dtype=np.int8),
        triangles=np.zeros((0, 3), dtype=np.int64),
        level=level,
    )
    all_rings = rings + feature_rings
    spacing = float(min(lake_h, dam_h, stream_h, shore_h, h_reg))
    progress(55)
    log("  SWF constrained Delaunay (boundary + shore/crest/stream only)…")
    work, warnings = triangulate(
        work,
        all_rings,
        polygon,
        spacing,
        log=log,
        chains=feature_chains,
        progress=progress,
        progress_lo=55.0,
        progress_hi=65.0,
    )
    for msg in warnings:
        log(f"  WARNING: {msg}")
    progress(65)
    return work


def _splice_graded(xy, tris, lakes, lines, lake_h, dam_h, stream_h, h_reg, log=None, progress=None):
    """Legacy in-place GWF subdivision (kept for reference; refine_lakes uses independent remesh)."""
    progress = progress or (lambda _pct: None)
    crests, features, lake_geoms, crest_lines, stream_chains = _collect_swf_features(
        lakes, lines, lake_h, dam_h, stream_h, h_reg
    )
    shore_chains = [c for c, closed in features if closed]
    if not shore_chains and not stream_chains:
        locked = _boundary_vertex_mask(xy, tris)
        progress(65)
        return xy, tris, crests, 0, None, locked, features

    mesh = _AdjMesh(xy, tris)
    n0 = mesh.n_vert
    size_at = _make_size_fn(crest_lines, lake_geoms, stream_chains, dam_h, lake_h, stream_h, h_reg)
    if log is not None:
        log(
            f"  SWF edge grading: {len(lake_geoms)} lake(s), {len(shore_chains)} shore chain(s), "
            f"{len(stream_chains)} stream chain(s)…"
        )
    progress(20)
    _grade_to_size(mesh, size_at, log=log, progress=progress, progress_lo=20.0, progress_hi=45.0)
    if shore_chains and log is not None:
        log(f"  Embedding {len(shore_chains)} shore constraint chain(s)…")
    progress(46)
    for i, chain in enumerate(shore_chains, start=1):
        if log is not None and (i == 1 or i == len(shore_chains) or i % 5 == 0):
            log(f"  Embedding shore chain {i}/{len(shore_chains)}…")
        _embed_polyline(mesh, chain, closed=True)
        if shore_chains:
            progress(46.0 + 8.0 * i / len(shore_chains))
    if stream_chains and log is not None:
        log(f"  Embedding {len(stream_chains)} stream constraint chain(s)…")
    progress(55)
    for i, chain in enumerate(stream_chains, start=1):
        if log is not None and (i == 1 or i == len(stream_chains) or i % 10 == 0):
            log(f"  Embedding stream chain {i}/{len(stream_chains)}…")
        _embed_polyline(mesh, chain, closed=False)
        if stream_chains:
            progress(55.0 + 7.0 * i / len(stream_chains))
    if log is not None:
        log("  Absorbing vertices onto shore/crest/stream samples…")
    progress(63)
    _absorb_locked(mesh)
    for round_i in range(4):
        if log is not None:
            log(f"  SWF repair round {round_i + 1}/4 (grade, absorb, flip skinny, collapse)…")
        progress(64.0 + round_i)
        grew = _grade_to_size(mesh, size_at, log=log)
        absorbed = _absorb_locked(mesh)
        repaired = _repair_skinny(mesh)
        collapsed = _collapse_short_free(mesh)
        if not grew and not absorbed and not repaired and not collapsed:
            break
    progress(68)
    locked = np.zeros(mesh.n_vert, dtype=bool)
    for a, b in mesh.lock_floor:
        if 0 <= a < mesh.n_vert:
            locked[a] = True
        if 0 <= b < mesh.n_vert:
            locked[b] = True
    for i in range(mesh.n_vert):
        if mesh._boundary_vertex(i):
            locked[i] = True
    out_xy, out_tris = mesh.export()
    out_xy, out_tris, locked = _compact(out_xy, out_tris, locked)
    n_inserted = int(mesh.n_vert - n0)
    if len(out_tris) == 0:
        return out_xy, out_tris, crests, n_inserted, None, locked, features
    angs = _triangle_min_angles(out_xy, out_tris)
    min_angle = float(np.min(angs)) if len(angs) else None
    return out_xy, out_tris, crests, n_inserted, min_angle, locked, features


def straight_shore(lake: Polygon, dam_xy: tuple[float, float]) -> np.ndarray | None:
    """Shore vertices of the straight face nearest the dam, including adjoining pieces."""
    ring = np.asarray(lake.exterior.coords, dtype=float)
    if len(ring) < 4:
        return None
    if np.allclose(ring[0], ring[-1]):
        ring = ring[:-1]
    nseg = len(ring)
    if nseg < 3:
        return None
    mid = 0.5 * (ring + np.roll(ring, -1, axis=0))
    dm = np.hypot(mid[:, 0] - dam_xy[0], mid[:, 1] - dam_xy[1])
    near = np.where(dm <= CREST_SEARCH_M)[0]
    if len(near) == 0:
        near = np.array([int(np.argmin(dm))])
    seg = ring[(near + 1) % nseg] - ring[near]
    length = np.hypot(seg[:, 0], seg[:, 1])
    i0 = int(near[int(np.argmax(length))])
    axis = seg[int(np.where(near == i0)[0][0])]
    norm = float(np.hypot(axis[0], axis[1]))
    if norm < 1.0e-6:
        return None
    axis = axis / norm

    def walk(step: int) -> list[int]:
        nodes = []
        i = i0
        for _ in range(nseg):
            nxt = (i + step) % nseg
            a = ring[nxt]
            b = ring[(nxt + 1) % nseg]
            vec = b - a if step > 0 else a - b
            if _angle_deg(axis if step > 0 else -axis, vec) > CREST_ANGLE_DEG:
                break
            i = nxt
            nodes.append((i + 1) % nseg if step > 0 else i)
        return nodes

    forward = walk(1)
    back = walk(-1)
    # Vertex order along the shore: back (reversed) + segment i0 + forward
    start = (i0 - len(back)) % nseg
    count = len(back) + 1 + len(forward) + 1
    idxs = [(start + k) % nseg for k in range(count)]
    # unique preserving order
    seen = set()
    ordered = []
    for i in idxs:
        if i not in seen:
            seen.add(i)
            ordered.append(i)
    if len(ordered) < 2:
        return None
    return ring[ordered]


def shoreline_chains(lake: Polygon, lake_h: float, dam_h: float, crests) -> list[np.ndarray]:
    """Closed shoreline rings. The dam face is sampled at ``dam_h``; the rest of the shore at ``lake_h``."""
    rings = [np.asarray(lake.exterior.coords, dtype=float)]
    rings.extend(np.asarray(hole.coords, dtype=float) for hole in lake.interiors)
    crest_pts = [np.asarray(c, dtype=float) for c in crests if len(np.asarray(c)) >= 2]
    out = []
    for i, ring in enumerate(rings):
        chain = _constrained_ring(ring, lake_h, dam_h, crest_pts if i == 0 else [])
        if len(chain) >= 3:
            out.append(chain)
    return out


def _constrained_ring(coords, lake_h: float, dam_h: float, crests: list[np.ndarray]) -> np.ndarray:
    ring = np.asarray(coords, dtype=float)
    if len(ring) >= 2 and np.allclose(ring[0], ring[-1]):
        ring = ring[:-1]
    n = len(ring)
    if n < 3:
        return np.zeros((0, 2))
    on = np.zeros(n, dtype=bool)
    if crests:
        tree = cKDTree(ring)
        for crest in crests:
            dist, idx = tree.query(np.asarray(crest, dtype=float), k=1)
            dist = np.atleast_1d(dist)
            idx = np.atleast_1d(idx)
            on[idx[dist < 1.0]] = True
    if not np.any(on):
        return _resample_span(np.vstack([ring, ring[:1]]), lake_h)[:-1]

    if on[0] == on[-1]:
        changes = np.flatnonzero(on != np.roll(on, 1))
        start = int(changes[0]) if len(changes) else 0
    else:
        start = 0
    order = [(start + k) % n for k in range(n)]
    runs: list[tuple[bool, list[int]]] = []
    flag = bool(on[order[0]])
    group = [order[0]]
    for i in order[1:]:
        if bool(on[i]) == flag:
            group.append(i)
        else:
            runs.append((flag, group))
            flag = bool(on[i])
            group = [i]
    runs.append((flag, group))

    pieces = []
    for r, (is_crest, group) in enumerate(runs):
        nxt = runs[(r + 1) % len(runs)][1][0]
        samples = _resample_span(ring[group + [nxt]], dam_h if is_crest else lake_h)
        if len(samples) >= 2:
            pieces.append(samples[:-1])
    if not pieces:
        return np.zeros((0, 2))
    chain = np.vstack(pieces)
    if len(chain) >= 2 and np.allclose(chain[0], chain[-1]):
        chain = chain[:-1]
    return chain


def _resample_span(points, spacing: float) -> np.ndarray:
    """Open polyline samples, including both endpoints."""
    pts = np.asarray(points, dtype=float)
    if len(pts) == 0:
        return pts.reshape(0, 2)
    if len(pts) == 1:
        return pts
    line = LineString(pts)
    length = float(line.length)
    if length < 1.0e-6:
        return pts[:1]
    n = max(1, int(round(length / max(spacing, 1.0e-6))))
    dist = np.linspace(0.0, length, n + 1)
    return np.array([line.interpolate(float(s)).coords[0] for s in dist], dtype=float)


def _polygonal(geom):
    geom = shapely.make_valid(geom)
    if geom.is_empty:
        return Polygon()
    if geom.geom_type in ("Polygon", "MultiPolygon"):
        return geom
    if geom.geom_type == "GeometryCollection":
        parts = [g for g in geom.geoms if g.geom_type in ("Polygon", "MultiPolygon") and not g.is_empty]
        if not parts:
            return Polygon()
        return shapely.union_all(parts)
    return Polygon()


def _append_samples(xy, samples, tol: float, snap_xy, snap_ids) -> tuple[np.ndarray, list[int]]:
    """Add ``samples`` to ``xy``, reusing a nearby snap node instead of a duplicate."""
    samples = np.asarray(samples, dtype=float)
    if len(samples) == 0:
        return xy, []
    tree = cKDTree(snap_xy) if snap_xy is not None and len(snap_xy) and tol > 0.0 else None
    ids: list[int] = []
    extra = []
    for p in samples:
        if tree is not None:
            dist, j = tree.query(p, k=1)
            if float(dist) <= tol:
                ids.append(int(snap_ids[int(j)]))
                continue
        ids.append(-1 - len(extra))
        extra.append(p)
    base = len(xy)
    if extra:
        xy = np.vstack([xy, np.asarray(extra, dtype=float)])
    resolved = [base + (-1 - i) if i < 0 else i for i in ids]
    return xy, resolved


def _link_edges(ids: list[int], closed: bool) -> list[tuple[int, int]]:
    if len(ids) < 2:
        return []
    seq = list(ids)
    pairs = zip(seq, seq[1:] + seq[:1]) if closed else zip(seq, seq[1:])
    return [(int(a), int(b)) for a, b in pairs if a != b]


def _polygon_lines(geom) -> list[LineString]:
    if isinstance(geom, Polygon):
        polys = [geom]
    elif isinstance(geom, MultiPolygon):
        polys = [g for g in geom.geoms if isinstance(g, Polygon)]
    else:
        return []
    lines = []
    for poly in polys:
        if len(poly.exterior.coords) >= 2:
            lines.append(LineString(poly.exterior.coords))
        for hole in poly.interiors:
            if len(hole.coords) >= 2:
                lines.append(LineString(hole.coords))
    return lines


def _sample_distances(length: float, spacing: float, stagger: float, closed: bool) -> np.ndarray:
    if length <= 1.0e-6 or spacing <= 0.0:
        return np.zeros(0)
    if closed:
        n = max(1, int(round(length / spacing)))
        return (np.arange(n, dtype=float) * (length / n) + stagger) % length
    if length <= spacing:
        return np.array([0.5 * length])
    start = 0.5 * spacing + (stagger % spacing)
    stop = length - 0.25 * spacing
    if start >= stop:
        return np.array([0.5 * length])
    return np.arange(start, stop, spacing)


def _offset_samples(line: LineString, spacing: float, radius: float, stagger: float) -> np.ndarray:
    """Points on both sides of ``line`` at ``radius``, spaced along the line."""
    length = float(line.length)
    closed = len(line.coords) >= 2 and np.allclose(line.coords[0], line.coords[-1], atol=1.0e-6)
    dist = _sample_distances(length, spacing, stagger, closed)
    if len(dist) == 0 or radius <= 0.0:
        return np.zeros((0, 2))
    eps = min(spacing * 0.25, max(length * 0.01, 1.0e-3))
    pts = []
    for s in dist:
        s = float(s)
        s0 = s - eps
        s1 = s + eps
        if closed:
            if s0 < 0.0:
                s0 += length
            if s1 > length:
                s1 -= length
        else:
            s0 = max(0.0, s0)
            s1 = min(length, s1)
        a = np.asarray(line.interpolate(s0).coords[0], dtype=float)
        b = np.asarray(line.interpolate(s1).coords[0], dtype=float)
        tangent = b - a
        norm = float(np.hypot(tangent[0], tangent[1]))
        if norm < 1.0e-8:
            continue
        normal = np.array([-tangent[1], tangent[0]]) / norm
        c = np.asarray(line.interpolate(s).coords[0], dtype=float)
        pts.append(c + radius * normal)
        pts.append(c - radius * normal)
    if not pts:
        return np.zeros((0, 2))
    return np.asarray(pts, dtype=float)


def _in_ring(pts, geom, d0: float, d1: float, h: float) -> np.ndarray:
    if len(pts) == 0:
        return np.zeros(0, dtype=bool)
    located = shapely.points(pts[:, 0], pts[:, 1])
    dist = np.asarray(shapely.distance(located, geom), dtype=float)
    mask = (dist >= d0 - 0.15 * h) & (dist <= d1 + 0.15 * h)
    mask &= ~np.asarray(shapely.contains(geom, located), dtype=bool)
    return mask


def _ring_points(geom, lines: list[LineString], h_fine: float, h_reg: float) -> list[tuple[float, np.ndarray]]:
    batches = []
    for i, (d0, d1, h) in enumerate(grade_rings(h_fine, h_reg)):
        radius = 0.5 * (d0 + d1)
        stagger = 0.5 * h if i % 2 else 0.0
        chunks = []
        for line in lines:
            raw = _offset_samples(line, h, radius, stagger)
            if len(raw) == 0:
                continue
            raw = raw[_in_ring(raw, geom, d0, d1, h)]
            if len(raw):
                chunks.append(raw)
        if chunks:
            batches.append((h, np.vstack(chunks)))
    return batches


def _hex_in(geom, h: float, origin: tuple[float, float] | None = None) -> np.ndarray:
    """Hexagonal lattice of spacing ``h`` clipped to ``geom``.

    ``origin`` anchors every spacing to one point (the model centroid) instead
    of each feature polygon's own centroid.
    """
    if geom is None or geom.is_empty or h <= 0.0:
        return np.zeros((0, 2))
    xmin, ymin, xmax, ymax = geom.bounds
    if origin is None:
        c = geom.centroid
        ox, oy = float(c.x), float(c.y)
    else:
        ox, oy = float(origin[0]), float(origin[1])
    dy = h * math.sqrt(3.0) / 2.0
    j0 = math.floor((ymin - oy) / dy) - 1
    j1 = math.ceil((ymax - oy) / dy) + 1
    i0 = math.floor((xmin - ox) / h) - 1
    i1 = math.ceil((xmax - ox) / h) + 1
    if j1 < j0 or i1 < i0:
        return np.zeros((0, 2))
    jj, ii = np.mgrid[j0 : j1 + 1, i0 : i1 + 1]
    x = ox + (ii + 0.5 * (jj % 2)) * h
    y = oy + jj * dy
    pts = np.column_stack([x.ravel(), y.ravel()])
    mask = np.asarray(shapely.contains_xy(geom, pts[:, 0], pts[:, 1]), dtype=bool)
    return pts[mask]


def _drop_covered(pts: np.ndarray, cover) -> np.ndarray:
    if cover is None or cover.is_empty or len(pts) == 0:
        return pts
    covered = np.asarray(shapely.covers(cover, shapely.points(pts[:, 0], pts[:, 1])), dtype=bool)
    return pts[~covered]


def _polygon_parts(geom) -> list[Polygon]:
    if geom is None or geom.is_empty:
        return []
    geom = _polygonal(geom)
    if isinstance(geom, Polygon):
        return [geom]
    if isinstance(geom, MultiPolygon):
        return [g for g in geom.geoms if isinstance(g, Polygon) and not g.is_empty]
    return []


def _surrounding_spacing(pts: np.ndarray, lake_polys, lake_h: float, h_reg: float) -> np.ndarray:
    """Spacing the lake fill and the shore grade already use at each point.

    Inside the lake, and in the shore ring that is still the lake size, this is
    ``lake_h``. Farther out it is the shore-ring spacing, and it never exceeds
    ``h_reg``.
    """
    target = np.full(len(pts), float(h_reg), dtype=float)
    if len(pts) == 0:
        return target
    located = shapely.points(pts[:, 0], pts[:, 1])
    inside = np.zeros(len(pts), dtype=bool)
    dist = np.full(len(pts), np.inf, dtype=float)
    for poly, _local in lake_polys:
        inside |= np.asarray(shapely.contains(poly, located), dtype=bool)
        dist = np.minimum(dist, np.asarray(shapely.distance(located, poly), dtype=float))
    lake_cap = min(float(lake_h), float(h_reg))
    target[inside] = lake_cap
    rings = grade_rings(lake_h, h_reg)
    outside = ~inside
    if not rings:
        near = outside & (dist <= max(float(lake_h), DAM_BAND_HALF_M))
        target[near] = lake_cap
        return target
    for d0, d1, h in rings:
        sel = outside & (dist >= d0) & (dist <= d1)
        target[sel] = min(float(h), float(h_reg))
    return target


def _dam_grade_groups(crest_lines, lake_polys, band, dam_h: float, lake_h: float, h_reg: float):
    """Rings outside the flat dam band, growing from the dam size to the mesh around them.

    The band stays at ``dam_h``. Each following ring is one spacing thick and
    ``GRADE_RATIO`` coarser, taken from the same ``grade_rings`` / ``_ring_points``
    schedule as the shore. A ring is kept only where it is still at least as fine
    as that surrounding spacing: the lake size on the water, the shore grade on land.
    """
    h0 = _dam_ring_start(dam_h, h_reg)
    if grade_width(h0, h_reg) <= 0.0:
        return []
    groups: list[tuple[float, np.ndarray]] = []
    for line in crest_lines:
        core = line.buffer(DAM_BAND_HALF_M)
        if core.is_empty:
            continue
        for h, pts in _ring_points(core, _polygon_lines(core), h0, h_reg):
            if len(pts) == 0:
                continue
            pts = _drop_covered(pts, band)
            if len(pts) == 0:
                continue
            limit = _surrounding_spacing(pts, lake_polys, lake_h, h_reg)
            pts = pts[float(h) <= limit + 1.0e-6]
            if len(pts):
                groups.append((float(h), pts))
    return groups


def _feature_size(pts, lakes, crests, streams, lake_h, shore_h, dam_h, stream_h, h_reg) -> np.ndarray:
    """Finest 1.5-ring spacing at each point.

    Distance to a lake is 0 inside it, so the interior stays at ``lake_h``.
    The shore schedule applies outside the lake, streams along their line, and
    a dam crest is ``dam_h`` inside the flat band then one grade coarser just
    outside it. Past every schedule the size is ``h_reg``.
    """
    out = np.full(len(pts), float(h_reg), dtype=float)
    if len(pts) == 0:
        return out
    located = shapely.points(pts[:, 0], pts[:, 1])
    if lakes:
        geom = lakes[0] if len(lakes) == 1 else shapely.union_all(lakes)
        inside = np.asarray(shapely.contains(geom, located), dtype=bool)
        dist = np.asarray(shapely.distance(located, geom), dtype=float)
        out[inside] = np.minimum(out[inside], min(float(lake_h), float(h_reg)))
        rings = grade_rings(float(shore_h), float(h_reg))
        if rings:
            shore = _spacing_from_rings(dist, rings, float(h_reg))
            outside = ~inside
            out[outside] = np.minimum(out[outside], shore[outside])
    if streams:
        geom = streams[0] if len(streams) == 1 else shapely.union_all(streams)
        rings = grade_rings(float(stream_h), float(h_reg))
        if rings:
            dist = np.asarray(shapely.distance(located, geom), dtype=float)
            np.minimum(out, _spacing_from_rings(dist, rings, float(h_reg)), out=out)
    if crests:
        geom = crests[0] if len(crests) == 1 else shapely.union_all(crests)
        dist = np.asarray(shapely.distance(located, geom), dtype=float)
        band = dist <= float(DAM_BAND_HALF_M) + 1.0e-6
        out[band] = np.minimum(out[band], min(float(dam_h), float(h_reg)))
        rings = grade_rings(_dam_ring_start(dam_h, h_reg), float(h_reg))
        if rings:
            dist_out = np.maximum(0.0, dist - float(DAM_BAND_HALF_M))
            graded = _spacing_from_rings(dist_out, rings, float(h_reg))
            outside = ~band
            out[outside] = np.minimum(out[outside], graded[outside])
    return out


def _finest_spacing(lakes, crests, streams, lake_h, shore_h, dam_h, stream_h, h_reg) -> float:
    """Smallest feature spacing that is still finer than the regional edge."""
    cap = float(h_reg) * (1.0 - 1.0e-9)
    vals: list[float] = []
    if lakes:
        if float(lake_h) < cap:
            vals.append(float(lake_h))
        if float(shore_h) < cap and grade_rings(shore_h, h_reg):
            vals.append(float(shore_h))
    if streams and float(stream_h) < cap and grade_rings(stream_h, h_reg):
        vals.append(float(stream_h))
    if crests and float(dam_h) < cap:
        vals.append(float(dam_h))
    return min(vals) if vals else float(h_reg)


def _graded_zone(cavity, lakes, crests, streams, lake_h, shore_h, dam_h, stream_h, h_reg):
    """Where the size field is finer than ``h_reg``, plus the outer ring at ``h_reg``."""
    parts = []

    def _add(geom, radius: float) -> None:
        if geom is None or geom.is_empty:
            return
        parts.append(geom.buffer(float(radius)) if radius > 0.0 else geom)

    if lakes:
        geom = lakes[0] if len(lakes) == 1 else shapely.union_all(lakes)
        radius = max(grade_width(float(shore_h), float(h_reg)), grade_width(float(lake_h), float(h_reg)))
        if radius > 0.0 or min(float(lake_h), float(shore_h)) < float(h_reg) * (1.0 - 1.0e-9):
            _add(geom, radius)
    if streams and grade_width(float(stream_h), float(h_reg)) > 0.0:
        geom = streams[0] if len(streams) == 1 else shapely.union_all(streams)
        _add(geom, grade_width(float(stream_h), float(h_reg)))
    if crests and float(dam_h) < float(h_reg) * (1.0 - 1.0e-9):
        geom = crests[0] if len(crests) == 1 else shapely.union_all(crests)
        _add(geom, max(_dam_grade_reach(dam_h, h_reg), DAM_BAND_HALF_M))
    if not parts:
        return Polygon()
    zone = parts[0] if len(parts) == 1 else shapely.union_all(parts)
    if not zone.is_valid:
        zone = shapely.make_valid(zone)
    zone = shapely.intersection(zone, cavity)
    if zone.is_empty:
        return Polygon()
    if not zone.is_valid:
        zone = shapely.make_valid(zone)
    return zone


def _fill_groups(
    lake_polys,
    crest_lines,
    stream_lines,
    cavity,
    lake_h,
    dam_h,
    stream_h,
    h_reg,
    edge_h=None,
):
    """Point batches ``(spacing, xy)`` from one size field, fine to coarse.

    Spacing at a point is the finest ``grade_rings`` schedule of the lakes
    (0 inside, so the interior stays at the lake size), streams and dam crests.
    Candidates inside the graded buffer are one hex lattice at the finest
    spacing, including the outer ring where that schedule has already reached
    ``h_reg``. The regional hex covers the rest of the cavity at ``h_reg`` and
    is not cut off at ``shore_w`` / ``stream_w``. ``_accept_groups`` then keeps
    a point only when it is about one local spacing from fill points already
    kept, so the outer ring and the regional mesh meet at nearly ``h_reg``.
    """
    shore_h = shore_target_m(lake_h, edge_h)
    lakes = [poly for poly, _local in lake_polys if poly is not None and not poly.is_empty]
    crests = [ln for ln in (crest_lines or []) if ln is not None and not ln.is_empty]
    streams = [ln for ln in (stream_lines or []) if ln is not None and not ln.is_empty]
    origin_pt = cavity.centroid
    origin = (float(origin_pt.x), float(origin_pt.y))
    groups: list[tuple[float, np.ndarray]] = []

    h_fine = _finest_spacing(lakes, crests, streams, lake_h, shore_h, dam_h, stream_h, h_reg)
    zone = _graded_zone(cavity, lakes, crests, streams, lake_h, shore_h, dam_h, stream_h, h_reg)
    if h_fine < float(h_reg) * (1.0 - 1.0e-9) and not zone.is_empty:
        fine = _hex_in(zone, h_fine, origin)
        if len(fine):
            sized = _feature_size(fine, lakes, crests, streams, lake_h, shore_h, dam_h, stream_h, h_reg)
            # Bin by the ring spacing. The outer ring is already ``h_reg`` and is
            # included, so it is thinned with the same rule as the regional hex.
            rounded = np.round(sized, 6)
            for key in np.unique(rounded):
                sel = rounded == key
                if np.any(sel):
                    groups.append((float(key), fine[sel]))

    regional = _hex_in(cavity, float(h_reg), origin)
    if len(regional):
        sized = _feature_size(regional, lakes, crests, streams, lake_h, shore_h, dam_h, stream_h, h_reg)
        regional = regional[sized >= float(h_reg) * (1.0 - 1.0e-9)]
        if len(regional):
            # Same rounded key as the outer-ring bin so a stable sort keeps the
            # dense lattice ahead of this hex and the two meet at one spacing.
            groups.append((float(np.round(float(h_reg), 6)), regional))
    groups.sort(key=lambda item: item[0])
    return groups


def _greedy_uniform(pts: np.ndarray, h: float) -> np.ndarray:
    """Keep points at least ``POINT_CLEAR * h`` apart. ``h`` is the same for every point."""
    if len(pts) <= 1:
        return pts
    cell = max(POINT_CLEAR * h, 1.0)
    limit = (POINT_CLEAR * h) ** 2
    buckets: dict[tuple[int, int], list[int]] = {}
    keep: list[int] = []
    for i, p in enumerate(pts):
        ix = int(math.floor(float(p[0]) / cell))
        iy = int(math.floor(float(p[1]) / cell))
        good = True
        for dx in (-1, 0, 1):
            for dy in (-1, 0, 1):
                for j in buckets.get((ix + dx, iy + dy), ()):
                    q = pts[j]
                    if (p[0] - q[0]) ** 2 + (p[1] - q[1]) ** 2 < limit:
                        good = False
                        break
                if not good:
                    break
            if not good:
                break
        if not good:
            continue
        keep.append(i)
        buckets.setdefault((ix, iy), []).append(i)
    if not keep:
        return np.zeros((0, 2))
    return pts[np.asarray(keep, dtype=int)]


def _keep_local_spacing(pts: np.ndarray, h: np.ndarray) -> np.ndarray:
    """Fine-first. Keep a point when it is about one local spacing from those kept.

    ``pts`` and ``h`` are already inside the cavity and clear of fixed features.
    A candidate of size ``h`` is rejected when a kept fill point lies closer than
    ``h`` (a millimetre of slack so an exact hex neighbour is kept).
    """
    n = len(pts)
    if n == 0:
        return np.zeros((0, 2))
    order = np.argsort(np.asarray(h, dtype=float), kind="mergesort")
    pts = np.asarray(pts, dtype=float)[order]
    h = np.asarray(h, dtype=float)[order]
    cap = max(256, min(n, 4096))
    acc = np.empty((cap, 2), dtype=float)
    n_acc = 0
    tree = None
    pending_start = 0
    batch = 4096
    i = 0
    while i < n:
        m = min(batch, n - i)
        block = pts[i : i + m]
        block_h = h[i : i + m]
        if tree is not None:
            dist, _ = tree.query(block, k=1)
            far = dist + 1.0e-3 >= block_h
        else:
            far = np.ones(m, dtype=bool)
        for k in range(m):
            if not far[k]:
                continue
            hp = float(block_h[k])
            limit = hp - 1.0e-3
            if limit > 0.0 and n_acc > pending_start:
                q = acc[pending_start:n_acc]
                p = block[k]
                d2 = (q[:, 0] - p[0]) ** 2 + (q[:, 1] - p[1]) ** 2
                if np.any(d2 < limit * limit):
                    continue
            if n_acc >= cap:
                cap *= 2
                bigger = np.empty((cap, 2), dtype=float)
                bigger[:n_acc] = acc[:n_acc]
                acc = bigger
            acc[n_acc] = block[k]
            n_acc += 1
        if n_acc - pending_start >= 256:
            tree = cKDTree(acc[:n_acc])
            pending_start = n_acc
        i += m
    if n_acc == 0:
        return np.zeros((0, 2))
    return acc[:n_acc].copy()


def _accept_groups(groups, obstacles, cavity, boundary, constraints, h_reg: float) -> np.ndarray:
    """Drop points outside the cavity, on a fixed edge, or closer than one local spacing.

    A point of local size ``h`` stays at least ``POINT_CLEAR * h`` from fixed
    nodes (boundary, shore, dam, stream). It is kept only when it is also about
    one ``h`` from fill points already kept, so the spacing follows the size
    field instead of a hard gap at the end of the grade. Clearance is that
    local ``h``, not ``0.45 * h_reg`` against other fill points. A point finer
    than the regional edge still stays at least ``0.45 * h_reg`` off the model
    boundary, so a short edge is not built against a long outer side.
    """
    cand_xy: list[np.ndarray] = []
    cand_h: list[np.ndarray] = []
    for h, pts in groups:
        pts = np.asarray(pts, dtype=float)
        if len(pts) == 0:
            continue
        located = shapely.points(pts[:, 0], pts[:, 1])
        inside = np.asarray(shapely.contains(cavity, located), dtype=bool)
        pts = pts[inside]
        located = located[inside]
        if len(pts) == 0:
            continue
        if constraints is not None and not constraints.is_empty:
            dist_c = np.asarray(shapely.distance(located, constraints), dtype=float)
            keep = dist_c >= 0.35 * h
            pts = pts[keep]
            located = located[keep]
        if len(pts) == 0:
            continue
        if boundary is not None and not boundary.is_empty:
            dist_b = np.asarray(shapely.distance(located, boundary), dtype=float)
            clearance = 0.45 * h_reg if h < GRADE_MATCH * h_reg else POINT_CLEAR * h
            pts = pts[dist_b >= clearance]
        if len(pts) == 0:
            continue
        if obstacles is not None and len(obstacles):
            dist, _ = cKDTree(np.asarray(obstacles, dtype=float)).query(pts, k=1)
            pts = pts[dist >= POINT_CLEAR * float(h)]
        if len(pts) == 0:
            continue
        cand_xy.append(pts)
        cand_h.append(np.full(len(pts), float(h)))
    if not cand_xy:
        return np.zeros((0, 2))
    return _keep_local_spacing(np.vstack(cand_xy), np.concatenate(cand_h))


def _triangles_hitting(xy, tris, geom) -> np.ndarray:
    if len(tris) == 0:
        return np.zeros(0, dtype=bool)
    corners = xy[tris]
    polys = shapely.polygons(corners)
    return np.asarray(shapely.intersects(polys, geom), dtype=bool)


def _union_triangles(xy, tris):
    if len(tris) == 0:
        return Polygon()
    corners = xy[tris]
    polys = shapely.polygons(corners)
    geom = shapely.union_all(polys)
    return shapely.make_valid(geom)


def _boundary_edges(tris, marked) -> list[tuple[int, int]]:
    """Directed edges with the cavity on the left."""
    counts: dict[tuple[int, int], int] = {}
    directed: list[tuple[int, int]] = []
    for t, flag in zip(tris, marked):
        if not flag:
            continue
        a, b, c = (int(t[0]), int(t[1]), int(t[2]))
        for u, v in ((a, b), (b, c), (c, a)):
            key = (u, v) if u < v else (v, u)
            counts[key] = counts.get(key, 0) + 1
            directed.append((u, v))
    # An edge of a marked triangle that is not shared with another marked triangle
    # is either the cavity boundary or the outer mesh boundary.
    return [(u, v) for u, v in directed if counts[(u, v) if u < v else (v, u)] == 1]


def _delaunay_inside(xy, ids, cavity) -> np.ndarray:
    ids = np.asarray(ids, dtype=np.int64)
    if len(ids) < 3:
        return np.zeros((0, 3), dtype=np.int64)
    pts = xy[ids]
    # Qhull rejects duplicate coordinates.
    _keep, unique = _unique_points(pts)
    if len(unique) < 3:
        return np.zeros((0, 3), dtype=np.int64)
    ids = ids[unique]
    pts = xy[ids]
    try:
        simplices = Delaunay(pts).simplices
    except Exception:
        return np.zeros((0, 3), dtype=np.int64)
    tris = ids[simplices]
    if cavity.geom_type == "MultiPolygon":
        geom = cavity
    else:
        geom = cavity
    corners = xy[tris].mean(axis=1)
    inside = shapely.contains(geom, shapely.points(corners[:, 0], corners[:, 1]))
    return np.asarray(tris[np.asarray(inside, dtype=bool)], dtype=np.int64)


def _patch_area(xy, tris) -> float:
    t = np.asarray(tris, dtype=np.int64)
    if len(t) == 0:
        return 0.0
    a = xy[t[:, 0]]
    b = xy[t[:, 1]]
    c = xy[t[:, 2]]
    cross = (b[:, 0] - a[:, 0]) * (c[:, 1] - a[:, 1]) - (b[:, 1] - a[:, 1]) * (c[:, 0] - a[:, 0])
    return 0.5 * float(np.abs(cross).sum())


def _count1_edges(tris) -> set[tuple[int, int]]:
    """Undirected edges that belong to only one triangle."""
    if len(tris) == 0:
        return set()
    pairs = np.vstack([tris[:, [0, 1]], tris[:, [1, 2]], tris[:, [2, 0]]])
    pairs.sort(axis=1)
    key = pairs[:, 0].astype(np.int64) << 32 | pairs[:, 1].astype(np.int64)
    order = np.argsort(key, kind="mergesort")
    ordered = key[order]
    change = np.flatnonzero(np.diff(ordered)) + 1
    starts = np.concatenate([[0], change])
    ends = np.concatenate([change, [len(ordered)]])
    once = order[starts[(ends - starts) == 1]]
    return set(map(tuple, pairs[once].tolist()))


def _point_in_mesh(xy, tris, x: float, y: float) -> bool:
    a = xy[tris[:, 0]]
    b = xy[tris[:, 1]]
    c = xy[tris[:, 2]]
    minx = np.minimum(np.minimum(a[:, 0], b[:, 0]), c[:, 0])
    maxx = np.maximum(np.maximum(a[:, 0], b[:, 0]), c[:, 0])
    miny = np.minimum(np.minimum(a[:, 1], b[:, 1]), c[:, 1])
    maxy = np.maximum(np.maximum(a[:, 1], b[:, 1]), c[:, 1])
    near = np.where((minx <= x) & (maxx >= x) & (miny <= y) & (maxy >= y))[0]
    p = np.array([x, y])
    for i in near:
        if _in_tri(p, a[i], b[i], c[i]):
            return True
    return False


def _fill_holes(xy, tris, outer: set[tuple[int, int]], cavity) -> np.ndarray:
    """Triangulate an open polygon left inside the cavity. The domain outline is left open."""
    if len(tris) == 0 or cavity is None or cavity.is_empty:
        return tris
    keys = _count1_edges(tris)
    if not keys:
        return tris
    nbr: dict[int, list[int]] = {}
    for a, b in keys:
        nbr.setdefault(a, []).append(b)
        nbr.setdefault(b, []).append(a)
    used: set[tuple[int, int]] = set()
    extra: list[list[int]] = []
    for a0, b0 in keys:
        if (a0, b0) in used:
            continue
        prev, cur = a0, b0
        ring = [a0]
        closed = False
        for _ in range(len(keys) + 2):
            used.add((prev, cur) if prev < cur else (cur, prev))
            ring.append(cur)
            if cur == a0:
                closed = True
                break
            cands = [w for w in nbr.get(cur, []) if w != prev]
            if len(cands) != 1:
                break
            prev, cur = cur, cands[0]
        if not closed or len(ring) < 4:
            continue
        ring = ring[:-1]
        if len(ring) < 3:
            continue
        edges = [(u, v) if u < v else (v, u) for u, v in zip(ring, ring[1:] + ring[:1])]
        if any(edge in outer for edge in edges):
            continue
        ring_area = abs(_signed_area(xy, ring))
        if ring_area < MIN_TRI_AREA or ring_area > 5.0e6:
            continue
        cen = xy[ring].mean(axis=0)
        if not bool(shapely.contains(cavity, Point(float(cen[0]), float(cen[1])))):
            continue
        if _point_in_mesh(xy, tris, float(cen[0]), float(cen[1])):
            continue
        added = _ear_clip(xy, ring)
        if not added:
            continue
        added_area = _patch_area(xy, added)
        if added_area < 0.9 * ring_area or added_area > 1.1 * ring_area:
            continue
        if _overlaps_mesh(xy, tris, added):
            continue
        extra.extend(added)
    if not extra:
        return tris
    return np.vstack([tris, np.asarray(extra, dtype=np.int64)])


def _enforce(xy, tris, edges: list[tuple[int, int]]) -> np.ndarray:
    if len(tris) == 0:
        return tris
    tris = np.asarray(tris, dtype=np.int64)
    present = _edge_set(tris)
    for a, b in edges:
        key = (a, b) if a < b else (b, a)
        if key in present:
            continue
        tris = _insert_segment(xy, tris, a, b)
        present = _edge_set(tris)
    return tris


def _insert_segment(xy, tris, a: int, b: int) -> np.ndarray:
    if len(tris) == 0:
        return tris
    p = xy[a]
    q = xy[b]
    xmin, xmax = (p[0], q[0]) if p[0] <= q[0] else (q[0], p[0])
    ymin, ymax = (p[1], q[1]) if p[1] <= q[1] else (q[1], p[1])
    corners = xy[tris]
    tmin = corners.min(axis=1)
    tmax = corners.max(axis=1)
    near = (tmax[:, 0] >= xmin - 1.0) & (tmin[:, 0] <= xmax + 1.0) & (tmax[:, 1] >= ymin - 1.0) & (
        tmin[:, 1] <= ymax + 1.0
    )
    hit = []
    line = LineString([p, q])
    for i in np.where(near)[0]:
        tri = tris[i]
        if a in tri and b in tri:
            continue
        poly = Polygon(xy[tri])
        if not poly.is_valid or poly.area <= MIN_TRI_AREA:
            continue
        inter = line.intersection(poly)
        if inter.length > 1.0e-6:
            hit.append(int(i))
    if not hit:
        return tris
    subset = tris[hit]
    ring = _removed_ring(subset, a, b)
    if ring is None:
        return tris
    keep = np.ones(len(tris), dtype=bool)
    keep[hit] = False
    hit_area = _patch_area(xy, tris[hit])
    try:
        ia = ring.index(a)
        ib = ring.index(b)
    except ValueError:
        return tris
    chain1 = _chain(ring, ia, ib)
    chain2 = _chain(ring, ib, ia)
    added = _ear_clip(xy, chain1) + _ear_clip(xy, chain2)
    if not added:
        return tris
    extra = np.asarray(added, dtype=np.int64)
    # The replacement has to cover the crossed triangles and not spill past them.
    # A fan of a concave patch does both: it leaves a gap and its sides cross the mesh.
    new_area = _patch_area(xy, extra)
    if new_area < 0.9 * hit_area or new_area > 1.1 * hit_area:
        return tris
    if _overlaps_mesh(xy, tris[keep], extra):
        return tris
    base = tris[keep]
    return np.vstack([base, extra]) if len(base) else extra


def _removed_ring(tris, a: int, b: int) -> list[int] | None:
    counts: dict[tuple[int, int], int] = {}
    directed = []
    for t in tris:
        u, v, w = int(t[0]), int(t[1]), int(t[2])
        for p, q in ((u, v), (v, w), (w, u)):
            key = (p, q) if p < q else (q, p)
            counts[key] = counts.get(key, 0) + 1
            directed.append((p, q))
    nxt = {}
    for p, q in directed:
        key = (p, q) if p < q else (q, p)
        if counts[key] != 1:
            continue
        if p in nxt:
            return None
        nxt[p] = q
    if a not in nxt:
        return None
    ring = [a]
    cur = a
    for _ in range(len(nxt) + 2):
        cur = nxt.get(cur)
        if cur is None or cur == a:
            break
        ring.append(cur)
    if cur != a or b not in ring:
        return None
    return ring


def _chain(ring: list[int], i0: int, i1: int) -> list[int]:
    out = []
    i = i0
    n = len(ring)
    for _ in range(n + 1):
        out.append(ring[i])
        if i == i1:
            break
        i = (i + 1) % n
    return out


def _ear_clip(xy, ring: list[int]) -> list[list[int]]:
    idx = [int(i) for i in ring]
    compact = []
    for n in idx:
        if not compact or compact[-1] != n:
            compact.append(n)
    idx = compact
    if len(idx) < 3:
        return []
    area = _signed_area(xy, idx)
    if abs(area) < MIN_TRI_AREA:
        return []
    ccw = area > 0
    tris: list[list[int]] = []
    guard = 0
    while len(idx) > 3 and guard < len(ring) * len(ring):
        guard += 1
        n = len(idx)
        found = False
        for i in range(n):
            i0, i1, i2 = idx[(i - 1) % n], idx[i], idx[(i + 1) % n]
            if not _convex(xy, i0, i1, i2, ccw):
                continue
            if _others_inside(xy, idx, i0, i1, i2):
                continue
            tris.append([i0, i1, i2])
            del idx[i]
            found = True
            break
        if not found:
            break
    if len(idx) != 3:
        return []
    tris.append(list(idx))
    return [t for t in tris if abs(_signed_area(xy, t)) > MIN_TRI_AREA]


def _proper_cross(p, q, r, s, tol: float = 1.0e-6) -> bool:
    """True when the open segments pq and rs intersect away from their endpoints."""

    def orient(a, b, c) -> float:
        return (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0])

    o1, o2 = orient(p, q, r), orient(p, q, s)
    o3, o4 = orient(r, s, p), orient(r, s, q)
    if abs(o1) <= tol or abs(o2) <= tol or abs(o3) <= tol or abs(o4) <= tol:
        return False
    return (o1 > 0) != (o2 > 0) and (o3 > 0) != (o4 > 0)


def _overlaps_mesh(xy, tris, added) -> bool:
    """True when a new triangle covers an existing triangle or crosses one of its edges."""
    if len(tris) == 0 or len(added) == 0:
        return False
    added = np.asarray(added, dtype=np.int64)
    a = xy[tris[:, 0]]
    b = xy[tris[:, 1]]
    c = xy[tris[:, 2]]
    minx = np.minimum(np.minimum(a[:, 0], b[:, 0]), c[:, 0])
    maxx = np.maximum(np.maximum(a[:, 0], b[:, 0]), c[:, 0])
    miny = np.minimum(np.minimum(a[:, 1], b[:, 1]), c[:, 1])
    maxy = np.maximum(np.maximum(a[:, 1], b[:, 1]), c[:, 1])
    for tri in added:
        p, q, r = xy[int(tri[0])], xy[int(tri[1])], xy[int(tri[2])]
        tminx, tmaxx = float(min(p[0], q[0], r[0])), float(max(p[0], q[0], r[0]))
        tminy, tmaxy = float(min(p[1], q[1], r[1])), float(max(p[1], q[1], r[1]))
        near = np.where((maxx >= tminx) & (minx <= tmaxx) & (maxy >= tminy) & (miny <= tmaxy))[0]
        verts = {int(tri[0]), int(tri[1]), int(tri[2])}
        sides = ((p, q), (q, r), (r, p))
        for i in near:
            old = tris[i]
            for u, v in ((int(old[0]), int(old[1])), (int(old[1]), int(old[2])), (int(old[2]), int(old[0]))):
                if u in verts and v in verts:
                    continue
                for s0, s1 in sides:
                    if _proper_cross(s0, s1, xy[u], xy[v]):
                        return True
            cen = (p + q + r) / 3.0
            if _in_tri(cen, a[i], b[i], c[i]):
                return True
            for v in old:
                if int(v) in verts:
                    continue
                if _in_tri(xy[int(v)], p, q, r):
                    return True
    return False


def _ccw(xy, tris) -> np.ndarray:
    if len(tris) == 0:
        return tris
    out = np.array(tris, dtype=np.int64, copy=True)
    for i, t in enumerate(out):
        if _signed_area(xy, t) < 0:
            out[i, 1], out[i, 2] = t[2], t[1]
    return out


def _ukey(a: int, b: int) -> tuple[int, int]:
    return (int(a), int(b)) if int(a) < int(b) else (int(b), int(a))


def _triangle_min_angles(xy, tris) -> np.ndarray:
    """Smallest angle, in degrees, of each triangle."""
    if len(tris) == 0:
        return np.zeros(0)
    a = xy[tris[:, 0]]
    b = xy[tris[:, 1]]
    c = xy[tris[:, 2]]
    la = np.hypot(b[:, 0] - c[:, 0], b[:, 1] - c[:, 1])
    lb = np.hypot(c[:, 0] - a[:, 0], c[:, 1] - a[:, 1])
    lc = np.hypot(a[:, 0] - b[:, 0], a[:, 1] - b[:, 1])

    def _ang(opposite, left, right):
        den = 2.0 * left * right
        cos = np.ones(len(opposite))
        ok = den > 1.0e-12
        cos[ok] = (left[ok] ** 2 + right[ok] ** 2 - opposite[ok] ** 2) / den[ok]
        return np.degrees(np.arccos(np.clip(cos, -1.0, 1.0)))

    angles = np.column_stack([_ang(la, lb, lc), _ang(lb, lc, la), _ang(lc, la, lb)])
    return angles.min(axis=1)


def _side_lengths(xy, tri) -> tuple[np.ndarray, np.ndarray]:
    """``(lengths, endpoints)`` for the three sides. ``endpoints[i]`` is opposite vertex ``i``'s side."""
    ids = [int(tri[0]), int(tri[1]), int(tri[2])]
    pairs = ((ids[1], ids[2]), (ids[2], ids[0]), (ids[0], ids[1]))
    lengths = np.array([float(np.hypot(*(xy[u] - xy[v]))) for u, v in pairs])
    return lengths, np.asarray(pairs, dtype=np.int64)


def _circumcenter(p, q, r):
    """Circumcenter, or None when the points are collinear."""
    d = 2.0 * (p[0] * (q[1] - r[1]) + q[0] * (r[1] - p[1]) + r[0] * (p[1] - q[1]))
    if abs(d) < 1.0e-8:
        return None
    p2 = p[0] * p[0] + p[1] * p[1]
    q2 = q[0] * q[0] + q[1] * q[1]
    r2 = r[0] * r[0] + r[1] * r[1]
    x = (p2 * (q[1] - r[1]) + q2 * (r[1] - p[1]) + r2 * (p[1] - q[1])) / d
    y = (p2 * (r[0] - q[0]) + q2 * (p[0] - r[0]) + r2 * (q[0] - p[0])) / d
    return np.array([x, y], dtype=float)


def _cavity_mask(xy, tris, cavity) -> np.ndarray:
    if len(tris) == 0 or cavity is None or cavity.is_empty:
        return np.zeros(len(tris), dtype=bool)
    cen = xy[tris].mean(axis=1)
    return np.asarray(shapely.contains(cavity, shapely.points(cen[:, 0], cen[:, 1])), dtype=bool)


def _crest_keys(xy, shore_keys, crest_lines) -> set[tuple[int, int]]:
    if not shore_keys or not crest_lines:
        return set()
    geom = crest_lines[0] if len(crest_lines) == 1 else shapely.union_all(crest_lines)
    if geom is None or geom.is_empty:
        return set()
    keys = list(shore_keys)
    mids = np.array([0.5 * (xy[a] + xy[b]) for a, b in keys], dtype=float)
    dist = np.asarray(shapely.distance(geom, shapely.points(mids[:, 0], mids[:, 1])), dtype=float)
    return {keys[i] for i in range(len(keys)) if dist[i] <= 1.0}


def _set_floor(floors: dict, keys, spacing: float) -> None:
    floor = SPLIT_RATIO * float(spacing)
    for key in keys:
        floors[key] = min(floors.get(key, floor), floor)


def _protected_index(xy, floors: dict):
    """Midpoints and half-lengths of the protected edges, for diametral-circle tests."""
    if not floors:
        return None
    keys = list(floors.keys())
    aa = xy[np.array([k[0] for k in keys], dtype=np.int64)]
    bb = xy[np.array([k[1] for k in keys], dtype=np.int64)]
    mids = 0.5 * (aa + bb)
    half = 0.5 * np.hypot(bb[:, 0] - aa[:, 0], bb[:, 1] - aa[:, 1])
    return keys, mids, half, cKDTree(mids)


def _locked_corner(xy, tri, floors: dict) -> bool:
    """True when the thin angle is two protected edges that are already at their spacing."""
    ids = [int(v) for v in tri]
    angles = []
    for i in range(3):
        j = (i + 1) % 3
        k = (i + 2) % 3
        angles.append(_angle_deg(xy[ids[j]] - xy[ids[i]], xy[ids[k]] - xy[ids[i]]))
    i = int(np.argmin(angles))
    if angles[i] >= MIN_ANGLE_DEG:
        return False
    j = (i + 1) % 3
    k = (i + 2) % 3
    edges = ((_ukey(ids[i], ids[j]), ids[i], ids[j]), (_ukey(ids[i], ids[k]), ids[i], ids[k]))
    if any(key not in floors for key, _, _ in edges):
        return False
    for key, u, v in edges:
        length = float(np.hypot(*(xy[u] - xy[v])))
        if length > floors[key] + 1.0e-6:
            return False
    return True


def _encroached(point, index, floors: dict, ignore: tuple[int, int] | None = None):
    """Protected edges whose diametral circle contains ``point``, longest splittable first.

    Returns ``(splittable, blocked)``. ``splittable`` lists ``(length, key)`` for edges
    still longer than their floor. ``blocked`` is true when any protected edge, splittable
    or not, contains the point. ``ignore`` is an edge being split: its own circle contains
    the midpoint and is not an encroachment.
    """
    if index is None:
        return [], False
    keys, mids, half, tree = index
    reach = float(half.max()) if len(half) else 0.0
    if reach <= 0.0:
        return [], False
    hits = tree.query_ball_point(np.asarray(point, dtype=float), r=reach + 1.0e-6)
    splittable = []
    blocked = False
    for i in hits:
        key = keys[i]
        if ignore is not None and key == ignore:
            continue
        if float(np.hypot(*(point - mids[i]))) >= float(half[i]) - 1.0e-6:
            continue
        blocked = True
        length = 2.0 * float(half[i])
        if length > floors.get(key, 0.0) + 1.0e-6:
            splittable.append((length, key))
    splittable.sort(reverse=True)
    return splittable, blocked


def _accept_separated(points: list[np.ndarray], scales: list[float], existing: np.ndarray) -> list[np.ndarray]:
    """Keep points at least ``STEINER_CLEAR * scale`` from existing points and from each other.

    ``scale`` is already capped for a flat needle. A point within a metre of an
    existing node is still rejected.
    """
    if not points:
        return []
    tree = cKDTree(existing) if len(existing) else None
    kept: list[np.ndarray] = []
    for p, scale in zip(points, scales):
        limit = max(STEINER_CLEAR * float(scale), 1.0)
        if tree is not None:
            dist, _ = tree.query(np.asarray(p, dtype=float), k=1)
            if float(dist) < limit - 1.0e-6:
                continue
        if kept:
            dist, _ = cKDTree(np.vstack(kept)).query(np.asarray(p, dtype=float), k=1)
            if float(dist) < limit - 1.0e-6:
                continue
        kept.append(np.asarray(p, dtype=float))
    return kept


def _refine_angles(
    xy,
    tris,
    cavity,
    boundary,
    shore,
    streams,
    lake_h,
    dam_h,
    stream_h,
    h_reg,
    crest_lines,
    outer,
):
    """Split thin cavity triangles until the smallest angle is about ``MIN_ANGLE_DEG``.

    A protected edge (shore, crest, stream, or the cavity boundary) is split only while
    it is longer than ``SPLIT_RATIO`` times its own spacing. A sharp corner of two such
    edges is left as it is. A flat triangle, whose circumcenter is too far to insert,
    is split on its longest free edge. The clearance around that midpoint is capped,
    so a crest a few tens of metres away does not block the split.
    Returns ``(xy, tris, n_inserted, min_angle)``.
    """
    groups = [
        {_ukey(a, b) for a, b in boundary},
        {_ukey(a, b) for a, b in shore},
        {_ukey(a, b) for a, b in streams},
    ]
    floors: dict[tuple[int, int], float] = {}
    _set_floor(floors, groups[0], h_reg)
    _set_floor(floors, groups[1], lake_h)
    _set_floor(floors, _crest_keys(xy, groups[1], crest_lines), dam_h)
    _set_floor(floors, groups[2], stream_h)
    inserted = 0
    point_cap = None
    for _ in range(ANGLE_PASSES):
        tris = _fill_holes(xy, tris, outer, cavity)
        inside = _cavity_mask(xy, tris, cavity)
        if not np.any(inside):
            break
        if point_cap is None:
            point_cap = max(2500, STEINER_CAP_FACTOR * int(np.count_nonzero(inside)))
        if inserted >= point_cap:
            break
        angs = _triangle_min_angles(xy, tris)
        bad = np.where(inside & (angs < MIN_ANGLE_DEG))[0]
        if len(bad) == 0:
            break
        order = bad[np.argsort(angs[bad])]
        index = _protected_index(xy, floors)
        splits: dict[tuple[int, int], tuple[float, float]] = {}
        circs: list[np.ndarray] = []
        circ_scales: list[float] = []

        def _queue_split(length: float, u: int, v: int, scale: float) -> bool:
            key = _ukey(u, v)
            if key in floors and length <= floors[key] + 1.0e-6:
                return False
            mid = 0.5 * (xy[int(u)] + xy[int(v)])
            splittable, blocked = _encroached(mid, index, floors, ignore=key)
            if blocked:
                # The midpoint would make a needle against a protected edge.
                # Split that edge when it is still long enough; otherwise try
                # another edge of this triangle.
                if not splittable:
                    return False
                slen, skey = splittable[0]
                splits.setdefault(skey, (slen, scale))
                return True
            splits.setdefault(key, (length, scale))
            return True

        for i in order:
            if _locked_corner(xy, tris[i], floors):
                continue
            lengths, ends = _side_lengths(xy, tris[i])
            longest = float(lengths.max())
            shortest = float(max(float(lengths.min()), 1.0e-6))
            area = abs(_signed_area(xy, tris[i]))
            center = _circumcenter(xy[int(tris[i, 0])], xy[int(tris[i, 1])], xy[int(tris[i, 2])])
            radius = float(np.hypot(*(center - xy[int(tris[i, 0])]))) if center is not None else math.inf
            flat = area <= MIN_TRI_AREA or radius > 2.0 * longest
            # Half the short side of a flat needle is wider than the gap from
            # the long-edge midpoint to the crest. Cap that clearance only then.
            if flat:
                scale = min(shortest, STEINER_CLEAR_CAP_M / STEINER_CLEAR)
            else:
                scale = shortest
            if not flat and center is not None:
                splittable, blocked = _encroached(center, index, floors)
                if blocked and splittable:
                    length, key = splittable[0]
                    splits.setdefault(key, (length, scale))
                    continue
                if not blocked and bool(shapely.contains(cavity, Point(float(center[0]), float(center[1])))):
                    circs.append(center)
                    circ_scales.append(scale)
                    continue
            for j in np.argsort(-lengths):
                if _queue_split(float(lengths[j]), int(ends[j, 0]), int(ends[j, 1]), scale):
                    break

        mid_pts = []
        mid_scales = []
        mid_keys = []
        for key, (_length, scale) in splits.items():
            mid_pts.append(0.5 * (xy[key[0]] + xy[key[1]]))
            mid_scales.append(max(scale, 1.0e-6))
            mid_keys.append(key)
        # A midpoint that falls in another protected edge's diametral circle would
        # make a thin triangle against that edge. Split that edge instead when it
        # is still longer than its spacing; otherwise leave the midpoint out.
        safe_pts = []
        safe_scales = []
        safe_keys = []
        redirected = []
        for key, pt, scale in zip(mid_keys, mid_pts, mid_scales):
            splittable, blocked = _encroached(pt, index, floors, ignore=key)
            if blocked:
                if splittable:
                    redirected.append((splittable[0][1], splittable[0][0], scale))
                continue
            safe_pts.append(pt)
            safe_scales.append(scale)
            safe_keys.append(key)
        seen = set(safe_keys)
        for other, length, scale in redirected:
            if other in seen or other not in floors:
                continue
            pt = 0.5 * (xy[other[0]] + xy[other[1]])
            _splittable, blocked = _encroached(pt, index, floors, ignore=other)
            if blocked:
                continue
            seen.add(other)
            safe_pts.append(pt)
            safe_scales.append(scale)
            safe_keys.append(other)
        accepted_mids = _accept_separated(safe_pts, safe_scales, xy)
        keep_mids = []
        if accepted_mids:
            tree = cKDTree(np.vstack(accepted_mids))
            for key, pt in zip(safe_keys, safe_pts):
                dist, _ = tree.query(np.asarray(pt, dtype=float), k=1)
                if float(dist) <= 1.0e-6:
                    keep_mids.append((key, np.asarray(pt, dtype=float)))
        base_for_circs = xy if not keep_mids else np.vstack([xy, np.vstack([p for _, p in keep_mids])])
        accepted_circs = _accept_separated(circs, circ_scales, base_for_circs)
        room = point_cap - inserted
        if room <= 0:
            break
        if len(keep_mids) + len(accepted_circs) > room:
            if len(keep_mids) >= room:
                keep_mids = keep_mids[:room]
                accepted_circs = []
            else:
                accepted_circs = accepted_circs[: room - len(keep_mids)]
        if not keep_mids and not accepted_circs:
            break

        def _install(mids, circ_pts) -> bool:
            nonlocal xy, tris, inserted
            if not mids and not circ_pts:
                return False
            n0 = len(xy)
            pts = [p for _, p in mids] + list(circ_pts)
            xy_new = np.vstack([xy, np.asarray(pts, dtype=float)])
            floors_new = dict(floors)
            groups_new = [set(group) for group in groups]
            outer_new = set(outer)
            for n, (key, _) in enumerate(mids):
                m = n0 + n
                a, b = key
                floor = floors_new.pop(key, None)
                for group in groups_new:
                    if key not in group:
                        continue
                    group.discard(key)
                    group.add(_ukey(a, m))
                    group.add(_ukey(m, b))
                if key in outer_new:
                    outer_new.discard(key)
                    outer_new.add(_ukey(a, m))
                    outer_new.add(_ukey(m, b))
                if floor is not None:
                    floors_new[_ukey(a, m)] = floor
                    floors_new[_ukey(m, b)] = floor
            fresh = _retriangulate_cavity(
                xy_new, tris, cavity, groups_new, np.arange(n0, len(xy_new), dtype=np.int64)
            )
            if fresh is None:
                return False
            inside_new = _cavity_mask(xy_new, fresh, cavity)
            inside_old = _cavity_mask(xy, tris, cavity)
            if np.any(inside_new) and np.any(inside_old):
                new_min = float(_triangle_min_angles(xy_new, fresh[inside_new]).min())
                old_min = float(_triangle_min_angles(xy, tris[inside_old]).min())
                # A dip of a couple of degrees is how a fan reaches 20. A much
                # larger drop is a stack of new needles; keep the previous mesh.
                if new_min + 4.0 < old_min:
                    return False
            xy = xy_new
            tris = fresh
            floors.clear()
            floors.update(floors_new)
            for group, group_new in zip(groups, groups_new):
                group.clear()
                group.update(group_new)
            outer.clear()
            outer.update(outer_new)
            inserted += len(pts)
            return True

        if not _install(keep_mids, accepted_circs):
            # A full batch can fail the cavity-area check. A smaller batch
            # still removes needles instead of stopping the pass.
            half_m = keep_mids[: max(1, len(keep_mids) // 2)] if len(keep_mids) > 1 else keep_mids
            half_c = accepted_circs[: len(accepted_circs) // 2]
            if len(half_m) + len(half_c) < len(keep_mids) + len(accepted_circs):
                if not _install(half_m, half_c):
                    break
            else:
                break
    tris = _fill_holes(xy, tris, outer, cavity)
    inside = _cavity_mask(xy, tris, cavity)
    if np.any(inside):
        min_angle = float(_triangle_min_angles(xy, tris[inside]).min())
    else:
        min_angle = None
    return xy, tris, inserted, min_angle


def _retriangulate_cavity(xy, tris, cavity, groups, extra_ids=None) -> np.ndarray | None:
    """Replace cavity triangles. ``None`` when the replacement does not cover the cavity."""
    inside = _cavity_mask(xy, tris, cavity)
    if not np.any(inside):
        return tris
    nodes = np.unique(tris[inside])
    protected = [edge for group in groups for edge in group]
    extra = np.array([n for edge in protected for n in edge], dtype=np.int64)
    parts = [nodes]
    if len(extra):
        parts.append(extra)
    if extra_ids is not None and len(extra_ids):
        parts.append(np.asarray(extra_ids, dtype=np.int64))
    local = np.unique(np.concatenate(parts))
    fresh = _delaunay_inside(xy, local, cavity)
    if len(fresh) == 0:
        return None
    fresh = _ccw(xy, _enforce(xy, fresh, protected))
    old_area = _patch_area(xy, tris[inside])
    new_area = _patch_area(xy, fresh)
    if old_area > 1.0 and new_area < 0.98 * old_area:
        return None
    kept = tris[~inside]
    if len(fresh) and len(kept):
        return np.vstack([kept, fresh])
    return fresh if len(fresh) else kept


def _compact(xy, tris, mask: np.ndarray | None = None):
    if len(tris) == 0:
        empty = xy[:0]
        if mask is None:
            return empty, tris
        return empty, tris, np.zeros(0, dtype=bool)
    used = np.unique(tris)
    mapping = -np.ones(len(xy), dtype=np.int64)
    mapping[used] = np.arange(len(used))
    out_xy = xy[used]
    out_tris = mapping[tris]
    if mask is None:
        return out_xy, out_tris
    out_mask = np.asarray(mask, dtype=bool)[used]
    return out_xy, out_tris, out_mask


def _boundary_vertex_mask(xy: np.ndarray, tris: np.ndarray) -> np.ndarray:
    """True for vertices that touch a mesh-boundary edge (one adjacent triangle)."""
    locked = np.zeros(len(xy), dtype=bool)
    if len(tris) == 0:
        return locked
    edges: dict[tuple[int, int], int] = {}
    for a, b, c in tris:
        for u, v in ((int(a), int(b)), (int(b), int(c)), (int(c), int(a))):
            key = (u, v) if u < v else (v, u)
            edges[key] = edges.get(key, 0) + 1
    for (u, v), count in edges.items():
        if count == 1:
            locked[u] = True
            locked[v] = True
    return locked


def _nodes_near_polylines(xy: np.ndarray, polylines: list[np.ndarray], tol: float = 1.0) -> np.ndarray:
    """Boolean mask of nodes within ``tol`` metres of any feature polyline (not just samples)."""
    mask = np.zeros(len(xy), dtype=bool)
    if len(xy) == 0 or not polylines:
        return mask
    lines = []
    for coords in polylines:
        arr = np.asarray(coords, dtype=float)
        if arr.ndim != 2 or len(arr) < 2:
            if arr.ndim == 2 and len(arr) == 1:
                lines.append(Point(arr[0, 0], arr[0, 1]))
            continue
        lines.append(LineString(arr[:, :2]))
    if not lines:
        return mask
    geom = lines[0] if len(lines) == 1 else shapely.union_all(lines)
    dist = np.asarray(shapely.distance(shapely.points(xy[:, 0], xy[:, 1]), geom), dtype=float)
    mask[dist <= tol] = True
    return mask


def _boundary_rings(xy: np.ndarray, tris: np.ndarray) -> list[list[int]]:
    """Closed rings of boundary-edge node indices (outer ring first by area)."""
    if len(tris) == 0:
        return []
    edges: dict[tuple[int, int], int] = {}
    for a, b, c in tris:
        for u, v in ((int(a), int(b)), (int(b), int(c)), (int(c), int(a))):
            key = (u, v) if u < v else (v, u)
            edges[key] = edges.get(key, 0) + 1
    adj: dict[int, list[int]] = {}
    for (u, v), count in edges.items():
        if count != 1:
            continue
        adj.setdefault(u, []).append(v)
        adj.setdefault(v, []).append(u)
    rings: list[list[int]] = []
    seen: set[int] = set()
    for start in list(adj):
        if start in seen:
            continue
        ring = [start]
        seen.add(start)
        prev = None
        cur = start
        while True:
            nbrs = adj.get(cur, [])
            nxt = None
            for n in nbrs:
                if n != prev:
                    nxt = n
                    break
            if nxt is None or nxt == start:
                break
            if nxt in seen and nxt != start:
                break
            ring.append(nxt)
            seen.add(nxt)
            prev, cur = cur, nxt
            if len(ring) > len(xy) + 2:
                break
        if len(ring) >= 3:
            rings.append(ring)
    def area(ring: list[int]) -> float:
        pts = xy[ring]
        return abs(float(shapely.Polygon(pts).area)) if len(pts) >= 3 else 0.0

    rings.sort(key=area, reverse=True)
    return rings


def _sector_empty(xy, tris, v: int, p: int, q: int) -> bool:
    """True when the counter-clockwise wedge at ``v`` from ``p`` to ``q`` misses the mesh."""
    ang_p = math.atan2(float(xy[p, 1] - xy[v, 1]), float(xy[p, 0] - xy[v, 0]))
    ang_q = math.atan2(float(xy[q, 1] - xy[v, 1]), float(xy[q, 0] - xy[v, 0]))
    delta = (ang_q - ang_p) % (2.0 * math.pi)
    if delta <= 1.0e-9:
        return False
    span = min(
        math.hypot(float(xy[p, 0] - xy[v, 0]), float(xy[p, 1] - xy[v, 1])),
        math.hypot(float(xy[q, 0] - xy[v, 0]), float(xy[q, 1] - xy[v, 1])),
    )
    eps = max(span * 1.0e-3, 1.0e-6)
    for frac in (0.5, 0.25, 0.75):
        ang = ang_p + frac * delta
        if _point_in_mesh(xy, tris, float(xy[v, 0]) + eps * math.cos(ang), float(xy[v, 1]) + eps * math.sin(ang)):
            return False
    return True


def _boundary_cycles(xy: np.ndarray, tris: np.ndarray) -> list[list[int]]:
    """Closed boundary cycles. The largest is the model outline.

    At each vertex the boundary edges are sorted by angle. A counter-clockwise
    wedge that does not hit a triangle is an empty face: the walk arrives along
    the first edge and leaves along the second. Two gaps that share a vertex
    become two cycles. A backwards sliver on the outline does not flip the walk,
    because the test is the wedge, not the stored winding.
    """
    if len(tris) == 0:
        return []
    xy = np.asarray(xy, dtype=float)
    tris = np.asarray(tris, dtype=np.int64)
    count: dict[tuple[int, int], int] = {}
    for a, b, c in tris:
        a, b, c = int(a), int(b), int(c)
        for u, v in ((a, b), (b, c), (c, a)):
            key = (u, v) if u < v else (v, u)
            count[key] = count.get(key, 0) + 1
    adj: dict[int, list[int]] = {}
    for (u, v), n_use in count.items():
        if n_use != 1:
            continue
        adj.setdefault(u, []).append(v)
        adj.setdefault(v, []).append(u)
    if len(adj) < 3:
        return []
    succ: dict[tuple[int, int], int] = {}
    for v, nbrs in adj.items():
        if len(nbrs) < 2:
            continue
        order = sorted(
            nbrs,
            key=lambda q, v=v: math.atan2(float(xy[q, 1] - xy[v, 1]), float(xy[q, 0] - xy[v, 0])),
        )
        n_nbr = len(order)
        for i, p in enumerate(order):
            q = order[(i + 1) % n_nbr]
            if _sector_empty(xy, tris, v, p, q):
                succ[(p, v)] = q
    if len(succ) < 3:
        return []
    used: set[tuple[int, int]] = set()
    cycles: list[list[int]] = []
    for start_prev, start_cur in list(succ):
        if (start_prev, start_cur) in used:
            continue
        ring = [start_prev]
        prev, cur = start_prev, start_cur
        closed = False
        for _ in range(len(succ) + 2):
            if (prev, cur) not in succ or (prev, cur) in used:
                break
            used.add((prev, cur))
            ring.append(cur)
            if cur == start_prev:
                closed = True
                break
            prev, cur = cur, succ[(prev, cur)]
        if closed and len(ring) > 3:
            cycles.append(ring[:-1])
    return cycles


def _ccw_triangle(xy, tri: list[int]) -> list[int]:
    tri = [int(tri[0]), int(tri[1]), int(tri[2])]
    if _signed_area(xy, tri) < 0.0:
        tri[1], tri[2] = tri[2], tri[1]
    return tri


def _seal_missing_faces(xy, tris) -> tuple[np.ndarray, int]:
    """Fill empty faces inside the outline and store every triangle counter-clockwise.

    An edge flip, split, or collapse can delete a face and then refuse the
    replacement. When two such gaps share a stream or shore vertex, or the
    missing face has more than three edges, the old degree-2 walker skipped
    them. Each empty face is ear-clipped. The model outline is left open.
    """
    if len(tris) == 0:
        return tris, 0
    xy = np.asarray(xy, dtype=float)
    tris = np.asarray(tris, dtype=np.int64)
    cycles = _boundary_cycles(xy, tris)
    extra: list[list[int]] = []
    if len(cycles) >= 2:
        cycles.sort(key=lambda ring: abs(_signed_area(xy, ring)), reverse=True)
        outline = shapely.Polygon(xy[np.asarray(cycles[0], dtype=int)])
        if not outline.is_valid:
            outline = shapely.make_valid(outline)
        covered = tris
        for ring in cycles[1:]:
            if abs(_signed_area(xy, ring)) <= MIN_TRI_AREA:
                continue
            cen = xy[np.asarray(ring, dtype=int)].mean(axis=0)
            if outline.is_empty or not bool(shapely.contains(outline, Point(float(cen[0]), float(cen[1])))):
                continue
            if _point_in_mesh(xy, covered, float(cen[0]), float(cen[1])):
                continue
            filled = [_ccw_triangle(xy, tri) for tri in _ear_clip(xy, ring)]
            if not filled or _overlaps_mesh(xy, covered, filled):
                continue
            extra.extend(filled)
            covered = np.vstack([covered, np.asarray(filled, dtype=np.int64)])
    if extra:
        tris = np.vstack([tris, np.asarray(extra, dtype=np.int64)])
    return _orient_ccw(xy, tris), len(extra)


def seal_mesh_faces(mesh: Mesh, log=None) -> Mesh:
    """Fill interior gaps left by a topology edit and force counter-clockwise faces."""
    log = log or (lambda _msg: None)
    tris, n_sealed = _seal_missing_faces(mesh.xy, mesh.triangles)
    if n_sealed:
        log(f"  Restored {n_sealed} triangle(s) dropped by a topology edit")
    return Mesh(
        np.ascontiguousarray(mesh.xy, dtype=np.float64),
        np.asarray(mesh.fixed, dtype=bool),
        np.asarray(mesh.source, dtype=np.int8),
        triangles=np.ascontiguousarray(tris, dtype=np.int64),
        level=None if mesh.level is None else np.asarray(mesh.level, dtype=np.int8),
    )


def mesh_gap_warnings(xy, tris) -> list[str]:
    """Interior boundary cycles and backwards faces still in a finished mesh."""
    xy = np.asarray(xy, dtype=float)
    tris = np.asarray(tris, dtype=np.int64)
    if len(tris) == 0:
        return []
    warnings: list[str] = []
    cycles = _boundary_cycles(xy, tris)
    if len(cycles) >= 2:
        cycles.sort(key=lambda ring: abs(_signed_area(xy, ring)), reverse=True)
        outline = shapely.Polygon(xy[np.asarray(cycles[0], dtype=int)])
        if not outline.is_valid:
            outline = shapely.make_valid(outline)
        for ring in cycles[1:]:
            area = abs(_signed_area(xy, ring))
            if area <= MIN_TRI_AREA:
                continue
            cen = xy[np.asarray(ring, dtype=int)].mean(axis=0)
            if outline.is_empty or not bool(shapely.contains(outline, Point(float(cen[0]), float(cen[1])))):
                continue
            warnings.append(f"Mesh gap of {area:.1f} m2 at {cen[0]:.0f} E, {cen[1]:.0f} N")
    a = xy[tris[:, 0]]
    b = xy[tris[:, 1]]
    c = xy[tris[:, 2]]
    signed = 0.5 * ((b[:, 0] - a[:, 0]) * (c[:, 1] - a[:, 1]) - (b[:, 1] - a[:, 1]) * (c[:, 0] - a[:, 0]))
    for i in np.flatnonzero(signed < -MIN_TRI_AREA):
        cen = (a[i] + b[i] + c[i]) / 3.0
        warnings.append(f"Backwards triangle of {-float(signed[i]):.1f} m2 at {cen[0]:.0f} E, {cen[1]:.0f} N")
    return warnings


def _snap_feature_chains(
    xy: np.ndarray, features: list[tuple[np.ndarray, bool]], tol: float = 1.5
) -> tuple[list[list[int]], list[tuple[list[int], int]]]:
    """Map feature polylines onto mesh node indices as rings (closed) and chains (open)."""
    if len(xy) == 0:
        return [], []
    tree = cKDTree(xy)
    rings: list[list[int]] = []
    chains: list[tuple[list[int], int]] = []
    for coords, closed in features:
        arr = np.asarray(coords, dtype=float)
        if arr.ndim != 2 or len(arr) < 2:
            continue
        ids: list[int] = []
        for p in arr:
            d, i = tree.query(p[:2], k=1)
            if float(d) > tol:
                continue
            i = int(i)
            if ids and ids[-1] == i:
                continue
            ids.append(i)
        if closed and len(ids) >= 3:
            if ids[0] != ids[-1]:
                ids.append(ids[0])
            rings.append(ids[:-1] if ids[0] == ids[-1] else ids)
        elif (not closed) and len(ids) >= 2:
            chains.append((ids, 1))
    return rings, chains


def _apply_valence_relief(mesh: Mesh, features, iterations: int, tolerance_m: float, log) -> Mesh:
    """Insert free nodes in fans of more than six triangles, then relax those nodes.

    Runs after feature re-embed so a node added by repair is still eligible, and so the new
    node is not padded back to fixed.
    """
    log = log or (lambda _msg: None)
    lines = []
    for coords, closed in features or []:
        arr = np.asarray(coords, dtype=float)
        if arr.ndim != 2 or len(arr) < 2:
            continue
        if closed and len(arr) >= 3 and not np.allclose(arr[0, :2], arr[-1, :2]):
            arr = np.vstack([arr, arr[0]])
        lines.append(arr[:, :2])
    locked = boundary_edges(mesh.triangles)
    locked |= edges_along_polylines(mesh.xy, mesh.triangles, lines, tol=1.0)
    mesh, _info = relieve_high_valence(mesh, locked, log=log)
    n_free = int((~np.asarray(mesh.fixed, dtype=bool)).sum())
    if int(iterations) > 0 and n_free > 0:
        rings = _boundary_rings(np.asarray(mesh.xy, dtype=float), np.asarray(mesh.triangles, dtype=np.int64))
        polygon = _domain_polygon(np.asarray(mesh.xy, dtype=float), rings) if rings else None
        if polygon is not None and not polygon.is_empty:
            mesh, _relax = relax_free_nodes(
                mesh,
                polygon,
                int(iterations),
                float(tolerance_m),
                log=log,
            )
    # Last topology edit. Valence relief can reopen a gap the earlier seal closed.
    return seal_mesh_faces(mesh, log)


def _smooth_swf_mesh(
    mesh: Mesh,
    features: list[tuple[np.ndarray, bool]],
    *,
    spacing: float,
    iterations: int,
    tolerance_m: float,
    log=None,
    progress=None,
    dam_polylines=None,
) -> Mesh:
    """Laplacian-smooth free SWF nodes; keep boundary / shore / dam / stream edges."""
    log = log or (lambda _msg: None)
    progress = progress or (lambda _pct: None)

    def _sealed(base: Mesh) -> Mesh:
        return seal_mesh_faces(base, log)

    if int((~mesh.fixed).sum()) == 0 or iterations <= 0:
        return _apply_valence_relief(_sealed(mesh), features, iterations, tolerance_m, log)
    rings = _boundary_rings(mesh.xy, mesh.triangles)
    if not rings:
        log("  SWF smoothing skipped: no outer boundary ring")
        return _apply_valence_relief(mesh, features, iterations, tolerance_m, log)
    try:
        polygon = shapely.Polygon(mesh.xy[rings[0]])
        for hole in rings[1:]:
            polygon = polygon.difference(shapely.Polygon(mesh.xy[hole]))
        if not polygon.is_valid:
            polygon = shapely.make_valid(polygon)
    except Exception:
        log("  SWF smoothing skipped: could not build domain polygon")
        return _apply_valence_relief(mesh, features, iterations, tolerance_m, log)
    if polygon.is_empty:
        return _apply_valence_relief(mesh, features, iterations, tolerance_m, log)
    progress(70)
    log(
        f"  SWF Laplacian smoothing (max {iterations} pass(es), tol {tolerance_m:g} m; "
        f"{int((~mesh.fixed).sum()):,} free nodes)…"
    )
    # Smooth with the outer boundary only. Passing shore/crest as rings makes
    # triangulate() densify missing edges with fixed midpoints every pass, which
    # packs sub-metre samples along dams and rebuilds needle fans. Feature nodes
    # stay put via mesh.fixed; edges are re-embedded once after smoothing.
    work = Mesh(
        mesh.xy.copy(),
        mesh.fixed.copy(),
        mesh.source.copy(),
        triangles=np.zeros((0, 3), dtype=np.int64),
        level=None if mesh.level is None else mesh.level.copy(),
    )
    smoothed, warnings, info = smooth(
        work,
        rings,
        polygon,
        spacing,
        iterations,
        log=log,
        chains=None,
        tolerance_m=tolerance_m,
        progress=progress,
        progress_lo=72.0,
        progress_hi=86.0,
    )
    for msg in warnings:
        log(f"  WARNING: {msg}")
    log(
        f"  SWF smoothed: {info['passes']} pass(es), "
        f"{'converged' if info['converged'] else 'max iterations'}, "
        f"largest move {info['last_move_m']:,.4f} m"
    )
    progress(88)
    out_xy = np.asarray(smoothed.xy, dtype=float)
    out_tris = np.asarray(smoothed.triangles, dtype=np.int64)
    locked = np.asarray(smoothed.fixed, dtype=bool)
    locked = locked | _boundary_vertex_mask(out_xy, out_tris)
    shore_nodes, stream_nodes, dam_nodes = _feature_node_masks(out_xy, features, dam_polylines)
    locked = locked | shore_nodes | stream_nodes | dam_nodes
    if len(out_tris):
        adj = _AdjMesh(out_xy, out_tris)
        if features:
            log("  Re-embedding shore/crest/stream edges after smooth…")
            for coords, closed in features:
                # Closed rings are lake shores. Do not slide nodes generated
                # around the lake onto those samples. Streams and dam crests still slide.
                _embed_polyline(adj, coords, closed=bool(closed), slide=not bool(closed))
            shore_xy = np.column_stack([np.asarray(adj.xs, dtype=float), np.asarray(adj.ys, dtype=float)])
            shore_hold, _, _ = _feature_node_masks(shore_xy, features, dam_polylines)
            _absorb_locked(adj, skip=shore_hold)
        # Rebuild feature masks after embed may have added vertices.
        out_xy, out_tris = adj.export()
        shore_nodes, stream_nodes, dam_nodes = _feature_node_masks(out_xy, features, dam_polylines)
        on_feature = np.asarray(shore_nodes | stream_nodes | dam_nodes, dtype=bool)
        if len(on_feature) < adj.n_vert:
            on_feature = np.concatenate(
                [on_feature, np.zeros(adj.n_vert - len(on_feature), dtype=bool)]
            )
        # Merge packed stream and dam samples only. Lake-shore nodes stay where generated.
        pack = np.asarray(stream_nodes | dam_nodes, dtype=bool)
        if len(pack) < adj.n_vert:
            pack = np.concatenate([pack, np.zeros(adj.n_vert - len(pack), dtype=bool)])
        feat_sep = max(8.0, 0.4 * float(spacing))
        for _ in range(8):
            if not _collapse_short_feature(adj, pack, feat_sep):
                break
        _lock_feature_edges(adj, on_feature)
        # Flip / collapse only. Midpoint Steiner splits on soft shore angles
        # densify the crest and recreate the needles this path is meant to avoid.
        for _ in range(6):
            repaired = _repair_skinny(adj)
            collapsed = _collapse_short_free(adj)
            packed = _collapse_short_feature(adj, pack, feat_sep)
            if packed:
                _lock_feature_edges(adj, on_feature)
            if not repaired and not collapsed and not packed:
                break
        progress(89)
        n_kill = adj._sanitize_manifold()
        if n_kill:
            log(f"  SWF topology sanitize: removed {n_kill} overlapping/non-manifold triangle(s)")
        out_xy, out_tris = adj.export()
        locked = np.asarray(smoothed.fixed, dtype=bool)
        if len(locked) < adj.n_vert:
            locked = np.concatenate([locked, np.ones(adj.n_vert - len(locked), dtype=bool)])
        locked = locked | _boundary_vertex_mask(out_xy, out_tris)
        shore_nodes, stream_nodes, dam_nodes = _feature_node_masks(out_xy, features, dam_polylines)
        locked = locked | shore_nodes | stream_nodes | dam_nodes
        for a, b in adj.lock_floor:
            if 0 <= a < adj.n_vert:
                locked[a] = True
            if 0 <= b < adj.n_vert:
                locked[b] = True
        for i in range(adj.n_vert):
            if adj._boundary_vertex(i):
                locked[i] = True
        repaired, repair_warnings = repair_flat_planform(
            Mesh(
                np.asarray(out_xy, dtype=np.float64),
                np.asarray(locked, dtype=bool),
                np.zeros(len(out_xy), np.int8),
                triangles=np.asarray(out_tris, dtype=np.int64),
            ),
            edge_tol=_EDGE_TOL,
            min_area=MIN_TRI_AREA,
            log=log,
        )
        for msg in repair_warnings:
            log(f"  WARNING: {msg}")
        out_tris = repaired.triangles
        out_xy, out_tris, locked = _compact(out_xy, out_tris, locked)
    source = np.full(len(out_xy), SOURCES.index("interior"), np.int8)
    source[locked] = SOURCES.index("boundary")
    shore_nodes, stream_nodes, dam_nodes = _feature_node_masks(out_xy, features, dam_polylines)
    source[shore_nodes | dam_nodes] = SOURCES.index("user")
    source[stream_nodes] = SOURCES.index("stream")
    locked = locked | shore_nodes | stream_nodes | dam_nodes
    out_tris, n_sealed = _seal_missing_faces(out_xy, out_tris)
    if n_sealed:
        log(f"  Restored {n_sealed} triangle(s) dropped by a topology edit")
    level = np.zeros(len(out_xy), np.int8)
    level[stream_nodes] = 1
    progress(90)
    return _apply_valence_relief(
        Mesh(
            xy=np.ascontiguousarray(out_xy, dtype=np.float64),
            fixed=np.asarray(locked, dtype=bool),
            source=np.asarray(source, dtype=np.int8),
            triangles=np.ascontiguousarray(out_tris, dtype=np.int64),
            level=level,
        ),
        features,
        iterations,
        tolerance_m,
        log,
    )


def _edge_set(tris) -> set[tuple[int, int]]:
    if len(tris) == 0:
        return set()
    pairs = np.vstack([tris[:, [0, 1]], tris[:, [1, 2]], tris[:, [2, 0]]])
    pairs.sort(axis=1)
    return set(map(tuple, pairs.tolist()))


def _unique_points(pts, tol=1.0e-6):
    if len(pts) == 0:
        return np.zeros(0, dtype=bool), np.zeros(0, dtype=int)
    order = np.lexsort((pts[:, 1], pts[:, 0]))
    keep = np.zeros(len(pts), dtype=bool)
    last = None
    for i in order:
        if last is None or abs(pts[i, 0] - pts[last, 0]) > tol or abs(pts[i, 1] - pts[last, 1]) > tol:
            keep[i] = True
            last = i
    return keep, np.where(keep)[0]


def _resample(line, spacing: float) -> np.ndarray:
    length = float(line.length)
    if length <= 0:
        return np.zeros((0, 2))
    n = max(2, int(math.floor(length / spacing)))
    dist = np.linspace(0.0, length, n, endpoint=False)
    return np.array([line.interpolate(float(s)).coords[0] for s in dist], dtype=float)


def _signed_area(xy, idx) -> float:
    p = xy[list(idx)]
    x, y = p[:, 0], p[:, 1]
    return 0.5 * float(np.dot(x, np.roll(y, -1)) - np.dot(y, np.roll(x, -1)))


def _convex(xy, i0, i1, i2, ccw: bool) -> bool:
    ax, ay = xy[i0]
    bx, by = xy[i1]
    cx, cy = xy[i2]
    cross = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)
    return cross > 1.0e-8 if ccw else cross < -1.0e-8


def _others_inside(xy, idx, i0, i1, i2) -> bool:
    for j in idx:
        if j in (i0, i1, i2):
            continue
        if _in_tri(xy[j], xy[i0], xy[i1], xy[i2]):
            return True
    return False


def _in_tri(p, a, b, c) -> bool:
    v0 = c - a
    v1 = b - a
    v2 = p - a
    dot00 = float(np.dot(v0, v0))
    dot01 = float(np.dot(v0, v1))
    dot02 = float(np.dot(v0, v2))
    dot11 = float(np.dot(v1, v1))
    dot12 = float(np.dot(v1, v2))
    den = dot00 * dot11 - dot01 * dot01
    if abs(den) < 1.0e-18:
        return False
    u = (dot11 * dot02 - dot01 * dot12) / den
    v = (dot00 * dot12 - dot01 * dot02) / den
    return u > 1.0e-8 and v > 1.0e-8 and u + v < 1.0 - 1.0e-8


def _angle_deg(u, v) -> float:
    nu = float(np.hypot(u[0], u[1]))
    nv = float(np.hypot(v[0], v[1]))
    if nu < 1.0e-8 or nv < 1.0e-8:
        return 180.0
    c = max(-1.0, min(1.0, float(np.dot(u, v) / (nu * nv))))
    return math.degrees(math.acos(c))


def _finite(value):
    if value is None or value == "":
        return None
    try:
        number = float(value)
    except (TypeError, ValueError):
        return None
    if not math.isfinite(number):
        return None
    return number


def _wgs84_to(epsg: int):
    src = osr.SpatialReference()
    src.ImportFromEPSG(4326)
    src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(epsg)
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    return osr.CoordinateTransformation(src, dst)


def _xy(transform, lon: float, lat: float) -> tuple[float, float]:
    x, y, _z = transform.TransformPoint(lon, lat)
    return float(x), float(y)


def _load_lakes(path: Path, transform) -> list[tuple[str, Polygon]]:
    data = json.loads(path.read_text(encoding="utf-8"))
    out = []
    for i, feat in enumerate(data.get("features") or []):
        props = feat.get("properties") or {}
        geom = _project_geom(feat.get("geometry"), transform)
        if geom is None:
            continue
        key = str(props.get("osm_id") or props.get("name") or i).strip() or str(i)
        name = str(props.get("name") or "").strip()
        if isinstance(geom, MultiPolygon):
            parts = list(geom.geoms)
        elif isinstance(geom, Polygon):
            parts = [geom]
        else:
            continue
        for part in parts:
            if part.is_empty or part.area <= 0:
                continue
            out.append((key, name, shapely.make_valid(part)))
    return out


def _project_geom(geom_json, transform):
    if not geom_json:
        return None
    raw = ogr.CreateGeometryFromJson(json.dumps(geom_json))
    if raw is None or raw.IsEmpty():
        return None
    raw = raw.Clone()
    raw.Transform(transform)
    if not raw.IsValid():
        raw = raw.MakeValid()
    poly = shapely.from_wkt(raw.ExportToWkt())
    if isinstance(poly, (Polygon, MultiPolygon)):
        return poly
    return None


def _match_dam_lake(dam: dict, lakes) -> tuple[str, Polygon] | None:
    key = dam["lake_key"]
    point = Point(dam["xy"])
    keyed = []
    if key:
        for lake_key, name, poly in lakes:
            if key == lake_key or key == name or key in (f"way/{lake_key}", f"relation/{lake_key}"):
                keyed.append((lake_key, poly))
    pool = keyed if keyed else [(lake_key, poly) for lake_key, _name, poly in lakes]
    best = None
    best_d = 80.0 if keyed else 50.0
    for lake_key, poly in pool:
        if poly.covers(point):
            return f"{lake_key}:{id(poly)}", poly
        dist = float(poly.distance(point))
        if dist < best_d:
            best_d = dist
            best = (f"{lake_key}:{id(poly)}", poly)
    return best
