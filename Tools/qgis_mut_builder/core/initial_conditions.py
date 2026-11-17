"""Drain-anchored GWF water-table and lake/stream SWF initial depths for Build MUT.

Writes CSV files that MUT loads with ``initial head from csv file`` (same layout as
``GWF_FinalHeads.csv`` / ``SWF_FinalHeads.csv``: header line, then free-format heads).
"""

from __future__ import annotations

import json
import struct
from dataclasses import dataclass
from pathlib import Path

import numpy as np
from scipy.spatial import cKDTree

from .climate import net_recharge_m_per_d

# Defaults (metres)
D0_DEFAULT_M = 3.0
D0_MIN_M = 1.5
D0_MAX_M = 5.0
# Net recharge (m/d) treated as "wet" for DTW scaling (~730 mm/yr)
WET_NET_M_PER_D = 0.002
STREAM_CHANNEL_DEPTH_M = 0.25
THIN_FILM_M = 1.0e-4
BEDROCK_EPS_M = 0.01
MAX_LAKE_DEPTH_M = 50.0

GWF_INITIAL_HEADS_CSV = "GWF_InitialHeads.csv"
SWF_INITIAL_HEADS_CSV = "SWF_InitialHeads.csv"


@dataclass
class HydroIC:
    """Planform GWF heads and SWF depths/heads (one value per template node)."""

    gwf_head: np.ndarray
    swf_depth: np.ndarray
    swf_head: np.ndarray
    d0_m: float
    n_drain: int
    n_stream: int
    n_lake: int


def upland_dtw_m(
    lta: dict | None = None,
    *,
    d0_default: float = D0_DEFAULT_M,
    d0_min: float = D0_MIN_M,
    d0_max: float = D0_MAX_M,
    wet_net: float = WET_NET_M_PER_D,
) -> float:
    """Climate-scaled upland depth-to-water (m): wetter LTA net RCH → shallower DTW."""
    if not lta:
        return float(d0_default)
    net, _ = net_recharge_m_per_d(lta)
    if wet_net <= 0:
        return float(d0_default)
    frac = min(1.0, max(0.0, float(net) / float(wet_net)))
    return float(d0_max - frac * (d0_max - d0_min))


def nearest_drain_heads(
    xy: np.ndarray,
    drain_xy: np.ndarray,
    drain_h: np.ndarray,
) -> np.ndarray:
    """Nearest-neighbour head field from drain anchors; NaN if no drains."""
    n = len(xy)
    if len(drain_xy) == 0 or len(drain_h) == 0:
        return np.full(n, np.nan, dtype=float)
    tree = cKDTree(np.asarray(drain_xy, dtype=float))
    _, idx = tree.query(np.asarray(xy, dtype=float), k=1)
    return np.asarray(drain_h, dtype=float)[np.asarray(idx, dtype=int)]


def drain_anchored_heads(
    z_ground: np.ndarray,
    z_bedrock: np.ndarray,
    h_drain: np.ndarray,
    *,
    d0: float = D0_DEFAULT_M,
    bedrock_eps: float = BEDROCK_EPS_M,
) -> np.ndarray:
    """``h = min(z_ground, max(bedrock+eps, min(h_upland, h_drain)))``; missing drains → upland only."""
    z_g = np.asarray(z_ground, dtype=float)
    z_b = np.asarray(z_bedrock, dtype=float)
    h_upland = z_g - float(d0)
    floor = z_b + float(bedrock_eps)
    h = np.minimum(h_upland, np.asarray(h_drain, dtype=float))
    # Nodes without a drain use upland only
    missing = ~np.isfinite(h)
    h = np.where(missing, h_upland, h)
    h = np.maximum(floor, h)
    h = np.minimum(z_g, h)
    return h


def swf_initial_depths(
    z_ground: np.ndarray,
    *,
    stream_mask: np.ndarray | None = None,
    lake_water_level: np.ndarray | None = None,
    stream_depth: float = STREAM_CHANNEL_DEPTH_M,
    thin_film: float = THIN_FILM_M,
    max_lake_depth: float = MAX_LAKE_DEPTH_M,
) -> np.ndarray:
    """Lake depth = water_level − bed; stream nodes a channel depth; else thin film."""
    n = len(z_ground)
    depth = np.full(n, float(thin_film), dtype=float)
    if stream_mask is not None:
        sm = np.asarray(stream_mask, dtype=bool)
        depth[sm] = float(stream_depth)
    if lake_water_level is not None:
        wl = np.asarray(lake_water_level, dtype=float)
        in_lake = np.isfinite(wl)
        if in_lake.any():
            lake_d = np.clip(wl - np.asarray(z_ground, dtype=float), float(thin_film), float(max_lake_depth))
            depth = np.where(in_lake, lake_d, depth)
    return depth


def swf_head_and_depth(
    z_ground: np.ndarray,
    *,
    stream_mask: np.ndarray | None = None,
    lake_water_level: np.ndarray | None = None,
    stream_depth: float = STREAM_CHANNEL_DEPTH_M,
    thin_film: float = THIN_FILM_M,
    max_lake_depth: float = MAX_LAKE_DEPTH_M,
) -> tuple[np.ndarray, np.ndarray]:
    """SWF head and depth, one value per node of the mesh the SWF domain uses.

    Lakes use the spill water level. Stream nodes get a channel depth above the bed.
    Everywhere else is a thin film on the ground elevation.
    """
    z_g = np.asarray(z_ground, dtype=float)
    depth = swf_initial_depths(
        z_g,
        stream_mask=stream_mask,
        lake_water_level=lake_water_level,
        stream_depth=stream_depth,
        thin_film=thin_film,
        max_lake_depth=max_lake_depth,
    )
    head = z_g + depth
    if lake_water_level is not None:
        wl = np.asarray(lake_water_level, dtype=float)
        head = np.where(np.isfinite(wl), wl, head)
    return head, depth


def compute_hydro_ic(
    xy: np.ndarray,
    z_ground: np.ndarray,
    z_bedrock: np.ndarray,
    *,
    stream_mask: np.ndarray | None = None,
    lake_water_level: np.ndarray | None = None,
    lta: dict | None = None,
    d0: float | None = None,
    stream_channel_depth: float = STREAM_CHANNEL_DEPTH_M,
    thin_film: float = THIN_FILM_M,
    bedrock_eps: float = BEDROCK_EPS_M,
    max_lake_depth: float = MAX_LAKE_DEPTH_M,
) -> HydroIC:
    """Build planform GWF heads and SWF depths from drains (streams + lakes) and upland DTW."""
    xy = np.asarray(xy, dtype=float)
    z_g = np.asarray(z_ground, dtype=float)
    z_b = np.asarray(z_bedrock, dtype=float)
    n = len(z_g)
    if len(xy) != n or len(z_b) != n:
        raise ValueError("xy, z_ground and z_bedrock must have the same length")

    d0_m = float(d0) if d0 is not None else upland_dtw_m(lta)
    sm = np.zeros(n, dtype=bool) if stream_mask is None else np.asarray(stream_mask, dtype=bool)
    wl = np.full(n, np.nan, dtype=float) if lake_water_level is None else np.asarray(lake_water_level, dtype=float)
    in_lake = np.isfinite(wl)

    drain_xy: list[list[float]] = []
    drain_h: list[float] = []
    for i in np.flatnonzero(sm):
        # GWF drain stage ≈ DEM at the channel (SWF keeps a separate channel depth).
        drain_xy.append([float(xy[i, 0]), float(xy[i, 1])])
        drain_h.append(float(z_g[i]))
    for i in np.flatnonzero(in_lake):
        drain_xy.append([float(xy[i, 0]), float(xy[i, 1])])
        drain_h.append(float(wl[i]))

    h_nn = nearest_drain_heads(xy, np.asarray(drain_xy, dtype=float).reshape(-1, 2), np.asarray(drain_h, dtype=float))
    gwf_head = drain_anchored_heads(z_g, z_b, h_nn, d0=d0_m, bedrock_eps=bedrock_eps)
    # Pin drains: streams at land/DEM stage; lakes at spill water level (bed may be below after bathymetry).
    if sm.any():
        gwf_head = np.where(sm, z_g, gwf_head)
    if in_lake.any():
        gwf_head = np.where(in_lake, wl, gwf_head)
    gwf_head = np.maximum(z_b + float(bedrock_eps), gwf_head)
    swf_head, swf_depth = swf_head_and_depth(
        z_g,
        stream_mask=sm,
        lake_water_level=wl,
        stream_depth=stream_channel_depth,
        thin_film=thin_film,
        max_lake_depth=max_lake_depth,
    )
    return HydroIC(
        gwf_head=gwf_head,
        swf_depth=swf_depth,
        swf_head=swf_head,
        d0_m=d0_m,
        n_drain=len(drain_h),
        n_stream=int(sm.sum()),
        n_lake=int(in_lake.sum()),
    )


def expand_gwf_heads_ncv(h_planform: np.ndarray, n_node_layers: int) -> np.ndarray:
    """Repeat planform heads for each NCV node layer (layer-major, nodes innermost)."""
    if n_node_layers < 1:
        raise ValueError(f"n_node_layers must be >= 1, got {n_node_layers}")
    h = np.asarray(h_planform, dtype=float)
    return np.tile(h, int(n_node_layers))


def write_initial_heads_csv(path: Path, heads: np.ndarray, header: str, *, per_line: int = 5) -> Path:
    """MUT ``initial head from csv file`` layout: one header line, then free-format heads."""
    path.parent.mkdir(parents=True, exist_ok=True)
    vals = np.asarray(heads, dtype=float).ravel()
    lines = [header]
    for i in range(0, len(vals), per_line):
        chunk = vals[i : i + per_line]
        lines.append("".join(f"{v:24.16g}" for v in chunk))
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return path


def read_nchos_mask(path: Path, n_nodes: int | None = None) -> np.ndarray:
    """Read a MUT ``.nchos`` file into a bool mask (``.TRUE.`` = -1)."""
    with open(path, "rb") as f:
        # header record
        (hlen,) = struct.unpack("<i", f.read(4))
        f.read(hlen)
        (hlen2,) = struct.unpack("<i", f.read(4))
        if hlen != hlen2:
            raise ValueError(f"Corrupt .nchos header markers in {path}")
        (dlen,) = struct.unpack("<i", f.read(4))
        raw = f.read(dlen)
        (dlen2,) = struct.unpack("<i", f.read(4))
        if dlen != dlen2:
            raise ValueError(f"Corrupt .nchos data markers in {path}")
    if dlen % 4 != 0:
        raise ValueError(f"Unexpected .nchos payload size {dlen} in {path}")
    flags = np.frombuffer(raw, dtype="<i4")
    if n_nodes is not None and len(flags) != n_nodes:
        raise ValueError(f".nchos length {len(flags)} != n_nodes {n_nodes} ({path})")
    return flags == -1


def stream_mask_from_nchos(nchos_files: list[Path], n_nodes: int) -> np.ndarray:
    """OR of stream-level / Streams ``.nchos`` masks (skips Outlet)."""
    mask = np.zeros(n_nodes, dtype=bool)
    for path in nchos_files:
        name = path.name
        if "Outlet" in name:
            continue
        if "Stream level" not in name and not name.endswith(".nchos.Streams"):
            continue
        try:
            mask |= read_nchos_mask(path, n_nodes)
        except (OSError, ValueError):
            continue
    return mask


def lake_water_levels_at_nodes(
    xy: np.ndarray,
    lakes_path: Path,
    epsg: int,
) -> tuple[np.ndarray, list[str]]:
    """Per-node lake water level (NaN if not inside a corrected lake). Uses OGR."""
    from osgeo import ogr, osr

    warnings: list[str] = []
    n = len(xy)
    out = np.full(n, np.nan, dtype=float)
    if not lakes_path.is_file():
        warnings.append(f"Hydro IC: no lakes file ({lakes_path.name}); stream/upland drains only")
        return out, warnings

    data = json.loads(lakes_path.read_text(encoding="utf-8"))
    src = osr.SpatialReference()
    src.ImportFromEPSG(4326)
    src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(int(epsg))
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    to_grid = osr.CoordinateTransformation(src, dst)

    lakes: list[tuple[float, ogr.Geometry]] = []
    for feat in data.get("features") or []:
        props = feat.get("properties") or {}
        if props.get("method") == "skipped":
            continue
        wl = props.get("water_level_m")
        if wl is None:
            continue
        try:
            level = float(wl)
        except (TypeError, ValueError):
            continue
        if not np.isfinite(level):
            continue
        geom_json = feat.get("geometry")
        if not geom_json:
            continue
        geom = ogr.CreateGeometryFromJson(json.dumps(geom_json))
        if geom is None or geom.IsEmpty():
            continue
        geom = geom.Clone()
        geom.Transform(to_grid)
        if not geom.IsValid():
            geom = geom.MakeValid()
        lakes.append((level, geom))

    if not lakes:
        warnings.append("Hydro IC: lakes.geojson has no corrected lakes with water_level_m")
        return out, warnings

    for i, (x, y) in enumerate(xy):
        pt = ogr.Geometry(ogr.wkbPoint)
        pt.AddPoint(float(x), float(y))
        # Prefer the first containing lake (typically one); last wins if overlap
        for level, geom in lakes:
            if geom.Contains(pt) or geom.Intersects(pt):
                out[i] = level
    return out, warnings
