"""SWF observation points at the deepest bathymetry cell of each named corrected lake."""

from __future__ import annotations

import json
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import numpy as np
import shapely
from osgeo import gdal, ogr, osr
from shapely import wkt as shapely_wkt

from .bathymetry import _label_lakes
from .geo import Grid
from .raster import read_array

INSTRUCTIONS_NAME = "SWF_LakeLevelObservationPoints.instructions"
# Matches GeneralRoutines.f90 MAX_OBS
MAX_OBS = 1000
# usgs_1 OBS(FORMATTED) Tecplot lines overflow an internal WRITE buffer beyond ~50 SWF sites
MAX_LAKE_LEVEL_OBS = 50


@dataclass(frozen=True)
class LakeObsPoint:
    name: str
    x: float
    y: float
    z: float
    max_depth_m: float = 0.0
    method: str = ""
    area_ha: float = 0.0


def is_named_lake(name: object) -> bool:
    """True when the lake has a real OpenStreetMap name (not blank or ``(unnamed)``)."""
    text = str(name or "").strip()
    return bool(text) and text.casefold() != "(unnamed)"


def point_in_boundary(x: float, y: float, boundary: Any) -> bool:
    """True when ``(x, y)`` lies in or on the model outer boundary polygon."""
    if boundary is None:
        return True
    # covers includes the boundary; contains_xy is interior-only
    return bool(boundary.covers(shapely.Point(float(x), float(y))))


def _ogr_to_shapely(geom: ogr.Geometry):
    return shapely_wkt.loads(geom.ExportToWkt())


def uniquify_names(names: list[str]) -> list[str]:
    """First occurrence keeps the name; later duplicates become ``Name (2)``, ``Name (3)``, …"""
    seen: dict[str, int] = {}
    out: list[str] = []
    for raw in names:
        base = (raw or "").strip() or "(unnamed)"
        n = seen.get(base, 0) + 1
        seen[base] = n
        out.append(base if n == 1 else f"{base} ({n})")
    return out


def select_lake_obs_by_area(
    points: list[LakeObsPoint],
    limit: int = MAX_LAKE_LEVEL_OBS,
) -> list[LakeObsPoint]:
    """Largest lakes first by ``area_ha``; keep at most ``limit`` points (stable for ties)."""
    if limit <= 0:
        return []
    ranked = sorted(points, key=lambda p: (-float(p.area_ha), p.name))
    return ranked[:limit]


def deepest_cell(
    depth: np.ndarray,
    mask: np.ndarray,
    grid: Grid,
    water_level_m: float,
    boundary: Any = None,
) -> tuple[float, float, float, float] | None:
    """Return ``(x, y, z_bottom, depth_m)`` at the deepest finite cell under ``mask``, or None.

    When ``boundary`` is set, only cells whose centres lie inside (or within half a cell of)
    the model outer boundary are considered.
    """
    d = np.where(mask, depth, np.nan)
    if boundary is not None and np.isfinite(d).any():
        rows, cols = np.nonzero(np.isfinite(d))
        xs = grid.xmin + (cols + 0.5) * grid.res
        ys = grid.ymax - (rows + 0.5) * grid.res
        region = boundary.buffer(0.5 * grid.res)
        inside = shapely.contains_xy(region, xs, ys)
        if not np.any(inside):
            return None
        d = d.copy()
        d[rows[~inside], cols[~inside]] = np.nan
    if not np.isfinite(d).any():
        return None
    r, c = np.unravel_index(int(np.nanargmax(d)), d.shape)
    depth_m = float(d[r, c])
    if not np.isfinite(depth_m) or depth_m <= 0:
        return None
    x = grid.xmin + (c + 0.5) * grid.res
    y = grid.ymax - (r + 0.5) * grid.res
    z = float(water_level_m) - depth_m
    return x, y, z, depth_m


def instructions_text(points: list[LakeObsPoint]) -> str:
    """MUT include body: SWF ``observation point`` entries (inline names support spaces)."""
    lines = [
        "! SWF lake-level observation points (deepest bathymetry cell)",
        f"! {len(points)} lake(s), largest by area (capped at {MAX_LAKE_LEVEL_OBS})",
        "active domain",
        "swf",
    ]
    for p in points:
        lines += [
            "    observation point",
            f"    {p.name}",
            f"    {p.x:.6f} {p.y:.6f} {p.z:.6f}",
        ]
    lines.append("")
    return "\n".join(lines)


def write_swf_lake_level_obs_instructions(path: Path, points: list[LakeObsPoint]) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(instructions_text(points), encoding="utf-8")
    return path


def grid_from_geotiff(path: Path, epsg: int | None = None) -> Grid:
    """Build a ``Grid`` from a GeoTIFF geotransform; ``epsg`` overrides the file CRS when set."""
    ds = gdal.Open(str(path))
    if ds is None:
        raise FileNotFoundError(f"Cannot open {path}")
    gt = ds.GetGeoTransform()
    width, height = ds.RasterXSize, ds.RasterYSize
    xmin, res, _, ymax, _, yres = gt
    if abs(res + yres) > 1e-9 * max(abs(res), 1.0) and abs(res) != abs(yres):
        # Allow north-up rasters with yres = -res
        pass
    cell = abs(res)
    ymin = ymax + yres * height
    code = epsg
    if code is None:
        srs = ds.GetSpatialRef()
        if srs is not None:
            srs.AutoIdentifyEPSG()
            auth = srs.GetAuthorityCode(None)
            if auth:
                code = int(auth)
    if not code:
        raise ValueError(f"No EPSG code for {path}; pass epsg= explicitly")
    return Grid(int(code), float(xmin), float(ymin), float(xmin + cell * width), float(ymax), float(cell))


def _load_applied_lakes(path: Path, epsg: int) -> list[tuple[dict, ogr.Geometry]]:
    """Named lakes with determined bathymetry from ``lakes.geojson``, geometries in ``epsg``.

    Unnamed lakes (blank name or ``(unnamed)``) are omitted so observation points stay sparse.
    """
    data = json.loads(path.read_text(encoding="utf-8"))
    src = osr.SpatialReference()
    src.ImportFromEPSG(4326)
    src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(epsg)
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    to_grid = osr.CoordinateTransformation(src, dst)
    out: list[tuple[dict, ogr.Geometry]] = []
    for feat in data.get("features") or []:
        props = feat.get("properties") or {}
        if props.get("method") == "skipped":
            continue
        if not is_named_lake(props.get("name")):
            continue
        try:
            max_d = float(props.get("max_depth_m") or 0.0)
        except (TypeError, ValueError):
            continue
        if not np.isfinite(max_d) or max_d <= 0:
            continue
        wl = props.get("water_level_m")
        if wl is None:
            continue
        try:
            float(wl)
        except (TypeError, ValueError):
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
        out.append((props, geom))
    return out


def find_lake_level_obs_points(
    lakes_path: Path,
    depth_path: Path,
    *,
    epsg: int | None = None,
    boundary: Any = None,
) -> tuple[list[LakeObsPoint], list[str]]:
    """Deepest-cell SWF observation points for named bathymetry-corrected lakes.

    Returns ``(points, warnings)``. Empty points when inputs are missing or no lake qualifies.
    Unnamed lakes are never included. When ``boundary`` (model outer polygon in the project CRS)
    is given, only lakes that intersect it are considered, and the deepest cell must lie inside it
    (excludes Great Lakes and other water bodies outside the watershed).
    """
    warnings: list[str] = []
    if not lakes_path.is_file():
        warnings.append(f"Lake observation points skipped: missing {lakes_path.name}")
        return [], warnings
    if not depth_path.is_file():
        warnings.append(f"Lake observation points skipped: missing {depth_path.name}")
        return [], warnings

    grid = grid_from_geotiff(depth_path, epsg=epsg)
    lakes = _load_applied_lakes(lakes_path, grid.epsg)
    if boundary is not None:
        lakes = [(props, geom) for props, geom in lakes if boundary.intersects(_ogr_to_shapely(geom))]
    if not lakes:
        warnings.append(
            "Lake observation points: no named lakes with determined bathymetry "
            "inside the model outer boundary (unnamed lakes are skipped)"
        )
        return [], warnings

    depth = read_array(depth_path)
    if depth.shape != (grid.height, grid.width):
        warnings.append(
            f"Lake observation points skipped: depth raster shape {depth.shape} "
            f"!= grid ({grid.height}, {grid.width})"
        )
        return [], warnings

    labels = _label_lakes(lakes, grid)
    raw_names = [str(props.get("name")).strip() for props, _ in lakes]
    names = uniquify_names(raw_names)
    points: list[LakeObsPoint] = []
    for i, ((props, _), name) in enumerate(zip(lakes, names), start=1):
        mask = labels == i
        if not mask.any():
            continue
        wl = float(props["water_level_m"])
        hit = deepest_cell(depth, mask, grid, wl, boundary=boundary)
        if hit is None:
            continue
        x, y, z, dmax = hit
        try:
            area_ha = float(props.get("area_ha") or 0.0)
        except (TypeError, ValueError):
            area_ha = 0.0
        if not np.isfinite(area_ha):
            area_ha = 0.0
        points.append(
            LakeObsPoint(
                name=name,
                x=x,
                y=y,
                z=z,
                max_depth_m=dmax,
                method=str(props.get("method") or ""),
                area_ha=area_ha,
            )
        )

    n_before = len(points)
    limit = min(MAX_LAKE_LEVEL_OBS, MAX_OBS)
    if n_before > MAX_OBS:
        warnings.append(
            f"Lake observation points capped at {MAX_OBS} (had {n_before}; MUT MAX_OBS limit)"
        )
    elif n_before > MAX_LAKE_LEVEL_OBS:
        warnings.append(
            f"Lake observation points capped at {MAX_LAKE_LEVEL_OBS} largest by area "
            f"(had {n_before}; usgs_1 OBS Tecplot line limit)"
        )
    points = select_lake_obs_by_area(points, limit)
    if not points:
        warnings.append("Lake observation points: no deepest cell found for any corrected lake")
    return points, warnings
