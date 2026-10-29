"""SWF drain-return (DRT) flow control structures for recognized dams.

Writes ``SWF_FlowControlStructures.instructions`` for MUT ``swf drain return``:
upstream = deepest bathymetry cell of the dam's lake; downstream = first stream
vertex outside that lake; crest = published target then DEM lake level.
"""

from __future__ import annotations

import json
from dataclasses import dataclass
from pathlib import Path
from typing import TYPE_CHECKING, Protocol

import numpy as np

if TYPE_CHECKING:
    from .project import MeshSpec, Project
    from .streams import StreamPath

INSTRUCTIONS_NAME = "SWF_FlowControlStructures.instructions"
DEFAULT_CONDUCTANCE = 1.0e3
RFPROP = 1.0
# Stream vertex must clear this lake buffer (m) to count as downstream of the dam
LAKE_EXIT_BUFFER_M = 25.0


@dataclass(frozen=True)
class FlowControlStructure:
    dam_name: str
    lake_name: str
    crest_m: float
    crest_source: str
    x_up: float
    y_up: float
    z_up: float
    x_down: float
    y_down: float
    z_down: float
    conductance: float = DEFAULT_CONDUCTANCE
    rfprop: float = RFPROP


def crest_elevation(dam: dict) -> tuple[float, str] | None:
    """Crest from target then DEM. Returns ``(elevation_m, source_label)`` or None."""
    target = dam.get("target") or {}
    if isinstance(target, dict):
        for key, label in (
            ("maximum_high_m", "maximum_high_m"),
            ("normal_high_m", "normal_high_m"),
        ):
            val = target.get(key)
            if val is None:
                continue
            try:
                elev = float(val)
            except (TypeError, ValueError):
                continue
            if np.isfinite(elev):
                return elev, label
        targets = target.get("targets") or []
        elevs: list[float] = []
        for row in targets:
            if not isinstance(row, dict):
                continue
            try:
                e = float(row.get("elevation_m"))
            except (TypeError, ValueError):
                continue
            if np.isfinite(e):
                elevs.append(e)
        if elevs:
            return max(elevs), "max_of_targets"
    dem = dam.get("dem_level_m")
    if dem is not None:
        try:
            elev = float(dem)
        except (TypeError, ValueError):
            elev = float("nan")
        if np.isfinite(elev):
            return elev, "dem_level_m"
    return None


def load_matched_dams(sources_json: Path) -> list[dict]:
    """Matched dams from regional ``sources.json`` stats (``lake`` non-empty)."""
    if not sources_json.is_file():
        return []
    data = json.loads(sources_json.read_text(encoding="utf-8"))
    stats = data.get("stats") or data
    dams_block = stats.get("dams") or {}
    dams = dams_block.get("dams") if isinstance(dams_block, dict) else None
    if dams is None and isinstance(data.get("dams"), list):
        dams = data["dams"]
    out: list[dict] = []
    for d in dams or []:
        if not isinstance(d, dict):
            continue
        lake = str(d.get("lake") or "").strip()
        if lake:
            out.append(d)
    return out


def instructions_text(structures: list[FlowControlStructure]) -> str:
    lines = [
        "! SWF flow control structures (DRT drain return at recognized dams)",
        f"! {len(structures)} dam(s); conductance={DEFAULT_CONDUCTANCE:g}; RFPROP={RFPROP:g}",
        "active domain",
        "swf",
    ]
    for s in structures:
        lines += [
            f"! Dam: {s.dam_name}  lake={s.lake_name}  crest={s.crest_m:.3f}  ({s.crest_source})",
            "clear chosen cells",
            "choose cell at xyz",
            f"  {s.x_up:.6f} {s.y_up:.6f} {s.z_up:.6f}",
            "swf drain return",
            f"  {s.crest_m:.6f}",
            f"  {s.conductance:.6g}",
            f"  {s.x_down:.6f} {s.y_down:.6f} {s.z_down:.6f}",
            f"  {s.rfprop:.6g}",
        ]
    lines.append("")
    return "\n".join(lines)


def write_flow_control_instructions(path: Path, structures: list[FlowControlStructure]) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(instructions_text(structures), encoding="utf-8")
    return path


def _same_name(a: str, b: str) -> bool:
    """Loose name match (same rules as ``dams._same_name``)."""
    import re

    noise = {"dam", "dams", "reservoir", "lake", "marsh", "weir", "the", "of", "pond", "conservation", "area"}

    def tokens(name: str) -> set[str]:
        words = re.findall(r"[a-z]+", re.sub(r"['\u2019]", "", name.lower()))
        stems = {w[:-1] if len(w) > 3 and w.endswith("s") else w for w in words}
        return stems - noise

    ta, tb = tokens(a), tokens(b)
    return bool(ta) and bool(tb) and (ta <= tb or tb <= ta)


def _transform_wgs84_to(epsg: int):
    from osgeo import osr

    src = osr.SpatialReference()
    src.ImportFromEPSG(4326)
    src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(epsg)
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    return osr.CoordinateTransformation(src, dst)


def _load_lakes_by_key(path: Path, epsg: int) -> list[tuple[dict, object]]:
    """Corrected lakes with geometry in project CRS (named preferred for matching)."""
    from osgeo import ogr

    data = json.loads(path.read_text(encoding="utf-8"))
    to_grid = _transform_wgs84_to(epsg)
    out: list[tuple[dict, object]] = []
    for feat in data.get("features") or []:
        props = feat.get("properties") or {}
        if props.get("method") == "skipped":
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


def _match_lake(
    dam: dict,
    lakes: list[tuple[dict, object]],
) -> tuple[dict, object] | None:
    osm = str(dam.get("lake_osm_id") or "").strip()
    if osm:
        for props, geom in lakes:
            if str(props.get("osm_id") or "").strip() == osm:
                return props, geom
    lake_name = str(dam.get("lake") or "").strip()
    if lake_name:
        for props, geom in lakes:
            name = str(props.get("name") or "").strip()
            if name and (_same_name(lake_name, name) or lake_name.casefold() == name.casefold()):
                return props, geom
    return None


class _HasCoords(Protocol):
    coords: np.ndarray


def _downstream_outside_lake(
    paths: list[_HasCoords],
    dam_xy: tuple[float, float],
    lake_geom: object,
) -> tuple[float, float] | None:
    """First stream vertex downstream of the dam that lies outside the lake."""
    from osgeo import ogr

    if not paths:
        return None
    dx, dy = dam_xy
    buffered = lake_geom.Buffer(LAKE_EXIT_BUFFER_M) if lake_geom is not None else None  # type: ignore[union-attr]

    best_i = -1
    best_dist = float("inf")
    best_path: _HasCoords | None = None
    for path in paths:
        coords = np.asarray(path.coords, dtype=float)
        if len(coords) < 2:
            continue
        d2 = (coords[:, 0] - dx) ** 2 + (coords[:, 1] - dy) ** 2
        i = int(np.argmin(d2))
        dist = float(np.sqrt(d2[i]))
        if dist < best_dist:
            best_dist = dist
            best_i = i
            best_path = path
    if best_path is None or best_i < 0:
        return None

    coords = np.asarray(best_path.coords, dtype=float)
    for j in range(best_i, len(coords)):
        x, y = float(coords[j, 0]), float(coords[j, 1])
        pt = ogr.Geometry(ogr.wkbPoint)
        pt.AddPoint(x, y)
        inside = False
        if buffered is not None:
            inside = bool(buffered.Contains(pt) or buffered.Intersects(pt))
        elif lake_geom is not None:
            inside = bool(lake_geom.Contains(pt) or lake_geom.Intersects(pt))  # type: ignore[union-attr]
        if not inside:
            return x, y
    # Path end still inside lake: use last vertex only if it differs from dam snap
    x, y = float(coords[-1, 0]), float(coords[-1, 1])
    if (x - dx) ** 2 + (y - dy) ** 2 > (LAKE_EXIT_BUFFER_M ** 2):
        return x, y
    return None


def find_flow_control_structures(
    project: Project,
    spec: MeshSpec,
    *,
    sources_json: Path | None = None,
    lakes_path: Path | None = None,
    depth_path: Path | None = None,
) -> tuple[list[FlowControlStructure], list[str]]:
    """Build DRT dam structures for matched dams; returns ``(structures, warnings)``."""
    from .bathymetry import _label_lakes
    from .cln_export import load_stream_paths
    from .lake_obs import deepest_cell, grid_from_geotiff
    from .raster import read_array

    warnings: list[str] = []
    sources_json = sources_json or (project.surfaces_dir / "sources.json")
    lakes_path = lakes_path or (project.surfaces_dir / "lakes.geojson")
    depth_path = depth_path or (project.surfaces_dir / "lake_depth.tif")

    dams = load_matched_dams(sources_json)
    if not dams:
        warnings.append("Flow control structures: no matched dams in sources.json")
        return [], warnings
    if not lakes_path.is_file():
        warnings.append(f"Flow control structures skipped: missing {lakes_path.name}")
        return [], warnings
    if not depth_path.is_file():
        warnings.append(f"Flow control structures skipped: missing {depth_path.name}")
        return [], warnings

    try:
        paths = load_stream_paths(project, spec)
    except (FileNotFoundError, ValueError, OSError) as exc:
        warnings.append(f"Flow control structures skipped: {exc}")
        return [], warnings
    if not paths:
        warnings.append("Flow control structures skipped: no ranked stream paths")
        return [], warnings

    epsg = project.epsg
    grid = grid_from_geotiff(depth_path, epsg=epsg)
    lakes = _load_lakes_by_key(lakes_path, grid.epsg)
    if not lakes:
        warnings.append("Flow control structures: no corrected lakes with bathymetry")
        return [], warnings

    depth = read_array(depth_path)
    if depth.shape != (grid.height, grid.width):
        warnings.append(
            f"Flow control structures skipped: depth shape {depth.shape} != grid "
            f"({grid.height}, {grid.width})"
        )
        return [], warnings

    # Label all lakes (including unnamed) so osm_id matches still get a deepest cell
    labels = _label_lakes(lakes, grid)
    to_grid = _transform_wgs84_to(grid.epsg)

    structures: list[FlowControlStructure] = []
    for dam in dams:
        name = str(dam.get("name") or "(unnamed dam)").strip() or "(unnamed dam)"
        crest = crest_elevation(dam)
        if crest is None:
            warnings.append(f"Flow control: skip {name} (no crest elevation)")
            continue
        crest_m, crest_src = crest
        hit_lake = _match_lake(dam, lakes)
        if hit_lake is None:
            warnings.append(f"Flow control: skip {name} (lake '{dam.get('lake')}' not in lakes.geojson)")
            continue
        props, lake_geom = hit_lake
        lake_idx = lakes.index(hit_lake) + 1
        mask = labels == lake_idx
        wl = float(props["water_level_m"])
        deep = deepest_cell(depth, mask, grid, wl)
        if deep is None:
            warnings.append(f"Flow control: skip {name} (no deepest cell in lake)")
            continue
        x_up, y_up, _z_bot, _d = deep
        z_up = wl

        # Dam location in project CRS
        from osgeo import ogr

        pt = ogr.Geometry(ogr.wkbPoint)
        pt.AddPoint(float(dam["lon"]), float(dam["lat"]))
        pt.Transform(to_grid)
        dam_xy = (pt.GetX(), pt.GetY())

        down = _downstream_outside_lake(paths, dam_xy, lake_geom)
        if down is None:
            warnings.append(f"Flow control: skip {name} (no downstream stream node outside lake)")
            continue
        x_down, y_down = down
        if (x_down - x_up) ** 2 + (y_down - y_up) ** 2 < 1.0:
            warnings.append(f"Flow control: skip {name} (upstream and downstream coincide)")
            continue

        lake_label = str(props.get("name") or dam.get("lake") or "").strip() or "(unnamed)"
        structures.append(
            FlowControlStructure(
                dam_name=name,
                lake_name=lake_label,
                crest_m=crest_m,
                crest_source=crest_src,
                x_up=x_up,
                y_up=y_up,
                z_up=z_up,
                x_down=x_down,
                y_down=y_down,
                z_down=wl,
            )
        )

    if not structures:
        warnings.append("Flow control structures: no dam produced a valid SWF→SWF structure")
    return structures, warnings
