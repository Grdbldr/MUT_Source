"""SWF drain-return (DRT) flow control structures for recognized dams.

Writes ``SWF_FlowControlStructures.instructions`` for MUT ``swf drain return``.
The sink is the single mesh node inside the dam's lake that is nearest the
control structure and whose ground elevation is below the winter operating level.
That winter level is the drain elevation for the spin-up. The recipient is the
digitized return point, or the first ranked-stream vertex outside the lake.
"""

from __future__ import annotations

import json
from calendar import monthrange
from dataclasses import dataclass
from pathlib import Path
from typing import TYPE_CHECKING, Protocol

import numpy as np

if TYPE_CHECKING:
    from .project import MeshSpec, Project
    from .streams import StreamPath

INSTRUCTIONS_NAME = "SWF_FlowControlStructures.instructions"
DEFAULT_CONDUCTANCE = 1.0e6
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
    invert_m: float | None = None
    invert_source: str = ""
    crest_xy: tuple[tuple[float, float], ...] = ()
    summer_level_m: float | None = None
    winter_from: str = ""
    winter_to: str = ""
    summer_from: str = ""
    summer_to: str = ""


def seasonal_dam_status(structure: FlowControlStructure) -> str:
    """``seasonal`` when both levels and both date windows are set.

    ``incomplete`` means both levels are set but a date window is missing.
    Anything else stays at the single drain elevation.
    """
    from .manual_dams import normalize_mmdd

    summer = structure.summer_level_m
    has_summer = summer is not None and np.isfinite(float(summer))
    has_winter = structure.crest_source == "winter_level_m" and np.isfinite(structure.crest_m)
    dates = [
        normalize_mmdd(structure.winter_from),
        normalize_mmdd(structure.winter_to),
        normalize_mmdd(structure.summer_from),
        normalize_mmdd(structure.summer_to),
    ]
    if has_winter and has_summer and all(dates):
        return "seasonal"
    if has_winter and has_summer:
        return "incomplete"
    return "constant"


def _md(text: str) -> tuple[int, int]:
    month, day = text.split("-", 1)
    return int(month), int(day)


def _in_window(month: int, day: int, start: tuple[int, int], end: tuple[int, int]) -> bool:
    """Inclusive month-day window. A start after the end wraps across the new year."""
    key = (month, day)
    if start <= end:
        return start <= key <= end
    return key >= start or key <= end


def season_drain_elevation(
    year: int,
    month: int,
    winter_m: float,
    summer_m: float,
    winter_from: str,
    winter_to: str,
    summer_from: str,
    summer_to: str,
) -> tuple[float, str]:
    """Elevation for one calendar month, and why it was chosen.

    The season with more days in the month wins. A tie, or a month outside
    both windows, uses the winter level (``tie`` or ``outside``).
    """
    from .manual_dams import normalize_mmdd

    dates = [normalize_mmdd(item) for item in (winter_from, winter_to, summer_from, summer_to)]
    if not all(dates):
        return float(winter_m), "incomplete"
    w0, w1, s0, s1 = (_md(item) for item in dates)
    n_days = monthrange(int(year), int(month))[1]
    summer_days = 0
    winter_days = 0
    for day in range(1, n_days + 1):
        if _in_window(month, day, s0, s1):
            summer_days += 1
        if _in_window(month, day, w0, w1):
            winter_days += 1
    if summer_days > winter_days:
        return float(summer_m), "summer"
    if summer_days == 0 and winter_days == 0:
        return float(winter_m), "outside"
    return float(winter_m), "winter"


def _finite(value) -> float | None:
    if value is None:
        return None
    try:
        number = float(value)
    except (TypeError, ValueError):
        return None
    if not np.isfinite(number):
        return None
    return number


def crest_elevation(dam: dict) -> tuple[float, str] | None:
    """Crest from the inventory control stage, else published target, else DEM.

    Returns ``(elevation_m, source_label)`` or None. The invert is not used as the crest.
    """
    control = _finite(dam.get("control_m"))
    if control is not None:
        return control, str(dam.get("control_source") or "control_m")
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


def _inventory_beside(sources_json: Path) -> Path:
    """``1_data/dams/control_structures.geojson`` when ``sources_json`` is ``1_data/surfaces/sources.json``."""
    return sources_json.parent.parent / "dams" / "control_structures.geojson"


def _matched(rows: list) -> list[dict]:
    out: list[dict] = []
    for dam in rows or []:
        if not isinstance(dam, dict):
            continue
        if str(dam.get("lake") or "").strip():
            out.append(dam)
    return out


def _json_field(value):
    """Parse a property that was stored as a JSON string for the GeoJSON driver."""
    if isinstance(value, str) and value[:1] in "{[":
        try:
            return json.loads(value)
        except ValueError:
            return value
    return value


def _dams_from_geojson(path: Path) -> list[dict]:
    data = json.loads(path.read_text(encoding="utf-8"))
    rows = []
    for feat in data.get("features") or []:
        props = feat.get("properties")
        if not isinstance(props, dict):
            continue
        props = dict(props)
        for key in ("levels", "target"):
            if key in props:
                props[key] = _json_field(props[key])
        rows.append(props)
    return rows


def load_matched_dams(sources_json: Path, inventory: Path | None = None) -> list[dict]:
    """Matched dams (``lake`` non-empty).

    Uses ``control_structures.geojson`` when that inventory exists and has a matched structure,
    otherwise the regional ``sources.json`` stats.
    """
    inv = inventory if inventory is not None else _inventory_beside(sources_json)
    if inv.is_file():
        matched = _matched(_dams_from_geojson(inv))
        if matched:
            return matched
    if not sources_json.is_file():
        return []
    data = json.loads(sources_json.read_text(encoding="utf-8"))
    stats = data.get("stats") or data
    dams_block = stats.get("dams") or {}
    dams = dams_block.get("dams") if isinstance(dams_block, dict) else None
    if dams is None and isinstance(data.get("dams"), list):
        dams = data["dams"]
    return _matched(dams)


def _fmt_conductance(value: float) -> str:
    number = float(value)
    if number.is_integer():
        return f"{number:.0f}"
    return f"{number:.6g}"


def instructions_text(structures: list[FlowControlStructure]) -> str:
    lines = [
        "! SWF flow control structures (DRT drain return at recognized dams)",
        f"! {len(structures)} dam(s); conductance={_fmt_conductance(DEFAULT_CONDUCTANCE)}; RFPROP={RFPROP:g}",
        "active domain",
        "swf",
    ]
    for s in structures:
        note = f"! Dam: {s.dam_name}  lake={s.lake_name}  crest={s.crest_m:.3f}  ({s.crest_source})"
        if s.summer_level_m is not None and np.isfinite(s.summer_level_m):
            note += f"  summer={s.summer_level_m:.3f}"
        if s.winter_from or s.winter_to:
            note += f"  winter_dates={s.winter_from or '?'}..{s.winter_to or '?'}"
        if s.summer_from or s.summer_to:
            note += f"  summer_dates={s.summer_from or '?'}..{s.summer_to or '?'}"
        if s.invert_m is not None and np.isfinite(s.invert_m):
            origin = f" ({s.invert_source})" if s.invert_source else ""
            note += f"  invert={s.invert_m:.3f}{origin}"
        lines += [
            note,
            "clear chosen cells",
            "choose cell at xyz",
            f"  {s.x_up:.6f} {s.y_up:.6f} {s.z_up:.6f}",
        ]
        lines += [
            "drain return name",
            f"  {s.dam_name}",
            "swf drain return",
            f"  {s.crest_m:.6f}",
            f"  {_fmt_conductance(s.conductance)}",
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


def winter_operating_level(dam: dict) -> tuple[float, str] | None:
    """Winter pool used as the spin-up drain elevation.

    Manual ``winter_level_m`` wins. Otherwise the median of the December,
    January, and February monthly medians on the control structure.
    """
    winter = _finite(dam.get("winter_level_m"))
    if winter is not None:
        return winter, "winter_level_m"
    levels = dam.get("levels")
    if isinstance(levels, str):
        levels = _json_field(levels)
    if not isinstance(levels, dict):
        return None
    monthly = levels.get("monthly_median_m") or {}
    if not isinstance(monthly, dict):
        return None
    vals: list[float] = []
    for month in ("12", "1", "2"):
        raw = monthly.get(month)
        if raw is None:
            raw = monthly.get(int(month))
        val = _finite(raw)
        if val is not None:
            vals.append(val)
    if not vals:
        return None
    return float(np.median(vals)), "winter_monthly_median"


def _merge_manual_dams(inventory: list[dict], manual: list[dict]) -> list[dict]:
    """Copy a manual winter level onto the matching inventory dam.

    A manual dam that matches an inventory name is not written again.
    """
    used: set[int] = set()
    merged: list[dict] = []
    for dam in inventory:
        row = dict(dam)
        for i, man in enumerate(manual):
            if i in used:
                continue
            if not _same_name(str(man.get("name") or ""), str(row.get("name") or "")):
                continue
            used.add(i)
            winter = _finite(man.get("winter_level_m"))
            if winter is not None:
                row["winter_level_m"] = winter
            summer = _finite(man.get("summer_level_m"))
            if summer is not None:
                row["summer_level_m"] = summer
            for key in ("winter_from", "winter_to", "summer_from", "summer_to"):
                text = str(man.get(key) or "").strip()
                if text:
                    row[key] = text
            cond = _finite(man.get("conductance"))
            if cond is not None and cond > 0:
                row["conductance"] = cond
            break
        merged.append(row)
    for i, man in enumerate(manual):
        if i not in used:
            merged.append(dict(man))
    return merged


def _control_structure_xy(dam: dict, to_grid) -> tuple[float, float] | None:
    """Control-structure point in the model CRS, or the crest midpoint."""
    lon = _finite(dam.get("lon"))
    lat = _finite(dam.get("lat"))
    if lon is not None and lat is not None and to_grid is not None:
        from osgeo import ogr

        pt = ogr.Geometry(ogr.wkbPoint)
        pt.AddPoint(lon, lat)
        pt.Transform(to_grid)
        return float(pt.GetX()), float(pt.GetY())
    x = _finite(dam.get("x"))
    y = _finite(dam.get("y"))
    if x is not None and y is not None:
        return x, y
    return None


def nearest_lake_node(
    xy,
    z,
    lake_geom,
    structure_xy: tuple[float, float],
    stage_m: float,
) -> tuple[float, float, float] | None:
    """Mesh node inside the lake, below ``stage_m``, nearest the control structure.

    Distance is horizontal. Returns ``(x, y, z)`` or None.
    """
    from osgeo import ogr

    if xy is None or z is None or lake_geom is None:
        return None
    coords = np.asarray(xy, dtype=float)
    elev = np.asarray(z, dtype=float).reshape(-1)
    if coords.ndim != 2 or coords.shape[0] != elev.shape[0] or coords.shape[1] < 2:
        return None
    below = np.flatnonzero(np.isfinite(elev) & (elev < float(stage_m)))
    if len(below) == 0:
        return None
    keep: list[int] = []
    for i in below:
        pt = ogr.Geometry(ogr.wkbPoint)
        pt.AddPoint(float(coords[i, 0]), float(coords[i, 1]))
        if bool(lake_geom.Contains(pt) or lake_geom.Intersects(pt)):
            keep.append(int(i))
    if not keep:
        return None
    chosen = np.asarray(keep, dtype=int)
    sx, sy = structure_xy
    d2 = (coords[chosen, 0] - sx) ** 2 + (coords[chosen, 1] - sy) ** 2
    i = int(chosen[int(np.argmin(d2))])
    return float(coords[i, 0]), float(coords[i, 1]), float(elev[i])


def find_flow_control_structures(
    project: Project,
    spec: MeshSpec,
    *,
    sources_json: Path | None = None,
    lakes_path: Path | None = None,
    depth_path: Path | None = None,
    xy=None,
    z_ground=None,
) -> tuple[list[FlowControlStructure], list[str]]:
    """Build DRT dam structures for matched dams; returns ``(structures, warnings)``.

    ``xy`` and ``z_ground`` are the SWF mesh nodes (the shared ground mesh when
    SWF uses that mesh). The drain elevation is the winter operating level.
    """
    from .cln_export import load_stream_paths
    from .manual_dams import manual_dams_for_flow_control

    warnings: list[str] = []
    sources_json = sources_json or (project.surfaces_dir / "sources.json")
    lakes_path = lakes_path or (project.surfaces_dir / "lakes.geojson")
    # depth_path is kept for callers. The sink is a mesh node, not a bathymetry cell.
    _ = depth_path

    inventory = load_matched_dams(sources_json)
    manual = manual_dams_for_flow_control(project)
    dams = _merge_manual_dams(inventory, manual)
    if not dams:
        warnings.append(
            "Flow control structures: no matched inventory dams or manual dams with a control stage"
        )
        return [], warnings

    if xy is None or z_ground is None:
        warnings.append("Flow control structures skipped: mesh nodes are required to place the drain cell")
        return [], warnings

    need_streams = any(not (d.get("return_xy") and len(d.get("return_xy")) >= 2) for d in dams)
    if not lakes_path.is_file():
        warnings.append(f"Flow control structures skipped: missing {lakes_path.name}")
        return [], warnings

    try:
        paths = load_stream_paths(project, spec)
    except (FileNotFoundError, ValueError, OSError) as exc:
        warnings.append(f"Flow control structures skipped: {exc}")
        return [], warnings
    if not paths and need_streams:
        warnings.append("Flow control structures skipped: no ranked stream paths")
        return [], warnings

    lakes = _load_lakes_by_key(lakes_path, project.epsg)
    to_grid = _transform_wgs84_to(project.epsg)

    structures: list[FlowControlStructure] = []
    for dam in dams:
        name = str(dam.get("name") or "(unnamed dam)").strip() or "(unnamed dam)"
        crest = crest_elevation(dam)
        if crest is None and winter_operating_level(dam) is None:
            warnings.append(f"Flow control: skip {name} (no crest elevation)")
            continue
        crest_m, crest_src = crest if crest is not None else (0.0, "")
        ret = dam.get("return_xy")
        winter = winter_operating_level(dam)
        if winter is not None:
            elev, elev_src = winter
        else:
            elev, elev_src = crest_m, crest_src
        wl = elev
        lake_geom = None
        lake_label = str(dam.get("lake") or "").strip() or "(unnamed)"
        hit_lake = _match_lake(dam, lakes) if lakes else None
        if hit_lake is not None:
            props, lake_geom = hit_lake
            lake_label = str(props.get("name") or dam.get("lake") or "").strip() or "(unnamed)"
            lake_wl = _finite(props.get("water_level_m"))
            if lake_wl is not None:
                wl = lake_wl
        if lake_geom is None:
            warnings.append(f"Flow control: skip {name} (lake not matched)")
            continue

        structure_xy = _control_structure_xy(dam, to_grid)
        if structure_xy is None:
            warnings.append(f"Flow control: skip {name} (no control-structure location)")
            continue
        node = nearest_lake_node(xy, z_ground, lake_geom, structure_xy, elev)
        if node is None:
            warnings.append(f"Flow control: skip {name} (no lake node below {elev:.3f} m)")
            continue
        x_up, y_up, z_up = node

        if ret is not None and len(ret) >= 2:
            x_down, y_down = float(ret[0]), float(ret[1])
        else:
            if not paths:
                warnings.append(f"Flow control: skip {name} (no downstream return and no ranked streams)")
                continue
            down = _downstream_outside_lake(paths, structure_xy, lake_geom)
            if down is None:
                warnings.append(f"Flow control: skip {name} (no downstream stream node outside lake)")
                continue
            x_down, y_down = down

        if (x_down - x_up) ** 2 + (y_down - y_up) ** 2 < 1.0:
            warnings.append(f"Flow control: skip {name} (upstream and downstream coincide)")
            continue

        invert = _finite(dam.get("invert_m"))
        cond = _finite(dam.get("conductance"))
        if cond is None or cond <= 0:
            cond = DEFAULT_CONDUCTANCE
        structures.append(
            FlowControlStructure(
                dam_name=name,
                lake_name=lake_label,
                crest_m=elev,
                crest_source=elev_src,
                x_up=x_up,
                y_up=y_up,
                z_up=z_up,
                x_down=x_down,
                y_down=y_down,
                z_down=wl,
                conductance=cond,
                invert_m=invert,
                invert_source=str(dam.get("invert_source") or "") if invert is not None else "",
                summer_level_m=_finite(dam.get("summer_level_m")),
                winter_from=str(dam.get("winter_from") or "").strip(),
                winter_to=str(dam.get("winter_to") or "").strip(),
                summer_from=str(dam.get("summer_from") or "").strip(),
                summer_to=str(dam.get("summer_to") or "").strip(),
            )
        )

    if not structures:
        warnings.append("Flow control structures: no dam produced a valid SWF→SWF structure")
    return structures, warnings
