"""Manual dam crests: digitize polyline, assign Z from best DEM or constant, spill/return points.

Find dams inventory stays separate. Manual dams live in ``1_data/dams/manual_dams.geojson``.
Crest elevations are applied to mesh nodes that lie on the crest polyline (a few metres),
stored in ``crest_z_overrides.json``, and assigned again when Write MUT project samples
``GroundElevation.list``. The snap does not grow with the regional element size.
"""

from __future__ import annotations

import json
import re
from dataclasses import dataclass, field
from pathlib import Path
from typing import TYPE_CHECKING

import numpy as np

if TYPE_CHECKING:
    from .project import MeshSpec, Project

MANUAL_GEOJSON = "manual_dams.geojson"
OVERRIDES_JSON = "crest_z_overrides.json"
Z_MODE_DEM = "dem"
Z_MODE_CONSTANT = "constant"
# Crest vertices are fixed mesh nodes. This reaches those nodes and leaves
# the lake and the abutments on the DEM. Do not scale it with element size.
CREST_NODE_SNAP_M = 3.0


@dataclass
class ManualDam:
    name: str
    crest_xy: list[tuple[float, float]] = field(default_factory=list)
    z_mode: str = Z_MODE_DEM
    z_constant_m: float | None = None
    control_m: float | None = None
    top_of_dam_m: float | None = None
    summer_level_m: float | None = None
    winter_level_m: float | None = None
    winter_from: str = ""
    winter_to: str = ""
    summer_from: str = ""
    summer_to: str = ""
    conductance: float | None = None
    lake: str = ""
    spill_xy: tuple[float, float] | None = None
    return_xy: tuple[float, float] | None = None


def dams_dir(project: Project) -> Path:
    from .dams import inventory_dir

    return inventory_dir(project)


def manual_dams_path(project: Project) -> Path:
    return dams_dir(project) / MANUAL_GEOJSON


def overrides_path(project: Project) -> Path:
    return dams_dir(project) / OVERRIDES_JSON


def normalize_mmdd(value) -> str:
    """``MM-DD`` season date, or ``""`` when unset or not a month and day."""
    text = str(value or "").strip()
    match = re.fullmatch(r"(\d{1,2})-(\d{1,2})", text)
    if match is None:
        return ""
    month, day = int(match.group(1)), int(match.group(2))
    if month < 1 or month > 12 or day < 1 or day > 31:
        return ""
    return f"{month:02d}-{day:02d}"


def _apply_control(dam: ManualDam) -> None:
    """Control stage is the summer level, otherwise the winter level."""
    if dam.summer_level_m is not None:
        dam.control_m = dam.summer_level_m
    elif dam.winter_level_m is not None:
        dam.control_m = dam.winter_level_m


def _levels(dam: ManualDam, props: dict) -> None:
    """Copy operating levels. An older summer-upper or control stage becomes the summer level."""
    top = _finite(props.get("top_of_dam_m"))
    if top is not None:
        dam.top_of_dam_m = top
    winter = _finite(props.get("winter_level_m"))
    if winter is not None:
        dam.winter_level_m = winter
    # A saved summer_level_m of null means there is no summer level. Older files
    # stored that level as summer_upper_m, or as control_m when winter was absent.
    if "summer_level_m" in props:
        summer = _finite(props.get("summer_level_m"))
    elif "summer_upper_m" in props:
        summer = _finite(props.get("summer_upper_m"))
    elif winter is None:
        summer = _finite(props.get("control_m"))
    else:
        summer = None
    if summer is not None:
        dam.summer_level_m = summer
    _apply_control(dam)
    if dam.summer_level_m is None and dam.winter_level_m is None:
        stored = _finite(props.get("control_m"))
        if stored is not None:
            dam.control_m = stored
    for attr in ("winter_from", "winter_to", "summer_from", "summer_to"):
        setattr(dam, attr, normalize_mmdd(props.get(attr)))
    cond = _finite(props.get("conductance"))
    if cond is not None and cond > 0:
        dam.conductance = cond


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


def load_manual_dams(project: Project) -> list[ManualDam]:
    path = manual_dams_path(project)
    if not path.is_file():
        return []
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError, TypeError, json.JSONDecodeError):
        return []
    by_name: dict[str, ManualDam] = {}
    for feat in data.get("features") or []:
        if not isinstance(feat, dict):
            continue
        props = feat.get("properties") or {}
        geom = feat.get("geometry") or {}
        gtype = str(geom.get("type") or "")
        coords = geom.get("coordinates")
        role = str(props.get("role") or "").strip().lower()
        name = str(props.get("name") or props.get("dam") or "").strip()
        if not name:
            continue
        dam = by_name.get(name)
        if dam is None:
            dam = ManualDam(name=name)
            by_name[name] = dam
        if gtype == "LineString" and isinstance(coords, list) and len(coords) >= 2:
            dam.crest_xy = [(float(c[0]), float(c[1])) for c in coords if isinstance(c, (list, tuple)) and len(c) >= 2]
            dam.z_mode = str(props.get("z_mode") or Z_MODE_DEM).strip().lower() or Z_MODE_DEM
            dam.z_constant_m = _finite(props.get("z_constant_m"))
            dam.lake = str(props.get("lake") or "").strip()
            _levels(dam, props)
        elif gtype == "Point" and isinstance(coords, (list, tuple)) and len(coords) >= 2:
            xy = (float(coords[0]), float(coords[1]))
            if role == "return":
                dam.return_xy = xy
            else:
                dam.spill_xy = xy
            if not dam.lake:
                dam.lake = str(props.get("lake") or "").strip()
            _levels(dam, props)
    return list(by_name.values())


def _level_props(dam: ManualDam) -> dict:
    _apply_control(dam)
    return {
        "control_m": dam.control_m,
        "top_of_dam_m": dam.top_of_dam_m,
        "summer_level_m": dam.summer_level_m,
        "winter_level_m": dam.winter_level_m,
        "winter_from": dam.winter_from,
        "winter_to": dam.winter_to,
        "summer_from": dam.summer_from,
        "summer_to": dam.summer_to,
        "conductance": dam.conductance,
        "lake": dam.lake or "",
    }


def save_manual_dams(project: Project, dams: list[ManualDam]) -> Path:
    path = manual_dams_path(project)
    path.parent.mkdir(parents=True, exist_ok=True)
    features: list[dict] = []
    for dam in dams:
        name = dam.name.strip()
        if not name:
            continue
        if len(dam.crest_xy) >= 2:
            features.append(
                {
                    "type": "Feature",
                    "properties": {
                        "name": name,
                        "role": "crest",
                        "z_mode": dam.z_mode if dam.z_mode in (Z_MODE_DEM, Z_MODE_CONSTANT) else Z_MODE_DEM,
                        "z_constant_m": dam.z_constant_m,
                        **_level_props(dam),
                    },
                    "geometry": {
                        "type": "LineString",
                        "coordinates": [[float(x), float(y)] for x, y in dam.crest_xy],
                    },
                }
            )
        if dam.spill_xy is not None:
            features.append(
                {
                    "type": "Feature",
                    "properties": {
                        "name": name,
                        "dam": name,
                        "role": "spill",
                        **_level_props(dam),
                    },
                    "geometry": {"type": "Point", "coordinates": [float(dam.spill_xy[0]), float(dam.spill_xy[1])]},
                }
            )
        if dam.return_xy is not None:
            features.append(
                {
                    "type": "Feature",
                    "properties": {
                        "name": name,
                        "dam": name,
                        "role": "return",
                        **_level_props(dam),
                    },
                    "geometry": {"type": "Point", "coordinates": [float(dam.return_xy[0]), float(dam.return_xy[1])]},
                }
            )
    payload = {"type": "FeatureCollection", "name": "manual_dams", "features": features}
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return path


def manual_crest_lines(project: Project) -> list[tuple[str, np.ndarray]]:
    """Digitized crest polylines that the mesh should pin as fixed nodes.

    Empty when dams are excluded, or when a dam has no crest polyline yet.
    Coordinates are already in the model CRS.
    """
    if not bool(getattr(getattr(project, "options", None), "include_dams", False)):
        return []
    lines: list[tuple[str, np.ndarray]] = []
    for dam in load_manual_dams(project):
        if len(dam.crest_xy) < 2:
            continue
        lines.append((dam.name, np.asarray(dam.crest_xy, dtype=float)))
    return lines


def densify_line(xy: list[tuple[float, float]] | np.ndarray, spacing_m: float) -> np.ndarray:
    """Sample points along a polyline at about ``spacing_m``."""
    pts = np.asarray(xy, dtype=float)
    if len(pts) < 2:
        return pts.reshape(-1, 2)
    spacing = max(float(spacing_m), 1.0)
    out = [pts[0]]
    for a, b in zip(pts[:-1], pts[1:]):
        seg = b - a
        length = float(np.hypot(seg[0], seg[1]))
        if length < 1e-9:
            continue
        n = max(1, int(np.ceil(length / spacing)))
        for i in range(1, n + 1):
            t = i / n
            out.append(a + t * seg)
    return np.asarray(out, dtype=float)


def best_ground_dem(project: Project, line_xy: np.ndarray | list[tuple[float, float]]) -> tuple[Path, str]:
    """Prefer a built focus DEM that covers the crest; else regional ``ground_top.tif``."""
    from .focus import focus_outputs

    regional = project.surfaces_dir / "ground_top.tif"
    pts = np.asarray(line_xy, dtype=float).reshape(-1, 2)
    if len(pts) == 0:
        if not regional.is_file():
            raise FileNotFoundError(f"Regional ground surface not found: {regional}")
        return regional, "regional ground_top.tif"

    best: tuple[Path, str, float] | None = None
    for focus in project.focus_areas:
        if getattr(focus, "status", "") != "built":
            continue
        outs = focus_outputs(project, focus)
        dem = outs.get("ground_top")
        boundary = outs.get("boundary")
        if dem is None or not dem.is_file():
            continue
        covered = _fraction_inside_boundary(pts, boundary, project.epsg) if boundary and boundary.is_file() else 0.0
        if covered < 0.5:
            continue
        res = float(getattr(focus, "resolution_m", 1.0) or 1.0)
        score = covered / max(res, 0.1)
        label = f"focus {focus.name} ({res:g} m)"
        if best is None or score > best[2]:
            best = (dem, label, score)
    if best is not None:
        return best[0], best[1]
    if not regional.is_file():
        raise FileNotFoundError(f"Regional ground surface not found: {regional}")
    return regional, "regional ground_top.tif"


def _fraction_inside_boundary(pts: np.ndarray, boundary_file: Path, epsg: int) -> float:
    from .boundary import boundary_wkt
    import shapely.wkt as shapely_wkt
    import shapely

    try:
        geom = shapely.make_valid(shapely_wkt.loads(boundary_wkt(boundary_file, epsg)))
    except (OSError, ValueError, TypeError):
        return 0.0
    inside = 0
    for x, y in pts:
        if geom.contains(shapely.Point(float(x), float(y))) or geom.touches(shapely.Point(float(x), float(y))):
            inside += 1
    return inside / max(len(pts), 1)


def distance_to_polyline(points: np.ndarray, line: np.ndarray) -> np.ndarray:
    """Distance from each point to the nearest segment of an open polyline."""
    pts = np.asarray(points, dtype=float).reshape(-1, 2)
    verts = np.asarray(line, dtype=float).reshape(-1, 2)
    if len(pts) == 0:
        return np.zeros(0, dtype=float)
    if len(verts) == 0:
        return np.full(len(pts), np.inf)
    if len(verts) == 1:
        return np.hypot(pts[:, 0] - verts[0, 0], pts[:, 1] - verts[0, 1])
    dmin = np.full(len(pts), np.inf)
    for a, b in zip(verts[:-1], verts[1:]):
        ab = b - a
        length2 = float(ab[0] * ab[0] + ab[1] * ab[1])
        if length2 < 1e-18:
            dist = np.hypot(pts[:, 0] - a[0], pts[:, 1] - a[1])
        else:
            t = ((pts[:, 0] - a[0]) * ab[0] + (pts[:, 1] - a[1]) * ab[1]) / length2
            t = np.clip(t, 0.0, 1.0)
            dist = np.hypot(pts[:, 0] - (a[0] + t * ab[0]), pts[:, 1] - (a[1] + t * ab[1]))
        dmin = np.minimum(dmin, dist)
    return dmin


def crest_node_rows(
    node_xy: np.ndarray,
    crest_line: np.ndarray,
    crest_samples: np.ndarray,
    crest_z: np.ndarray,
    snap_m: float,
) -> tuple[np.ndarray, list[dict]]:
    """Nodes on the crest polyline, each given the Z of the nearest crest sample.

    ``crest_line`` is the digitized polyline. ``crest_samples`` / ``crest_z`` are the
    densified points whose elevation is either the constant top of dam or a DEM sample.
    """
    node_xy = np.asarray(node_xy, dtype=float).reshape(-1, 2)
    dist = distance_to_polyline(node_xy, crest_line)
    mask = dist <= float(snap_m)
    if not np.any(mask):
        return mask, []
    from scipy.spatial import cKDTree

    tree = cKDTree(np.asarray(crest_samples, dtype=float).reshape(-1, 2))
    _sample_dist, idx = tree.query(node_xy[mask], k=1)
    z_hit = np.asarray(crest_z, dtype=float)[np.asarray(idx, dtype=int)]
    rows: list[dict] = []
    for n, i in enumerate(np.flatnonzero(mask)):
        rows.append(
            {
                "node": int(i),
                "x": float(node_xy[i, 0]),
                "y": float(node_xy[i, 1]),
                "z": float(z_hit[n]),
            }
        )
    return mask, rows


def sample_crest_z(
    project: Project,
    dam: ManualDam,
    *,
    spacing_m: float = 25.0,
) -> tuple[np.ndarray, np.ndarray, str]:
    """Return ``(crest_xy densified, z, dem_label)`` for a manual dam."""
    if len(dam.crest_xy) < 2:
        raise ValueError(f"Dam '{dam.name}' has no crest polyline")
    line = densify_line(dam.crest_xy, spacing_m)
    if dam.z_mode == Z_MODE_CONSTANT:
        zc = _finite(dam.z_constant_m)
        if zc is None:
            raise ValueError(f"Dam '{dam.name}' constant elevation is not set")
        return line, np.full(len(line), zc, dtype=float), f"constant {zc:g} m"
    from .cln_export import sample_raster

    dem, label = best_ground_dem(project, line)
    z = sample_raster(dem, line)
    if not np.isfinite(z).any():
        raise ValueError(f"No DEM elevations along the crest of '{dam.name}' ({label})")
    if np.isnan(z).any():
        finite = np.isfinite(z)
        from scipy.spatial import cKDTree

        tree = cKDTree(line[finite])
        _, idx = tree.query(line[~finite], k=1)
        z = z.copy()
        z[~finite] = z[finite][idx]
    return line, z, label


def load_overrides(project: Project) -> dict[str, list[dict]]:
    path = overrides_path(project)
    if not path.is_file():
        return {}
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError, TypeError, json.JSONDecodeError):
        return {}
    dams = data.get("dams") if isinstance(data, dict) else None
    if not isinstance(dams, dict):
        return {}
    out: dict[str, list[dict]] = {}
    for name, rows in dams.items():
        if isinstance(rows, list):
            out[str(name)] = [r for r in rows if isinstance(r, dict)]
    return out


def save_overrides(project: Project, by_dam: dict[str, list[dict]]) -> Path:
    path = overrides_path(project)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps({"dams": by_dam}, indent=2) + "\n", encoding="utf-8")
    return path


def apply_crest_to_mesh(
    project: Project,
    spec: MeshSpec,
    dam: ManualDam,
    *,
    spacing_m: float | None = None,
    snap_m: float | None = None,
) -> dict:
    """Set mesh nodes on the crest polyline to the dam elevation. Returns a status dict."""
    from .mesh import mesh_outputs
    from .mut_build import read_mesh_xy

    outs = mesh_outputs(project, spec)
    xy_csv = outs["xy_csv"]
    if not xy_csv.is_file():
        raise FileNotFoundError(f"Mesh coordinates not found: {xy_csv}")
    node_xy = read_mesh_xy(xy_csv)
    dam_h = float(getattr(spec, "swf_dam_cell_m", 50.0) or 50.0)
    spacing = float(spacing_m) if spacing_m is not None else max(dam_h * 0.5, 10.0)
    snap = float(snap_m) if snap_m is not None else CREST_NODE_SNAP_M

    crest_xy, crest_z, dem_label = sample_crest_z(project, dam, spacing_m=spacing)
    _mask, rows = crest_node_rows(
        node_xy, np.asarray(dam.crest_xy, dtype=float), crest_xy, crest_z, snap
    )
    if not rows:
        raise ValueError(
            f"No mesh nodes within {snap:g} m of the crest for '{dam.name}'. "
            "Build the ground surface mesh so the crest is a mesh edge, then apply again."
        )
    stored = load_overrides(project)
    # Drop prior rows for this dam, keep others
    stored[dam.name] = rows
    save_overrides(project, stored)
    zs = [r["z"] for r in rows]
    return {
        "dam": dam.name,
        "dem": dem_label,
        "nodes": len(rows),
        "z_min": float(min(zs)),
        "z_max": float(max(zs)),
        "snap_m": snap,
        "overrides": overrides_path(project),
    }


def apply_manual_crest_elevations(
    project: Project,
    node_xy: np.ndarray,
    z_ground: np.ndarray,
    *,
    spacing_m: float = 10.0,
    snap_m: float | None = None,
    save: bool = True,
    log=None,
) -> int:
    """Set crest-polyline nodes in ``z_ground`` from each manual dam.

    Recomputes from the digitized crest, so a mesh rebuilt after Apply crest
    elevations still receives the top of dam. Node numbers saved in an older
    ``crest_z_overrides.json`` are replaced when ``save`` is true.
    Returns the number of nodes set.
    """
    log = log or (lambda _message: None)
    if not bool(getattr(getattr(project, "options", None), "include_dams", False)):
        return 0
    dams = [dam for dam in load_manual_dams(project) if len(dam.crest_xy) >= 2]
    if not dams:
        return 0
    snap = float(snap_m) if snap_m is not None else CREST_NODE_SNAP_M
    node_xy = np.asarray(node_xy, dtype=float).reshape(-1, 2)
    stored: dict[str, list[dict]] = {}
    changed = np.zeros(len(z_ground), dtype=bool)
    for dam in dams:
        try:
            samples, sample_z, label = sample_crest_z(project, dam, spacing_m=spacing_m)
        except (OSError, ValueError, RuntimeError) as exc:
            log(f"  Manual dam '{dam.name}': {exc}")
            continue
        mask, rows = crest_node_rows(
            node_xy, np.asarray(dam.crest_xy, dtype=float), samples, sample_z, snap
        )
        if not rows:
            log(
                f"  Manual dam '{dam.name}': no mesh node within {snap:g} m of the crest. "
                "Rebuild the ground surface mesh so the crest is a mesh edge."
            )
            continue
        for row in rows:
            z_ground[row["node"]] = row["z"]
        changed[mask] = True
        stored[dam.name] = rows
        log(f"  {dam.name}: {label} on {len(rows)} crest node(s), snap {snap:g} m")
    if save:
        save_overrides(project, stored)
    return int(changed.sum())


def apply_overrides_to_elevations(project: Project, z_ground: np.ndarray) -> int:
    """Patch ``z_ground`` in place from ``crest_z_overrides.json``. Returns nodes changed."""
    stored = load_overrides(project)
    if not stored:
        return 0
    changed = 0
    n = len(z_ground)
    for rows in stored.values():
        for row in rows:
            try:
                i = int(row["node"])
                z = float(row["z"])
            except (KeyError, TypeError, ValueError):
                continue
            if 0 <= i < n and np.isfinite(z):
                z_ground[i] = z
                changed += 1
    return changed


def manual_dams_for_flow_control(project: Project) -> list[dict]:
    """Dicts compatible with flow_control (name, control_m, spill/return, lake)."""
    out: list[dict] = []
    for dam in load_manual_dams(project):
        if dam.control_m is None:
            continue
        row = {
            "name": dam.name,
            "lake": dam.lake or "",
            "control_m": dam.control_m,
            "control_source": "manual",
            "manual": True,
            "spill_xy": dam.spill_xy,
            "return_xy": dam.return_xy,
            "crest_xy": dam.crest_xy,
            "winter_level_m": dam.winter_level_m,
            "summer_level_m": dam.summer_level_m,
            "winter_from": dam.winter_from,
            "winter_to": dam.winter_to,
            "summer_from": dam.summer_from,
            "summer_to": dam.summer_to,
            "conductance": dam.conductance,
        }
        if dam.crest_xy:
            row["x"] = float(np.mean([p[0] for p in dam.crest_xy]))
            row["y"] = float(np.mean([p[1] for p in dam.crest_xy]))
        out.append(row)
    return out
