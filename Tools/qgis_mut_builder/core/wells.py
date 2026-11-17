"""Water wells as vertical CLN segments (ground or screen top to screen bottom).

Each well is one ``.xyzList`` (two vertices). Build MUT adds ``cln mesh intersection``
and ``cln well`` on that well's zone. A GeoJSON of the well heads is written so the
ground-surface mesh can place a node at each well.
"""

from __future__ import annotations

import json
import re
from dataclasses import dataclass
from pathlib import Path

from .project import slugify


@dataclass
class Well:
    name: str
    x: float
    y: float
    z_top: float
    z_bottom: float
    rate_m3d: float


def wells_dir(project) -> Path:
    return project.output_path / "1_data" / "wells"


def wells_json_path(project) -> Path:
    return wells_dir(project) / "wells.json"


def wells_points_path(project) -> Path:
    return wells_dir(project) / "wells.geojson"


def _token(name: str, index: int) -> str:
    text = re.sub(r"\s+", "_", (name or "").strip())
    text = re.sub(r"[^A-Za-z0-9_-]+", "_", text).strip("_")
    return text or f"Well_{index}"


def save_wells(project, wells: list[Well]) -> Path:
    """Write ``wells.json``, one XYZ list per well, and a point GeoJSON."""
    if not wells:
        raise ValueError("No water wells to write")
    folder = wells_dir(project)
    folder.mkdir(parents=True, exist_ok=True)
    # Drop XYZ lists from a previous save so renamed wells do not linger.
    for old in folder.glob("Well_*.xyzList"):
        old.unlink()
    records = []
    features = []
    used: set[str] = set()
    for i, well in enumerate(wells, start=1):
        name = _token(well.name, i)
        slug = slugify(name, f"well_{i}")
        if slug in used:
            slug = f"{slug}_{i}"
        used.add(slug)
        z_top = float(well.z_top)
        z_bot = float(well.z_bottom)
        if abs(z_top - z_bot) < 0.05:
            z_bot = z_top - 1.0
        if z_bot > z_top:
            z_top, z_bot = z_bot, z_top
        fname = f"Well_{slug}.xyzList"
        path = folder / fname
        path.write_text(
            "ID X Y Z\n"
            f"1 {well.x:.4f} {well.y:.4f} {z_top:.4f}\n"
            f"2 {well.x:.4f} {well.y:.4f} {z_bot:.4f}\n",
            encoding="utf-8",
        )
        records.append(
            {
                "name": name,
                "x": float(well.x),
                "y": float(well.y),
                "z_top": z_top,
                "z_bottom": z_bot,
                "rate_m3d": float(well.rate_m3d),
                "xyz": fname,
            }
        )
        features.append(
            {
                "type": "Feature",
                "properties": {"name": name, "rate_m3d": float(well.rate_m3d)},
                "geometry": {"type": "Point", "coordinates": [float(well.x), float(well.y)]},
            }
        )
    wells_json_path(project).write_text(json.dumps({"wells": records}, indent=2) + "\n", encoding="utf-8")
    wells_points_path(project).write_text(
        json.dumps({"type": "FeatureCollection", "features": features}) + "\n",
        encoding="utf-8",
    )
    return wells_json_path(project)


def load_wells(project) -> list[Well]:
    path = wells_json_path(project)
    if not path.is_file():
        return []
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return []
    wells: list[Well] = []
    for row in data.get("wells") or []:
        if not isinstance(row, dict):
            continue
        xyz = wells_dir(project) / str(row.get("xyz") or "")
        if not xyz.is_file():
            continue
        wells.append(
            Well(
                name=str(row.get("name") or "Well"),
                x=float(row["x"]),
                y=float(row["y"]),
                z_top=float(row["z_top"]),
                z_bottom=float(row["z_bottom"]),
                rate_m3d=float(row.get("rate_m3d") or 0.0),
            )
        )
    return wells


def well_xyz_paths(project) -> list[Path]:
    """XYZ lists in the same order as :func:`load_wells`."""
    path = wells_json_path(project)
    if not path.is_file():
        return []
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return []
    out = []
    for row in data.get("wells") or []:
        if not isinstance(row, dict):
            continue
        xyz = wells_dir(project) / str(row.get("xyz") or "")
        if xyz.is_file():
            out.append(xyz)
    return out
