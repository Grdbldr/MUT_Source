"""Named observation points for MUT ``observation points from csv file``.

The CSV is ``id,name,xcoord,ycoord,zcoord``. The first line is a header (MUT skips it).
Names are single tokens so the list-directed read does not split on spaces.
A GeoJSON of the same XY is written so the ground-surface mesh can hold the points as nodes.
"""

from __future__ import annotations

import json
import re
from dataclasses import dataclass
from pathlib import Path

DOMAINS = ("gwf", "swf", "cln")


@dataclass
class ObservationSet:
    csv: Path
    points: Path
    domains: list[str]


def observations_dir(project) -> Path:
    return project.output_path / "1_data" / "observations"


def observation_csv_path(project) -> Path:
    return observations_dir(project) / "observation_points.csv"


def observation_points_path(project) -> Path:
    return observations_dir(project) / "observation_points.geojson"


def _token(name: str, index: int) -> str:
    text = re.sub(r"\s+", "_", (name or "").strip())
    text = text.replace(",", "_").replace("'", "")
    return text or f"Obs_{index}"


def save_observations(project, rows: list[dict], domains: list[str]) -> ObservationSet:
    """Write the CSV and a point GeoJSON. ``rows`` need name, x, y, z."""
    chosen = [d for d in domains if d in DOMAINS]
    if not chosen:
        raise ValueError("Choose at least one domain (gwf, swf, cln)")
    if not rows:
        raise ValueError("No observation points to write")
    folder = observations_dir(project)
    folder.mkdir(parents=True, exist_ok=True)
    csv_path = observation_csv_path(project)
    lines = ["id,name,xcoord,ycoord,zcoord"]
    features = []
    for i, row in enumerate(rows, start=1):
        name = _token(str(row.get("name") or ""), i)
        x, y, z = float(row["x"]), float(row["y"]), float(row["z"])
        lines.append(f"{i},{name},{x:.4f},{y:.4f},{z:.4f}")
        features.append(
            {
                "type": "Feature",
                "properties": {"id": i, "name": name, "z": z},
                "geometry": {"type": "Point", "coordinates": [x, y]},
            }
        )
    csv_path.write_text("\n".join(lines) + "\n", encoding="utf-8")
    points = observation_points_path(project)
    points.write_text(
        json.dumps({"type": "FeatureCollection", "features": features}) + "\n",
        encoding="utf-8",
    )
    meta = {"domains": chosen, "csv": csv_path.name, "count": len(rows)}
    (folder / "observations.json").write_text(json.dumps(meta, indent=2) + "\n", encoding="utf-8")
    return ObservationSet(csv=csv_path, points=points, domains=chosen)


def load_observations(project) -> ObservationSet | None:
    """Return the saved set, or None when the CSV is missing."""
    csv_path = observation_csv_path(project)
    if not csv_path.is_file():
        return None
    meta_path = observations_dir(project) / "observations.json"
    domains = ["gwf", "swf"]
    if meta_path.is_file():
        try:
            data = json.loads(meta_path.read_text(encoding="utf-8"))
            found = [d for d in (data.get("domains") or []) if d in DOMAINS]
            if found:
                domains = found
        except (OSError, ValueError):
            pass
    return ObservationSet(csv=csv_path, points=observation_points_path(project), domains=domains)
