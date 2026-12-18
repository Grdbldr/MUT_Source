"""Dams that control lake levels: dam inventory, measured reservoir levels and published target elevations.

The regional bathymetry step lists dams on corrected lakes. ``search_control_structures`` is the
model-boundary search (Ontario Dam Inventory, OpenStreetMap dams, weirs and lock gates, and Ontario
Hydro Network dams and lock gates). It estimates the upstream control stage and a structure invert.

Dams on corrected lakes come from the Ontario Dam Inventory in Ontario, otherwise from OpenStreetMap.
Measured reservoir levels come from the Grand River Conservation Authority (GRCA) KiWIS service; target
(rule-curve) elevations exist only in published documents, so they are read from
``data/reservoir_targets.json``, which carries a citation for every entry and can be extended.
"""

from __future__ import annotations

import hashlib
import json
import re
import time
from dataclasses import asdict, dataclass, field, fields
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Callable

import numpy as np
from osgeo import ogr, osr

from .bathymetry import MNRF, MNRF_COVERAGE, Lake, overpass_area, overpass_json
from .geo import GeoBBox, Grid
from .net import session
from .providers.base import SourceRecord

ODI = "https://ws.lioservices.lrc.gov.on.ca/arcgis2/rest/services/LIO_OPEN_DATA/LIO_Open04/MapServer/0"
OHN_LINE = f"{MNRF}/9"
OHN_POLY = f"{MNRF}/10"
KIWIS = "https://waterdata.grandriver.ca/KiWIS/KiWIS"
GRCA_COVERAGE = GeoBBox(-81.3, 42.8, -79.7, 44.3)
TARGETS_FILE = Path(__file__).parent / "data" / "reservoir_targets.json"
MATCH_M = 300.0
DUPLICATE_M = 150.0
STATION_M = 1000.0
RECORD_YEARS = 10
LEVEL_CACHE_DAYS = 7
# Bed sample: cells of lake depth within this distance of the structure
INVERT_WINDOW_M = 150.0
# Deep end of that sample, so a shoreline cell is not used as the outlet bed
INVERT_DEPTH_PERCENTILE = 90.0
INVENTORY_GEOJSON = "control_structures.geojson"
INVENTORY_REPORT = "control_structures.md"
NAME_NOISE = {"dam", "dams", "reservoir", "lake", "marsh", "weir", "the", "of", "pond", "conservation", "area"}

CITATIONS = {
    "odi": (
        "Ontario Ministry of Natural Resources, Ontario Dam Inventory (Land Information Ontario), "
        "Open Government Licence - Ontario. https://geohub.lio.gov.on.ca/datasets/mnrf::ontario-dam-inventory"
    ),
    "osm": (
        "OpenStreetMap contributors, waterway=dam, waterway=weir and waterway=lock_gate, ODbL. "
        "https://www.openstreetmap.org/copyright"
    ),
    "ohn": (
        "Ontario Ministry of Natural Resources, Ontario Hydro Network hydrographic line and polygon "
        "(dam and lock-gate), Open Government Licence - Ontario. "
        "https://geohub.lio.gov.on.ca/datasets/mnrf::ontario-hydro-network-ohn-hydrographic-line"
    ),
    "kiwis": (
        "Grand River Conservation Authority, reservoir elevation (HK), near real-time provisional data, "
        "GRCA Open Data Licence. https://data.grandriver.ca/webservices-monitoring.html"
    ),
}


@dataclass
class Dam:
    name: str
    source: str
    source_id: str
    lon: float
    lat: float
    owner: str = ""
    comments: str = ""
    lake: str = ""
    lake_osm_id: str = ""
    lake_distance_m: float | None = None
    dem_level_m: float | None = None
    station: str = ""
    levels: dict | None = None
    target: dict | None = None
    kind: str = "dam"
    control_m: float | None = None
    control_source: str = ""
    invert_m: float | None = None
    invert_source: str = ""
    height_m: float | None = None
    lake_area_ha: float | None = None
    lake_max_depth_m: float | None = None
    lake_method: str = ""


@dataclass
class DamsResult:
    dams: list[Dam]
    unmatched: list[str]
    records: list[SourceRecord]
    warnings: list[str] = field(default_factory=list)

    def stats(self) -> dict:
        return {"dams": [asdict(d) for d in self.dams], "unmatched": self.unmatched, "warnings": self.warnings}


def _tokens(name: str) -> set[str]:
    words = re.findall(r"[a-z]+", re.sub(r"['\u2019]", "", name.lower()))
    stems = {w[:-1] if len(w) > 3 and w.endswith("s") else w for w in words}
    return stems - NAME_NOISE


def _same_name(a: str, b: str) -> bool:
    ta, tb = _tokens(a), _tokens(b)
    return bool(ta) and bool(tb) and (ta <= tb or tb <= ta)


def _bbox_key(bbox: GeoBBox) -> str:
    return hashlib.sha1(json.dumps([round(v, 4) for v in (bbox.west, bbox.south, bbox.east, bbox.north)]).encode()).hexdigest()[:12]


# --- dam locations -----------------------------------------------------------------------------------------------


def _esri_query(url: str, params: dict, what: str) -> dict:
    resp = session().post(f"{url}/query", data={"f": "json", **params}, timeout=120)
    resp.raise_for_status()
    data = resp.json()
    if "error" in data:
        raise RuntimeError(f"{what}: {data['error'].get('message', data['error'])}")
    return data


def _odi_query(params: dict) -> dict:
    return _esri_query(ODI, params, "Ontario Dam Inventory")


def _odi_dams(bbox: GeoBBox) -> list[Dam]:
    ids = _odi_query({
        "geometry": f"{bbox.west},{bbox.south},{bbox.east},{bbox.north}",
        "geometryType": "esriGeometryEnvelope",
        "inSR": 4326,
        "spatialRel": "esriSpatialRelIntersects",
        "returnIdsOnly": "true",
    }).get("objectIds") or []
    dams: list[Dam] = []
    ids = sorted(ids)
    for i in range(0, len(ids), 500):
        data = _odi_query({
            "objectIds": ",".join(map(str, ids[i : i + 500])),
            "outFields": "DAM_ID,DAM_NAME,DAM_OWNERSHIP,GENERAL_COMMENTS",
            "outSR": 4326,
            "returnGeometry": "true",
        })
        for feat in data.get("features", []):
            a, g = feat["attributes"], feat.get("geometry") or {}
            if "x" not in g:
                continue
            dams.append(Dam(
                name=(a.get("DAM_NAME") or "").strip() or "(unnamed dam)",
                source="Ontario Dam Inventory",
                source_id=str(a.get("DAM_ID") or ""),
                lon=g["x"],
                lat=g["y"],
                owner=a.get("DAM_OWNERSHIP") or "",
                comments=(a.get("GENERAL_COMMENTS") or "").strip(),
            ))
    return dams


def _osm_dams(bbox: GeoBBox) -> list[Dam]:
    area = overpass_area(bbox)
    data = overpass_json(
        f'[out:json][timeout:90];(node["waterway"="dam"]{area};way["waterway"="dam"]{area};'
        f'node["waterway"="weir"]{area};way["waterway"="weir"]{area};'
        f'node["waterway"="lock_gate"]{area};way["waterway"="lock_gate"]{area};);out center tags;',
        "dam",
        read_timeout=100,
        attempts=1,
    )
    dams: list[Dam] = []
    for el in data.get("elements", []):
        lat = el.get("lat", (el.get("center") or {}).get("lat"))
        lon = el.get("lon", (el.get("center") or {}).get("lon"))
        if lat is None or lon is None:
            continue
        tags = el.get("tags", {})
        kind = tags.get("waterway", "dam")
        if kind == "lock_gate":
            kind = "lock-gate"
        dams.append(Dam(
            name=tags.get("name", "").strip() or f"(unnamed {kind})",
            source=f"OpenStreetMap ({kind})",
            source_id=f"{el['type']}/{el['id']}",
            lon=lon,
            lat=lat,
            owner=tags.get("operator", ""),
            kind=kind,
        ))
    return dams


def find_dams(bbox: GeoBBox, cache_dir: Path, refresh: bool, log: Callable[[str], None]) -> list[Dam]:
    """Dams and weirs in ``bbox``: the Ontario Dam Inventory where it covers ``bbox``, otherwise OpenStreetMap."""
    cache = cache_dir / f"dams_{_bbox_key(bbox)}.json"
    if cache.exists() and not refresh:
        return [Dam(**d) for d in json.loads(cache.read_text(encoding="utf-8"))]
    log("Dams: querying dam inventories ...")
    odi = _odi_dams(bbox) if MNRF_COVERAGE.intersects(bbox) else []
    osm = [] if odi else _osm_dams(bbox)
    dams = list(odi)
    for dam in osm:
        near = [d for d in odi if _metres(d.lon, d.lat, dam.lon, dam.lat) < DUPLICATE_M]
        if near:
            if near[0].name.startswith("(unnamed") and not dam.name.startswith("(unnamed"):
                near[0].name = dam.name
            continue
        dams.append(dam)
    cache.parent.mkdir(parents=True, exist_ok=True)
    cache.write_text(json.dumps([asdict(d) for d in dams]), encoding="utf-8")
    return dams


def _metres(lon1: float, lat1: float, lon2: float, lat2: float) -> float:
    k = 111_320.0
    return float(np.hypot((lon2 - lon1) * k * np.cos(np.radians((lat1 + lat2) / 2)), (lat2 - lat1) * k))


def match_dams(dams: list[Dam], lakes: list[Lake], grid: Grid) -> tuple[list[Dam], list[Dam]]:
    """Link each dam to the corrected lake within ``MATCH_M`` (named lakes first, then nearest)."""
    src = osr.SpatialReference()
    src.ImportFromEPSG(4326)
    src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(grid.epsg)
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    to_grid = osr.CoordinateTransformation(src, dst)
    shapes = []
    for lake in lakes:
        geom = ogr.CreateGeometryFromJson(json.dumps(lake.geometry)) if lake.geometry else None
        if geom is None:
            continue
        geom.Transform(to_grid)
        xmin, xmax, ymin, ymax = geom.GetEnvelope()
        shapes.append((lake, geom, (xmin - MATCH_M, xmax + MATCH_M, ymin - MATCH_M, ymax + MATCH_M)))
    matched: list[Dam] = []
    unmatched: list[Dam] = []
    for dam in dams:
        x, y, _ = to_grid.TransformPoint(dam.lon, dam.lat)
        if not (grid.xmin <= x <= grid.xmax and grid.ymin <= y <= grid.ymax):
            continue
        point = ogr.Geometry(ogr.wkbPoint)
        point.AddPoint_2D(x, y)
        best = None
        for lake, geom, (x0, x1, y0, y1) in shapes:
            if not (x0 <= x <= x1 and y0 <= y <= y1):
                continue
            dist = geom.Distance(point)
            if dist > MATCH_M:
                continue
            key = (lake.name == "(unnamed)", dist)
            if best is None or key < best[0]:
                best = (key, lake, dist)
        if best is None:
            unmatched.append(dam)
            continue
        _, lake, dist = best
        dam.lake, dam.lake_osm_id, dam.lake_distance_m = lake.name, lake.osm_id, float(dist)
        dam.dem_level_m = lake.water_level_m
        matched.append(dam)
    return matched, unmatched


# --- measured reservoir levels (GRCA KiWIS) ----------------------------------------------------------------------


def _kiwis(params: dict, timeout: float = 120):
    resp = session().get(KIWIS, params={"service": "kisters", "type": "queryServices", "datasource": 0, **params}, timeout=timeout)
    resp.raise_for_status()
    return resp.json()


def kiwis_stations(cache_dir: Path, refresh: bool) -> list[dict]:
    """GRCA stations with an hourly reservoir elevation (HK) series."""
    cache = cache_dir / "grca_kiwis_hk_stations.json"
    if cache.exists() and not refresh and time.time() - cache.stat().st_mtime < LEVEL_CACHE_DAYS * 86400:
        return json.loads(cache.read_text(encoding="utf-8"))
    rows = _kiwis({
        "request": "getTimeseriesList",
        "format": "json",
        "parametertype_name": "HK",
        "ts_name": "07.NRT.PRODUCTION.HOURLY",
        "returnfields": "station_name,station_no,ts_id,station_latitude,station_longitude",
    })
    header, body = rows[0], rows[1:]
    stations = [dict(zip(header, r)) for r in body if r and r[0]]
    cache.parent.mkdir(parents=True, exist_ok=True)
    cache.write_text(json.dumps(stations), encoding="utf-8")
    return stations


def _station_for(dam: Dam, stations: list[dict]) -> dict | None:
    best = None
    for st in stations:
        try:
            dist = _metres(dam.lon, dam.lat, float(st["station_longitude"]), float(st["station_latitude"]))
        except (TypeError, ValueError, KeyError):
            dist = None
        if dist is not None and dist <= STATION_M and (best is None or dist < best[0]):
            best = (dist, st)
    if best:
        return best[1]
    return next((st for st in stations if _same_name(st["station_name"], dam.name)), None)


def kiwis_levels(ts_id: str, dem_level: float | None, cache_dir: Path, refresh: bool) -> dict | None:
    """Statistics of the last ``RECORD_YEARS`` of hourly reservoir elevations, and where the DEM level falls in them."""
    cache = cache_dir / f"grca_kiwis_{ts_id}.json"
    if cache.exists() and not refresh and time.time() - cache.stat().st_mtime < LEVEL_CACHE_DAYS * 86400:
        data = json.loads(cache.read_text(encoding="utf-8"))
    else:
        now = datetime.now(timezone.utc)
        start = now - timedelta(days=365 * RECORD_YEARS)
        data = _kiwis({
            "request": "getTimeseriesValues",
            "format": "json",
            "ts_id": ts_id,
            "from": start.strftime("%Y-%m-%d"),
            "to": now.strftime("%Y-%m-%dT%H:%M:%S"),
            "returnfields": "Timestamp,Value",
        }, timeout=240)
        cache.parent.mkdir(parents=True, exist_ok=True)
        cache.write_text(json.dumps(data), encoding="utf-8")
    rows = [r for r in (data[0].get("data") if data else []) or [] if r[1] is not None]
    if not rows:
        return None
    stamps = [r[0] for r in rows]
    values = np.asarray([float(r[1]) for r in rows])
    ok = np.isfinite(values) & (values > 0)
    values = values[ok]
    stamps = [s for s, k in zip(stamps, ok) if k]
    if not values.size:
        return None
    months = np.asarray([int(s[5:7]) for s in stamps])
    out = {
        "from": stamps[0][:10],
        "to": stamps[-1][:10],
        "current_m": float(values[-1]),
        "current_time": stamps[-1][:16].replace("T", " ") + " UTC",
        "median_m": float(np.median(values)),
        "p5_m": float(np.percentile(values, 5)),
        "p95_m": float(np.percentile(values, 95)),
        "min_m": float(values.min()),
        "max_m": float(values.max()),
        "monthly_median_m": {str(m): float(np.median(values[months == m])) for m in range(1, 13) if (months == m).any()},
    }
    if dem_level is not None:
        out["dem_percentile"] = float(100.0 * (values <= dem_level).mean())
    return out


# --- published targets -------------------------------------------------------------------------------------------


def load_targets(path: Path = TARGETS_FILE) -> list[dict]:
    if not path.exists():
        return []
    return json.loads(path.read_text(encoding="utf-8")).get("reservoirs", [])


def _target_for(dam: Dam, targets: list[dict]) -> dict | None:
    for entry in targets:
        names = [entry.get("dam", "")] + entry.get("aliases", [])
        if any(_same_name(n, dam.name) for n in names if n):
            return entry
        if dam.station and any(_same_name(n, dam.station) for n in names if n):
            return entry
    return None


# --- driver ------------------------------------------------------------------------------------------------------


def reservoir_dams(
    project,
    grid: Grid,
    lakes: list[Lake],
    log: Callable[[str], None] = print,
    refresh: bool = False,
) -> DamsResult:
    """Dams on the corrected lakes, with measured levels (GRCA) and published target elevations where known."""
    work = project.downloads_dir
    bbox = grid.geo_bbox()
    dams = find_dams(bbox, work, refresh, log)
    matched, unmatched = match_dams(dams, lakes, grid)
    warnings: list[str] = []
    used: set[str] = set()
    for dam in matched:
        used.add("odi" if dam.source == "Ontario Dam Inventory" else "osm")
    if matched and GRCA_COVERAGE.intersects(bbox):
        try:
            stations = kiwis_stations(work, refresh)
        except Exception as exc:  # noqa: BLE001 (levels are optional)
            stations = []
            warnings.append(f"GRCA reservoir levels unavailable: {exc}")
        for dam in matched:
            st = _station_for(dam, stations)
            if st is None:
                continue
            dam.station = st["station_name"]
            try:
                dam.levels = kiwis_levels(str(st["ts_id"]), dam.dem_level_m, work, refresh)
                used.add("kiwis")
            except Exception as exc:  # noqa: BLE001 (levels are optional)
                warnings.append(f"{dam.station}: reservoir levels unavailable: {exc}")
    targets = load_targets()
    citations: dict[str, str] = {}
    for dam in matched:
        dam.target = _target_for(dam, targets)
        if dam.target and dam.target.get("citation"):
            citations[dam.target["citation"]] = dam.target.get("url", "")
    log(
        f"Dams: {len(matched)} dam(s) on corrected lakes, {sum(1 for d in matched if d.levels)} with measured levels, "
        f"{sum(1 for d in matched if d.target and d.target.get('targets'))} with published target elevations"
    )
    records = _records(used, citations, work)
    named = [d.name for d in unmatched if not d.name.startswith("(unnamed") and d.source == "Ontario Dam Inventory"]
    return DamsResult(matched, sorted(set(named)), records, warnings)


def _records(used: set[str], citations: dict[str, str], work: Path) -> list[SourceRecord]:
    records: list[SourceRecord] = []
    if "odi" in used:
        records.append(SourceRecord(
            role="dams", provider="ontario_dam_inventory", title="Ontario Dam Inventory", path=str(work),
            quantity="dam locations", licence="Open Government Licence - Ontario", citation=CITATIONS["odi"], urls=[ODI],
        ))
    if "osm" in used:
        records.append(SourceRecord(
            role="dams", provider="osm_dams", title="OpenStreetMap dams, weirs and lock gates", path=str(work),
            quantity="dam locations", licence="ODbL", citation=CITATIONS["osm"],
        ))
    if "ohn" in used:
        records.append(SourceRecord(
            role="dams", provider="ohn_control_structures", title="Ontario Hydro Network dams and lock gates",
            path=str(work), quantity="control structure locations", licence="Open Government Licence - Ontario",
            citation=CITATIONS["ohn"], urls=[OHN_LINE, OHN_POLY],
        ))
    if "kiwis" in used:
        records.append(SourceRecord(
            role="reservoir_levels", provider="grca_kiwis", title="GRCA measured reservoir elevations (provisional)",
            path=str(work), quantity="reservoir water level", vertical_datum="as published by GRCA (metres)",
            licence="GRCA Open Data Licence", citation=CITATIONS["kiwis"], urls=[KIWIS],
            notes=f"last {RECORD_YEARS} years of hourly values",
        ))
    for citation, url in citations.items():
        records.append(SourceRecord(
            role="reservoir_targets", provider="published_rule_curves", title="Published reservoir target elevations",
            path=str(TARGETS_FILE), quantity="target reservoir water level", citation=citation,
            urls=[url] if url else [],
        ))
    return records


# --- model-boundary search --------------------------------------------------------------------------------------


@dataclass
class ControlSearchResult:
    dams: list[Dam]
    records: list[SourceRecord]
    warnings: list[str]
    geojson_path: Path
    report_path: Path

    def stats(self) -> dict:
        return {
            "dams": [asdict(d) for d in self.dams],
            "warnings": self.warnings,
            "geojson": str(self.geojson_path),
            "report": str(self.report_path),
        }


def inventory_dir(project) -> Path:
    return project.output_path / "1_data" / "dams"


def inventory_geojson(project) -> Path:
    return inventory_dir(project) / INVENTORY_GEOJSON


def _dam_from_dict(data: dict) -> Dam:
    known = {item.name for item in fields(Dam)}
    return Dam(**{key: value for key, value in data.items() if key in known})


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


def _merge_key(dam: Dam) -> tuple:
    unnamed = dam.name.startswith("(unnamed")
    if dam.source == "Ontario Dam Inventory":
        tier = 0
    elif dam.source.startswith("OpenStreetMap"):
        tier = 1
    else:
        tier = 2
    return (tier, unnamed)


def merge_structures(dams: list[Dam]) -> list[Dam]:
    """Drop structures within ``DUPLICATE_M``. A named Ontario Dam Inventory point wins; a named neighbour fills an unnamed name."""
    kept: list[Dam] = []
    for dam in sorted(dams, key=_merge_key):
        near = next((other for other in kept if _metres(other.lon, other.lat, dam.lon, dam.lat) < DUPLICATE_M), None)
        if near is None:
            kept.append(dam)
            continue
        if near.name.startswith("(unnamed") and not dam.name.startswith("(unnamed"):
            near.name = dam.name
        if not near.owner and dam.owner:
            near.owner = dam.owner
    return kept


def filter_inside(dams: list[Dam], inside: Callable[[float, float], bool]) -> list[Dam]:
    """Keep structures whose ``(lat, lon)`` ``inside`` accepts."""
    return [dam for dam in dams if inside(dam.lat, dam.lon)]


def control_stage(dam: Dam) -> tuple[float, str] | None:
    """Upstream stage the structure holds: published rule curve, else measured median, else DEM water level."""
    target = dam.target or {}
    for key in ("maximum_high_m", "normal_high_m"):
        elev = _finite(target.get(key))
        if elev is not None:
            return elev, key
    elevs = [
        elev
        for row in (target.get("targets") or [])
        if isinstance(row, dict)
        for elev in (_finite(row.get("elevation_m")),)
        if elev is not None
    ]
    if elevs:
        return max(elevs), "max_of_targets"
    median = _finite((dam.levels or {}).get("median_m"))
    if median is not None:
        return median, "kiwis_median_m"
    dem = _finite(dam.dem_level_m)
    if dem is not None:
        return dem, "dem_level_m"
    return None


def published_invert(dam: Dam) -> float | None:
    return _finite((dam.target or {}).get("invert_m"))


def invert_from_depths(
    water_level_m: float | None,
    depths: np.ndarray,
    control_m: float | None,
) -> tuple[float | None, str]:
    """Bed = water level minus a deep percentile of depth.

    Returns ``(invert_m, "ok")``, or ``(None, "no_depth")``, or ``(None, "above_control")`` when the bed
    is at or above the control stage.
    """
    vals = np.asarray(depths, dtype=float)
    vals = vals[np.isfinite(vals) & (vals > 0)]
    level = _finite(water_level_m)
    if vals.size == 0 or level is None:
        return None, "no_depth"
    depth = float(np.percentile(vals, INVERT_DEPTH_PERCENTILE))
    bed = level - depth
    if not np.isfinite(bed):
        return None, "no_depth"
    if control_m is not None and np.isfinite(control_m) and bed >= float(control_m) - 1e-6:
        return None, "above_control"
    return bed, "ok"


def sample_depths(
    depth: np.ndarray,
    grid: Grid,
    x: float,
    y: float,
    window_m: float = INVERT_WINDOW_M,
) -> np.ndarray:
    """Positive lake depths whose cell centres lie within ``window_m`` of ``(x, y)`` on ``grid``."""
    if depth.size == 0 or grid.res <= 0 or window_m <= 0:
        return np.asarray([], dtype=float)
    c0 = int(np.floor((x - window_m - grid.xmin) / grid.res))
    c1 = int(np.ceil((x + window_m - grid.xmin) / grid.res))
    r_north = int(np.floor((grid.ymax - (y + window_m)) / grid.res))
    r_south = int(np.ceil((grid.ymax - (y - window_m)) / grid.res))
    r0 = max(0, min(r_north, r_south, depth.shape[0]))
    r1 = min(depth.shape[0], max(r_north, r_south) + 1)
    c0 = max(0, min(c0, depth.shape[1]))
    c1 = min(depth.shape[1], max(c0, c1) + 1)
    if r0 >= r1 or c0 >= c1:
        return np.asarray([], dtype=float)
    rows = np.arange(r0, r1)
    cols = np.arange(c0, c1)
    cc, rr = np.meshgrid(cols, rows)
    xs = grid.xmin + (cc + 0.5) * grid.res
    ys = grid.ymax - (rr + 0.5) * grid.res
    block = np.asarray(depth[r0:r1, c0:c1], dtype=float)
    near = (np.hypot(xs - x, ys - y) <= window_m) & np.isfinite(block) & (block > 0)
    return block[near]


def apply_elevations(dam: Dam, depths: np.ndarray | None) -> str | None:
    """Set control stage, invert and height. Returns a warning when a bathymetry bed is rejected."""
    stage = control_stage(dam)
    if stage is not None:
        dam.control_m, dam.control_source = stage
    invert = published_invert(dam)
    source = "published"
    warning = None
    if invert is None and depths is not None:
        invert, why = invert_from_depths(dam.dem_level_m, depths, dam.control_m)
        source = "bathymetry_bed"
        if why == "above_control":
            warning = f"{dam.name}: bathymetry bed is at or above the control stage; invert left blank"
    if invert is not None:
        dam.invert_m = invert
        dam.invert_source = source
    if dam.control_m is not None and dam.invert_m is not None:
        dam.height_m = dam.control_m - dam.invert_m
    return warning


def _kind_from_type(text: str) -> str:
    folded = (text or "").casefold()
    if "lock" in folded:
        return "lock-gate"
    if "weir" in folded:
        return "weir"
    return "dam"


def _xy_centroid(parts: list) -> tuple[float, float] | None:
    points: list[tuple[float, float]] = []
    for part in parts or []:
        ring = [(float(p[0]), float(p[1])) for p in part if isinstance(p, (list, tuple)) and len(p) >= 2]
        if len(ring) >= 2 and ring[0] == ring[-1]:
            ring = ring[:-1]
        points.extend(ring)
    if not points:
        return None
    return float(np.mean([p[0] for p in points])), float(np.mean([p[1] for p in points]))


def _ohn_layer(url: str, bbox: GeoBBox, type_field: str, geom_key: str, log: Callable[[str], None]) -> list[Dam]:
    where = f"{type_field} IN ('Dam','Lock-Gate')"
    ids = _esri_query(url, {
        "geometry": f"{bbox.west},{bbox.south},{bbox.east},{bbox.north}",
        "geometryType": "esriGeometryEnvelope",
        "inSR": 4326,
        "spatialRel": "esriSpatialRelIntersects",
        "where": where,
        "returnIdsOnly": "true",
    }, "Ontario Hydro Network").get("objectIds") or []
    dams: list[Dam] = []
    ids = sorted(ids)
    log(f"  Ontario Hydro Network {geom_key}: {len(ids)} feature(s)")
    for i in range(0, len(ids), 500):
        data = _esri_query(url, {
            "objectIds": ",".join(map(str, ids[i : i + 500])),
            "outFields": f"OGF_ID,{type_field},GENERAL_COMMENTS",
            "outSR": 4326,
            "returnGeometry": "true",
        }, "Ontario Hydro Network")
        for feat in data.get("features", []):
            attrs = feat.get("attributes") or {}
            kind = _kind_from_type(attrs.get(type_field) or "")
            if kind not in ("dam", "lock-gate"):
                continue
            geom = feat.get("geometry") or {}
            centre = _xy_centroid(geom.get(geom_key) or [])
            if centre is None:
                continue
            lon, lat = centre
            dams.append(Dam(
                name=f"(unnamed {kind})",
                source="Ontario Hydro Network",
                source_id=str(attrs.get("OGF_ID") or ""),
                lon=lon,
                lat=lat,
                comments=(attrs.get("GENERAL_COMMENTS") or "").strip(),
                kind=kind,
            ))
    return dams


def _ohn_structures(bbox: GeoBBox, log: Callable[[str], None]) -> list[Dam]:
    lines = _ohn_layer(OHN_LINE, bbox, "HYDROGRAPHIC_LINE_TYPE", "paths", log)
    polys = _ohn_layer(OHN_POLY, bbox, "HYDROGRAPHIC_POLY_TYPE", "rings", log)
    return lines + polys


def _source_key(dam: Dam) -> str | None:
    if dam.source == "Ontario Dam Inventory":
        return "odi"
    if dam.source.startswith("OpenStreetMap"):
        return "osm"
    if dam.source == "Ontario Hydro Network":
        return "ohn"
    return None


def _safe_query(label: str, fetch: Callable[[], list[Dam]], log: Callable[[str], None], warnings: list[str]) -> tuple[list[Dam], bool]:
    try:
        return fetch(), True
    except InterruptedError:
        raise
    except Exception as exc:  # noqa: BLE001 (one inventory can fail; the others still count)
        warnings.append(f"{label} unavailable: {exc}")
        log(f"Control structures: {label} unavailable: {exc}")
        return [], False


def query_structures(
    bbox: GeoBBox,
    cache_dir: Path,
    refresh: bool,
    log: Callable[[str], None],
    is_canceled: Callable[[], bool] = lambda: False,
) -> tuple[list[Dam], list[str]]:
    """Dams, weirs and lock gates in ``bbox`` from ODI, OpenStreetMap and (in Ontario) OHN.

    Results are not de-duplicated; call ``merge_structures`` after clipping to the boundary polygon.
    The location cache is written only when every requested inventory answers. Returns ``(dams, warnings)``.
    """
    cache = cache_dir / f"control_structures_{_bbox_key(bbox)}.json"
    if cache.exists() and not refresh:
        log("Control structures: using cached inventory")
        return [_dam_from_dict(row) for row in json.loads(cache.read_text(encoding="utf-8"))], []
    if is_canceled():
        raise InterruptedError("Run canceled")
    log("Control structures: querying inventories ...")
    warnings: list[str] = []
    ontario = MNRF_COVERAGE.intersects(bbox)
    odi, odi_ok = ([], True)
    if ontario:
        odi, odi_ok = _safe_query("Ontario Dam Inventory", lambda: _odi_dams(bbox), log, warnings)
    if is_canceled():
        raise InterruptedError("Run canceled")
    osm, osm_ok = _safe_query("OpenStreetMap", lambda: _osm_dams(bbox), log, warnings)
    if is_canceled():
        raise InterruptedError("Run canceled")
    ohn, ohn_ok = ([], True)
    if ontario:
        ohn, ohn_ok = _safe_query("Ontario Hydro Network", lambda: _ohn_structures(bbox, log), log, warnings)
    # Merge after the polygon filter so a structure just outside the boundary cannot hide one inside.
    dams = [*odi, *osm, *ohn]
    if odi_ok and osm_ok and ohn_ok:
        cache.parent.mkdir(parents=True, exist_ok=True)
        cache.write_text(json.dumps([asdict(d) for d in dams]), encoding="utf-8")
    return dams, warnings


def _boundary_bbox(path: Path) -> GeoBBox:
    from .boundary import boundary_bounds

    west, south, east, north = boundary_bounds(path, 4326)
    return GeoBBox(west, south, east, north)


def _lakes_from_geojson(path: Path) -> list[Lake]:
    if not path.is_file():
        return []
    data = json.loads(path.read_text(encoding="utf-8"))
    lakes: list[Lake] = []
    for feat in data.get("features") or []:
        props = feat.get("properties") or {}
        if props.get("method") == "skipped":
            continue
        lakes.append(Lake(
            name=str(props.get("name") or "(unnamed)"),
            osm_id=str(props.get("osm_id") or ""),
            water=str(props.get("water") or ""),
            area_ha=float(props.get("area_ha") or 0.0),
            water_level_m=_finite(props.get("water_level_m")),
            method=str(props.get("method") or ""),
            max_depth_m=float(props.get("max_depth_m") or 0.0),
            geometry=feat.get("geometry") or {},
        ))
    return lakes


def _grid_transform(epsg: int):
    src = osr.SpatialReference()
    src.ImportFromEPSG(4326)
    src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(epsg)
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    return osr.CoordinateTransformation(src, dst)


def _jsonable(value):
    if isinstance(value, dict):
        return {key: _jsonable(item) for key, item in value.items()}
    if isinstance(value, list):
        return [_jsonable(item) for item in value]
    if isinstance(value, float) and not np.isfinite(value):
        return None
    return value


def _fmt(value, digits: int = 2) -> str:
    number = _finite(value)
    if number is None:
        return ""
    return f"{number:.{digits}f}"


def write_inventory(folder: Path, dams: list[Dam], warnings: list[str], records: list[SourceRecord]) -> tuple[Path, Path]:
    """Write ``control_structures.geojson`` and ``control_structures.md``."""
    folder.mkdir(parents=True, exist_ok=True)
    features = []
    for dam in dams:
        props = _jsonable(asdict(dam))
        # Nested objects become JSON text so the GeoJSON driver keeps control_m as a number.
        for key in ("levels", "target"):
            if isinstance(props.get(key), (dict, list)):
                props[key] = json.dumps(props[key])
        features.append({
            "type": "Feature",
            "properties": props,
            "geometry": {"type": "Point", "coordinates": [dam.lon, dam.lat]},
        })
    geojson = folder / INVENTORY_GEOJSON
    geojson.write_text(
        json.dumps({"type": "FeatureCollection", "name": "control_structures", "features": features}, indent=2),
        encoding="utf-8",
    )
    report = folder / INVENTORY_REPORT
    report.write_text(_report_text(dams, warnings, records), encoding="utf-8")
    return geojson, report


def _report_text(dams: list[Dam], warnings: list[str], records: list[SourceRecord]) -> str:
    lines = [
        "# Dams and control structures",
        "",
        "Structures inside the model boundary. The control stage is the elevation that holds the water body "
        "upstream (published operating level, else the median of measured reservoir levels, else the bathymetry "
        "water surface). The invert is the outlet or bed, not that stage. A bathymetry invert is the lake water "
        "level minus a deep lake-depth sample beside the structure.",
        "",
        f"{len(dams)} structure(s); {sum(1 for d in dams if d.control_m is not None)} with a control stage; "
        f"{sum(1 for d in dams if d.invert_m is not None)} with an invert.",
        "",
    ]
    if warnings:
        lines += ["## Warnings", ""] + [f"- {text}" for text in warnings] + [""]
    lines += [
        "| Structure | Kind | Lake | Control stage (m) | Source | Invert (m) | Invert source | Height (m) |",
        "|---|---|---|---|---|---|---|---|",
    ]
    ranked = sorted(dams, key=lambda d: (d.control_m is None, d.name.startswith("(unnamed"), d.name))
    for dam in ranked:
        lines.append(
            f"| {dam.name} | {dam.kind} | {dam.lake} | {_fmt(dam.control_m)} | {dam.control_source} | "
            f"{_fmt(dam.invert_m)} | {dam.invert_source} | {_fmt(dam.height_m)} |"
        )
    lines.append("")
    for dam in ranked:
        target, levels = dam.target, dam.levels
        if not target and not levels and dam.invert_m is None:
            continue
        bits = [f"**{dam.name}** ({dam.kind}, {dam.lake or 'no upstream lake'})."]
        if dam.control_m is not None:
            bits.append(f"Control stage {_fmt(dam.control_m)} m ({dam.control_source}).")
        if dam.invert_m is not None:
            bits.append(f"Invert {_fmt(dam.invert_m)} m ({dam.invert_source}).")
        if dam.height_m is not None:
            bits.append(f"Height {_fmt(dam.height_m)} m.")
        if target and target.get("targets"):
            rows = ", ".join(
                f"{row.get('when', '')} {row.get('elevation_m')} m".strip()
                for row in target["targets"]
                if isinstance(row, dict)
            )
            if rows:
                bits.append(f"Published targets: {rows}.")
        if target and target.get("notes"):
            bits.append(str(target["notes"]))
        if levels:
            bits.append(
                f"Measured at {dam.station} ({levels.get('from')} to {levels.get('to')}): "
                f"current {_fmt(levels.get('current_m'))} m, median {_fmt(levels.get('median_m'))} m, "
                f"5-95% {_fmt(levels.get('p5_m'))}-{_fmt(levels.get('p95_m'))} m."
            )
        if target and target.get("citation"):
            bits.append(str(target["citation"]))
        lines += [" ".join(bits), ""]
    lines += [
        "## Caveats",
        "",
        "- The Ontario Dam Inventory has no height, crest or invert. Those elevations are published rule curves, "
        "measured levels, or an estimate from the lake bathymetry already on the project.",
        "- Elevations published by the dam owner, and GRCA KiWIS levels, may use an older vertical datum "
        "(for example CGVD28) than the lidar bathymetry (CGVD2013). Differences of a few decimetres are possible.",
        "- A bathymetry invert is the bed beside the structure, not a surveyed outlet invert. It is left blank "
        "when that bed is at or above the control stage.",
        "- Measured reservoir levels are provisional near real-time data.",
        "",
        "## Sources",
        "",
    ]
    if records:
        for rec in records:
            lines.append(f"- {rec.citation}")
    else:
        lines.append("- No inventory returned a structure.")
    lines.append("")
    return "\n".join(lines)


def search_control_structures(
    project,
    log: Callable[[str], None] = print,
    refresh: bool = False,
    is_canceled: Callable[[], bool] = lambda: False,
    progress: Callable[[float], None] | None = None,
    outline: Path | None = None,
) -> ControlSearchResult:
    """Find dams and control structures inside the model boundary, or inside ``outline``, and write the inventory."""
    from .boundary import contains_point
    from .raster import read_array

    def report(pct: float) -> None:
        if progress is not None:
            progress(pct)

    if outline is not None:
        boundary = Path(outline)
        place = "region of interest"
        if not boundary.is_file():
            raise ValueError(f"Outline file not found: '{outline}'")
    else:
        if not project.has_boundary:
            raise ValueError("Find dams needs a model boundary polygon (watershed, rectangle, or vector file).")
        boundary = Path(project.boundary_file) if project.boundary_file else None
        place = "model boundary"
        if boundary is None or not boundary.is_file():
            raise ValueError(f"Boundary file not found: '{project.boundary_file}'")
    report(5)
    bbox = _boundary_bbox(boundary)
    candidates, warnings = query_structures(bbox, project.downloads_dir, refresh, log, is_canceled)
    report(40)
    inside = merge_structures(filter_inside(candidates, lambda lat, lon: contains_point(boundary, lat, lon)))
    log(f"Control structures: {len(inside)} inside the {place} ({len(candidates)} in the outline extent)")

    lakes_path = project.surfaces_dir / "lakes.geojson"
    depth_path = project.surfaces_dir / "lake_depth.tif"
    lakes = _lakes_from_geojson(lakes_path)
    if not lakes_path.is_file() or not depth_path.is_file():
        text = (
            "Control structures: lakes.geojson or lake_depth.tif is missing; "
            "upstream stage and invert need a regional run with lake bathymetry"
        )
        log(text)
        warnings.append(text)
    report(55)

    grid = project.regional_grid()
    matched, unmatched = match_dams(inside, lakes, grid)
    seen = {id(dam) for dam in matched + unmatched}
    kept = matched + unmatched + [dam for dam in inside if id(dam) not in seen]
    by_id = {lake.osm_id: lake for lake in lakes if lake.osm_id}
    for dam in matched:
        lake = by_id.get(dam.lake_osm_id)
        if lake is None:
            continue
        dam.lake_area_ha = lake.area_ha
        dam.lake_max_depth_m = lake.max_depth_m
        dam.lake_method = lake.method

    used: set[str] = set()
    for dam in kept:
        key = _source_key(dam)
        if key:
            used.add(key)
    if kept and GRCA_COVERAGE.intersects(bbox):
        try:
            stations = kiwis_stations(project.downloads_dir, refresh)
        except Exception as exc:  # noqa: BLE001 (levels are optional)
            stations = []
            warnings.append(f"GRCA reservoir levels unavailable: {exc}")
        for dam in kept:
            station = _station_for(dam, stations)
            if station is None:
                continue
            dam.station = station["station_name"]
            try:
                dam.levels = kiwis_levels(str(station["ts_id"]), dam.dem_level_m, project.downloads_dir, refresh)
                used.add("kiwis")
            except Exception as exc:  # noqa: BLE001 (levels are optional)
                warnings.append(f"{dam.station}: reservoir levels unavailable: {exc}")
    targets = load_targets()
    citations: dict[str, str] = {}
    for dam in kept:
        dam.target = _target_for(dam, targets)
        if dam.target and dam.target.get("citation"):
            citations[dam.target["citation"]] = dam.target.get("url", "")
    report(75)

    depth = None
    depth_grid = None
    to_grid = None
    if depth_path.is_file():
        try:
            from .lake_obs import grid_from_geotiff

            depth = read_array(depth_path)
            depth_grid = grid_from_geotiff(depth_path, epsg=project.epsg)
            if depth.shape != (depth_grid.height, depth_grid.width):
                warnings.append(
                    f"lake_depth.tif shape {depth.shape} does not match its grid "
                    f"({depth_grid.height}, {depth_grid.width}); invert not estimated"
                )
                depth = None
            else:
                to_grid = _grid_transform(depth_grid.epsg)
        except Exception as exc:  # noqa: BLE001
            warnings.append(f"Could not read lake depth for invert estimates: {exc}")
            depth = None
    for dam in kept:
        samples = None
        if depth is not None and depth_grid is not None and to_grid is not None and dam.dem_level_m is not None:
            x, y, _ = to_grid.TransformPoint(dam.lon, dam.lat)
            samples = sample_depths(depth, depth_grid, x, y)
        warning = apply_elevations(dam, samples)
        if warning:
            warnings.append(warning)
            log(f"  {warning}")
    report(90)

    records = _records(used, citations, project.downloads_dir)
    geojson_path, report_path = write_inventory(inventory_dir(project), kept, warnings, records)
    with_stage = sum(1 for dam in kept if dam.control_m is not None)
    with_invert = sum(1 for dam in kept if dam.invert_m is not None)
    log(
        f"Control structures: {len(kept)} written, {with_stage} with a control stage, "
        f"{with_invert} with an invert"
    )
    log(f"  {geojson_path}")
    log(f"  {report_path}")
    report(100)
    return ControlSearchResult(kept, records, warnings, geojson_path, report_path)
