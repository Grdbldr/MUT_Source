"""Hydrometric discharge near model outlets: ECCC (Canada), USGS (United States), then K-water (South Korea).

Writes daily/monthly series and long-term averages under ``1_data/flows/``. Observed Q is for
calibration against critical-depth SWBC outflow, not a prescribed well.
"""

from __future__ import annotations

import csv
import hashlib
import io
import json
import math
import time
from calendar import monthrange
from dataclasses import dataclass, field
from datetime import date, datetime, timezone
from pathlib import Path
from typing import Callable

import numpy as np
from osgeo import ogr, osr

from .climate import RECORD_YEARS, record_window
from .geo import GeoBBox
from .net import session
from .providers.base import SourceRecord

CACHE_DAYS = 7
MATCH_KM = 25.0
# Above this count the Gather dialog asks before downloading a daily series for every station.
AREA_DISCHARGE_CONFIRM = 40
CFS_TO_M3S = 0.028316846592

ECCC_STATIONS = "https://api.weather.gc.ca/collections/hydrometric-stations/items"
ECCC_DAILY = "https://api.weather.gc.ca/collections/hydrometric-daily-mean/items"
USGS_DV = "https://waterservices.usgs.gov/nwis/dv/"
# Mainland and Jeju. North Korea is outside this archive.
SOUTH_KOREA = GeoBBox(124.5, 33.0, 132.2, 38.8)
# K-water public-data files on data.go.kr. The file pages are the citation.
# The CSV bytes are the login-free fileDownload links (not the keyed JSON/XML API).
KWATER_HOME = "https://www.kwater.or.kr/"
KWATER_STATIONS_PAGE = "https://www.data.go.kr/data/15049847/fileData.do"
KWATER_HOURLY_PAGE = "https://www.data.go.kr/data/15153397/fileData.do"
KWATER_STATIONS_URL = (
    "https://www.data.go.kr/cmm/cmm/fileDownload.do?atchFileId=FILE_000000002531896&fileDetailSn=1"
)
KWATER_HOURLY_URL = (
    "https://www.data.go.kr/cmm/cmm/fileDownload.do?atchFileId=FILE_000000003546079&fileDetailSn=1"
)
_KWATER_DOWN = (
    "K-water files were not downloaded from data.go.kr. "
    "The site did not accept a connection or returned an HTTP error."
)
# Parsed once per cache directory. A failed hourly download is remembered so later stations do not wait again.
_KWATER_SERIES: dict[str, tuple[tuple[int, int], dict[str, list[dict]]]] = {}
_KWATER_FAIL: dict[str, Exception] = {}

CITATIONS = {
    "eccc": (
        "Environment and Climate Change Canada, National Hydrometric Program (HYDAT) via MSC GeoMet OGC API. "
        "https://api.weather.gc.ca/collections/hydrometric-daily-mean"
    ),
    "usgs": (
        "U.S. Geological Survey, National Water Information System / Water Data APIs. "
        "https://waterdata.usgs.gov/"
    ),
    "kwater": (
        "Korea Water Resources Corporation (K-water) public-data files on data.go.kr: "
        "water-level station specifications "
        "(https://www.data.go.kr/data/15049847/fileData.do) and hourly stage and discharge "
        "(https://www.data.go.kr/data/15153397/fileData.do). "
        "https://www.kwater.or.kr/"
    ),
}


@dataclass
class Outlet:
    name: str
    lon: float
    lat: float
    source: str = ""


@dataclass
class GaugeMatch:
    outlet: Outlet
    agency: str
    station_id: str
    station_name: str
    lon: float
    lat: float
    distance_km: float
    daily_path: Path | None = None
    monthly_path: Path | None = None
    lta: dict = field(default_factory=dict)
    monthly_lta: dict = field(default_factory=dict)


@dataclass
class FlowsResult:
    gauges: list[GaugeMatch] = field(default_factory=list)
    gauges_path: Path | None = None
    lta_path: Path | None = None
    summary_path: Path | None = None
    records: list[SourceRecord] = field(default_factory=list)
    warnings: list[str] = field(default_factory=list)

    def stats(self) -> dict:
        return {
            "gauges": [
                {
                    "outlet": g.outlet.name,
                    "agency": g.agency,
                    "station_id": g.station_id,
                    "station_name": g.station_name,
                    "lon": g.lon,
                    "lat": g.lat,
                    "distance_km": g.distance_km,
                    "lta": g.lta,
                    "monthly_lta": g.monthly_lta,
                    "daily": str(g.daily_path) if g.daily_path else None,
                    "monthly": str(g.monthly_path) if g.monthly_path else None,
                }
                for g in self.gauges
            ],
            "warnings": self.warnings,
            "gauges_file": str(self.gauges_path) if self.gauges_path else None,
            "lta_file": str(self.lta_path) if self.lta_path else None,
        }


def flows_dir(project) -> Path:
    return project.output_path / "1_data" / "flows"


def area_gauges_path(project) -> Path:
    return flows_dir(project) / "area_gauges.geojson"


def area_flows_path(project) -> Path:
    return flows_dir(project) / "area_flows.json"


def _cache_ok(path: Path, refresh: bool) -> bool:
    return path.exists() and not refresh and time.time() - path.stat().st_mtime < CACHE_DAYS * 86400


def _metres(lon1: float, lat1: float, lon2: float, lat2: float) -> float:
    """Approximate great-circle distance (m)."""
    r = 6371000.0
    p1, p2 = math.radians(lat1), math.radians(lat2)
    dphi = math.radians(lat2 - lat1)
    dl = math.radians(lon2 - lon1)
    a = math.sin(dphi / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ** 2
    return 2 * r * math.asin(min(1.0, math.sqrt(a)))


def find_outlets(project) -> list[Outlet]:
    """Level-1 stream ends from mesh GeoPackages, else project location."""
    outlets: list[Outlet] = []
    mesh_root = project.mesh_root
    if mesh_root.exists():
        for gpkg in sorted(mesh_root.glob("*/*.gpkg")) + sorted((mesh_root / "_streams").glob("*_preview.gpkg") if (mesh_root / "_streams").exists() else []):
            found = _outlets_from_gpkg(gpkg, project.epsg)
            if found:
                outlets.extend(found)
                break
    if not outlets and project.has_boundary and project.boundary_file:
        # Fall back: project site (often near the outlet for watershed delineation)
        outlets.append(Outlet(name="project_location", lon=project.lon, lat=project.lat, source="project"))
    if not outlets:
        outlets.append(Outlet(name="project_location", lon=project.lon, lat=project.lat, source="project"))
    # Deduplicate by rounded lon/lat
    uniq: list[Outlet] = []
    seen: set[tuple[float, float]] = set()
    for o in outlets:
        key = (round(o.lon, 4), round(o.lat, 4))
        if key in seen:
            continue
        seen.add(key)
        uniq.append(o)
    return uniq


def _outlets_from_gpkg(path: Path, epsg: int) -> list[Outlet]:
    """Downstream ends of level-1 stream lines in a mesh/preview GeoPackage."""
    ds = ogr.Open(str(path))
    if ds is None:
        return []
    layer = None
    for i in range(ds.GetLayerCount()):
        lyr = ds.GetLayerByIndex(i)
        name = (lyr.GetName() or "").lower()
        if name in ("streams", "stream", "ranked_streams"):
            layer = lyr
            break
    if layer is None:
        layer = ds.GetLayerByIndex(0)
    if layer is None:
        return []
    src = layer.GetSpatialRef()
    dst = osr.SpatialReference()
    dst.ImportFromEPSG(4326)
    dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    transform = None
    if src is not None and not src.IsSame(dst):
        transform = osr.CoordinateTransformation(src, dst)
    outlets: list[Outlet] = []
    layer.ResetReading()
    for feat in layer:
        level = feat.GetField("level") if feat.GetFieldIndex("level") >= 0 else feat.GetField("stream_level") if feat.GetFieldIndex("stream_level") >= 0 else None
        try:
            if level is not None and int(level) != 1:
                continue
        except (TypeError, ValueError):
            continue
        geom = feat.GetGeometryRef()
        if geom is None:
            continue
        g = geom.Clone()
        if transform is not None:
            g.Transform(transform)
        # LineString: last vertex is downstream
        if g.GetGeometryType() in (ogr.wkbLineString, ogr.wkbLineString25D):
            n = g.GetPointCount()
            if n < 2:
                continue
            x, y, _z = g.GetPoint(n - 1)
        elif g.GetGeometryCount() > 0:
            part = g.GetGeometryRef(g.GetGeometryCount() - 1)
            n = part.GetPointCount()
            if n < 2:
                continue
            x, y, _z = part.GetPoint(n - 1)
        else:
            continue
        name = ""
        for field in ("name", "NAME", "gnis_name", "GNIS_NAME"):
            if feat.GetFieldIndex(field) >= 0:
                name = feat.GetField(field) or ""
                if name:
                    break
        outlets.append(Outlet(name=name or "level1_outlet", lon=float(x), lat=float(y), source=path.name))
    return outlets


def _eccc_stations(bbox: GeoBBox, cache_dir: Path, refresh: bool) -> list[dict]:
    key = hashlib.md5(f"eccc_st|{bbox.as_list()}".encode()).hexdigest()[:12]
    cache = cache_dir / f"eccc_stations_{key}.json"
    if _cache_ok(cache, refresh):
        return json.loads(cache.read_text(encoding="utf-8"))
    params = {
        "bbox": f"{bbox.west},{bbox.south},{bbox.east},{bbox.north}",
        "limit": 1000,
        "f": "json",
    }
    resp = session().get(ECCC_STATIONS, params=params, timeout=120)
    resp.raise_for_status()
    data = resp.json()
    features = data.get("features") or []
    stations = []
    for feat in features:
        props = feat.get("properties") or {}
        geom = feat.get("geometry") or {}
        coords = geom.get("coordinates") or [None, None]
        stations.append({
            "id": props.get("STATION_NUMBER") or props.get("IDENTIFIER"),
            "name": props.get("STATION_NAME") or "",
            "lon": float(coords[0]) if coords[0] is not None else None,
            "lat": float(coords[1]) if coords[1] is not None else None,
            "status": props.get("STATUS_EN") or props.get("STATUS") or "",
        })
    cache.parent.mkdir(parents=True, exist_ok=True)
    cache.write_text(json.dumps(stations), encoding="utf-8")
    return [s for s in stations if s["id"] and s["lon"] is not None and s["lat"] is not None]


def _usgs_sites(lon: float, lat: float, cache_dir: Path, refresh: bool, radius_km: float = MATCH_KM) -> list[dict]:
    """USGS sites near a point via bbox search on the OGC API (fallback: empty)."""
    dlat = radius_km / 111.0
    dlon = radius_km / max(20.0, 111.0 * math.cos(math.radians(lat)))
    bbox = GeoBBox(lon - dlon, lat - dlat, lon + dlon, lat + dlat)
    return _usgs_sites_bbox(bbox, cache_dir, refresh)


def _usgs_sites_bbox(bbox: GeoBBox, cache_dir: Path, refresh: bool) -> list[dict]:
    """USGS discharge sites whose site record falls in ``bbox``."""
    key = hashlib.md5(f"usgs_st|{bbox.as_list()}".encode()).hexdigest()[:12]
    cache = cache_dir / f"usgs_sites_{key}.json"
    if _cache_ok(cache, refresh):
        return json.loads(cache.read_text(encoding="utf-8"))
    # NWIS site service is more reliable for discharge site discovery
    url = "https://waterservices.usgs.gov/nwis/site/"
    params = {
        "format": "rdb",
        "bBox": f"{bbox.west:.5f},{bbox.south:.5f},{bbox.east:.5f},{bbox.north:.5f}",
        "parameterCd": "00060",
        "siteStatus": "all",
        "hasDataTypeCd": "dv",
    }
    resp = session().get(url, params=params, timeout=120)
    resp.raise_for_status()
    stations = _parse_usgs_rdb_sites(resp.text)
    cache.parent.mkdir(parents=True, exist_ok=True)
    cache.write_text(json.dumps(stations), encoding="utf-8")
    return stations


def _parse_usgs_rdb_sites(text: str) -> list[dict]:
    lines = [ln for ln in text.splitlines() if ln and not ln.startswith("#")]
    if len(lines) < 2:
        return []
    header = lines[0].split("\t")
    # USGS RDB: second data line is field-width codes (e.g. 15s, 50s, …)
    body_start = 2 if len(lines) > 2 and "\t" in lines[1] and not lines[1].startswith("USGS") else 1
    body = lines[body_start:]
    idx = {name: i for i, name in enumerate(header)}
    out = []
    for ln in body:
        cols = ln.split("\t")
        try:
            sid = cols[idx["site_no"]] if "site_no" in idx else cols[1]
            name = cols[idx["station_nm"]] if "station_nm" in idx else ""
            lat = float(cols[idx["dec_lat_va"]]) if "dec_lat_va" in idx else None
            lon = float(cols[idx["dec_long_va"]]) if "dec_long_va" in idx else None
        except (IndexError, ValueError, KeyError):
            continue
        if lat is None or lon is None:
            continue
        out.append({"id": sid, "name": name, "lon": lon, "lat": lat})
    return out


def _nearest(outlet: Outlet, stations: list[dict], max_km: float = MATCH_KM) -> dict | None:
    best = None
    for st in stations:
        dist = _metres(outlet.lon, outlet.lat, st["lon"], st["lat"]) / 1000.0
        if dist <= max_km and (best is None or dist < best[0]):
            best = (dist, st)
    if best is None:
        return None
    dist, st = best
    return {**st, "distance_km": dist}


def _positive_q(value) -> float | None:
    """Finite discharge strictly greater than zero, or ``None``."""
    try:
        q = float(value)
    except (TypeError, ValueError):
        return None
    if not math.isfinite(q) or q <= 0.0:
        return None
    return q


def _positive_daily_mean(daily: list[dict] | None) -> float | None:
    """Mean of a daily series when that mean is positive.

    An empty series, a non-numeric series, and a series of zeros are ``None``.
    A short overlap (a K-water month inside the ten-year climate window) is enough.
    """
    if not daily:
        return None
    lta, _monthly_lta, _monthly = _aggregate_q(daily)
    return _positive_q((lta or {}).get("mean_m3s"))


def _nearest_positive(
    outlet: Outlet,
    stations: list[dict],
    series_for: Callable[[dict], list[dict]],
    max_km: float = MATCH_KM,
) -> tuple[dict | None, list[dict]]:
    """Nearest station within ``max_km`` whose series has a positive mean discharge.

    Stations are tried from nearest to farthest. A station with no series, or a mean
    that is zero, is skipped. The first positive mean stops the search.
    """
    ranked: list[tuple[float, dict]] = []
    for station in stations:
        try:
            lon = float(station["lon"])
            lat = float(station["lat"])
        except (KeyError, TypeError, ValueError):
            continue
        dist = _metres(outlet.lon, outlet.lat, lon, lat) / 1000.0
        if dist <= max_km:
            ranked.append((dist, station))
    ranked.sort(key=lambda item: (item[0], str(item[1].get("id") or "")))
    for dist, station in ranked:
        daily = series_for(station) or []
        if _positive_daily_mean(daily) is None:
            continue
        return {**station, "distance_km": dist}, daily
    return None, []


def _eccc_daily(station_id: str, start: date, end: date, cache_dir: Path, refresh: bool) -> list[dict]:
    key = hashlib.md5(f"eccc_q|{station_id}|{start}|{end}".encode()).hexdigest()[:12]
    cache = cache_dir / f"eccc_daily_{station_id}_{key}.json"
    if _cache_ok(cache, refresh):
        data = json.loads(cache.read_text(encoding="utf-8"))
    else:
        rows = []
        offset = 0
        limit = 10000
        while True:
            params = {
                "STATION_NUMBER": station_id,
                "datetime": f"{start.isoformat()}/{end.isoformat()}",
                "limit": limit,
                "offset": offset,
                "f": "json",
            }
            resp = session().get(ECCC_DAILY, params=params, timeout=180)
            resp.raise_for_status()
            batch = resp.json().get("features") or []
            if not batch:
                break
            rows.extend(batch)
            if len(batch) < limit:
                break
            offset += limit
        data = rows
        cache.parent.mkdir(parents=True, exist_ok=True)
        cache.write_text(json.dumps(data), encoding="utf-8")
    out = []
    for feat in data:
        props = feat.get("properties") or feat
        q = props.get("DISCHARGE")
        stamp = props.get("DATE") or props.get("datetime")
        if q is None or stamp is None:
            continue
        try:
            out.append({"date": date.fromisoformat(str(stamp)[:10]), "Q_m3s": float(q)})
        except (TypeError, ValueError):
            continue
    out.sort(key=lambda r: r["date"])
    return out


def _usgs_daily(station_id: str, start: date, end: date, cache_dir: Path, refresh: bool) -> list[dict]:
    key = hashlib.md5(f"usgs_q|{station_id}|{start}|{end}".encode()).hexdigest()[:12]
    cache = cache_dir / f"usgs_daily_{station_id}_{key}.rdb"
    if _cache_ok(cache, refresh):
        text = cache.read_text(encoding="utf-8")
    else:
        params = {
            "format": "rdb",
            "sites": station_id,
            "startDT": start.isoformat(),
            "endDT": end.isoformat(),
            "parameterCd": "00060",
            "statCd": "00003",
            "siteStatus": "all",
        }
        resp = session().get(USGS_DV, params=params, timeout=180)
        resp.raise_for_status()
        text = resp.text
        cache.parent.mkdir(parents=True, exist_ok=True)
        cache.write_text(text, encoding="utf-8")
    return _parse_usgs_dv(text)


def _parse_usgs_dv(text: str) -> list[dict]:
    lines = [ln for ln in text.splitlines() if ln and not ln.startswith("#")]
    if len(lines) < 2:
        return []
    header = lines[0].split("\t")
    body = lines[2:] if len(lines) > 2 else lines[1:]
    # find value column (agency_cd, site_no, datetime, value, ...)
    idx = {name: i for i, name in enumerate(header)}
    date_i = idx.get("datetime", idx.get("dateTime", 2))
    val_i = None
    for name, i in idx.items():
        if name.endswith("_00060_00003") or name == "value":
            val_i = i
            break
    if val_i is None:
        # often 4th column
        val_i = 3 if len(header) > 3 else None
    if val_i is None:
        return []
    out = []
    for ln in body:
        cols = ln.split("\t")
        if len(cols) <= max(date_i, val_i):
            continue
        try:
            d = date.fromisoformat(cols[date_i][:10])
            q_cfs = float(cols[val_i])
        except (ValueError, TypeError):
            continue
        out.append({"date": d, "Q_m3s": q_cfs * CFS_TO_M3S})
    out.sort(key=lambda r: r["date"])
    return out


class _KwaterDown(Exception):
    """data.go.kr did not return a K-water file. Further requests would only wait."""


def _in_bbox(bbox: GeoBBox, lon: float, lat: float) -> bool:
    return bbox.west <= lon <= bbox.east and bbox.south <= lat <= bbox.north


def _norm_header(value) -> str:
    return "".join(str(value).strip().split()).casefold()


def _column_index(headers: list[str], aliases: tuple[str, ...]) -> int | None:
    """First header that equals an alias, else one that starts with or contains it."""
    norm = [_norm_header(header) for header in headers]
    for alias in aliases:
        if alias in norm:
            return norm.index(alias)
    for alias in aliases:
        for index, header in enumerate(norm):
            if header.startswith(alias) or alias in header:
                return index
    return None


_STATION_FIELDS = {
    "code": ("수위관측소코드", "관측소코드", "stationcode", "code", "obscd"),
    "name": ("수위관측소명", "관측소명", "stationname", "name", "obsnm"),
    "basin": ("수계", "basin", "riverbasin", "watershed"),
    "lon": ("경도", "longitude", "lon", "lng"),
    "lat": ("위도", "latitude", "lat"),
}
_HOURLY_FIELDS = {
    "time": ("측정시간", "관측시간", "datetime", "timestamp", "time", "date"),
    "name": ("관측소명", "수위관측소명", "stationname", "name"),
    "q": ("시간별유량", "hourlydischarge", "discharge", "flow", "유량"),
}


def _decode_table(raw: bytes) -> str:
    """Korean government CSVs are often CP949. UTF-8, with or without a BOM, is accepted."""
    if raw.startswith(b"\xef\xbb\xbf"):
        return raw.decode("utf-8-sig")
    try:
        return raw.decode("utf-8")
    except UnicodeDecodeError:
        return raw.decode("cp949")


def _parse_number(value) -> float | None:
    """A finite float. Blanks, dashes, and other non-numeric cells are skipped, not treated as zero."""
    if value is None:
        return None
    text = str(value).strip().replace(",", "")
    if not text or text.casefold() in ("-", "null", "none", "na", "n/a"):
        return None
    try:
        number = float(text)
    except ValueError:
        return None
    if not math.isfinite(number):
        return None
    return number


def _parse_kwater_stamp(value) -> date | None:
    """Calendar day from ``YYYY-MM-DD HH:MM`` or catalog ``YYYYMMDDHH``."""
    digits = "".join(ch for ch in str(value) if ch.isdigit())
    if len(digits) < 8:
        return None
    try:
        year = int(digits[0:4])
        month = int(digits[4:6])
        day = int(digits[6:8])
        if len(digits) >= 10 and int(digits[8:10]) > 24:
            return None
        if len(digits) >= 12 and int(digits[10:12]) > 59:
            return None
        return date(year, month, day)
    except ValueError:
        return None


def _parse_kwater_stations(text: str) -> list[dict]:
    """Station specification rows with a code, name, basin, and a usable longitude and latitude.

    A coordinate that is blank, non-numeric, or outside the geographic range drops that station.
    """
    reader = csv.reader(io.StringIO(text))
    try:
        header = next(reader)
    except StopIteration:
        return []
    columns = {field: _column_index(header, aliases) for field, aliases in _STATION_FIELDS.items()}
    if columns["code"] is None or columns["name"] is None or columns["lon"] is None or columns["lat"] is None:
        raise ValueError("K-water station file is missing the code, name, longitude, or latitude column")
    stations: list[dict] = []
    seen: set[str] = set()
    for row in reader:
        if columns["code"] >= len(row) or columns["name"] >= len(row):
            continue
        sid = row[columns["code"]].strip()
        name = row[columns["name"]].strip()
        if not sid or not name or sid in seen:
            continue
        lon = _parse_number(row[columns["lon"]]) if columns["lon"] < len(row) else None
        lat = _parse_number(row[columns["lat"]]) if columns["lat"] < len(row) else None
        if lon is None or lat is None or abs(lon) > 180.0 or abs(lat) > 90.0:
            continue
        basin = ""
        if columns["basin"] is not None and columns["basin"] < len(row):
            basin = row[columns["basin"]].strip()
        seen.add(sid)
        stations.append({"id": sid, "name": name, "basin": basin, "lon": lon, "lat": lat})
    return stations


def _iter_kwater_hours(text: str):
    """Hourly discharge samples ``(station name, calendar day, m³/s)``. Blanks are not yielded."""
    reader = csv.reader(io.StringIO(text))
    try:
        header = next(reader)
    except StopIteration:
        return
    columns = {field: _column_index(header, aliases) for field, aliases in _HOURLY_FIELDS.items()}
    if columns["time"] is None or columns["name"] is None or columns["q"] is None:
        raise ValueError("K-water hourly file is missing the time, station name, or discharge column")
    need = max(columns["time"], columns["name"], columns["q"])
    for row in reader:
        if len(row) <= need:
            continue
        day = _parse_kwater_stamp(row[columns["time"]])
        q = _parse_number(row[columns["q"]])
        name = row[columns["name"]].strip()
        if day is None or q is None or not name:
            continue
        yield name, day, q


def _means_by_key(groups: dict[tuple, list[float]]) -> dict[str, list[dict]]:
    """Daily mean of the finite hourly values collected for each key. An empty day is absent."""
    out: dict[str, list[dict]] = {}
    for (key, day), values in groups.items():
        if not values:
            continue
        out.setdefault(str(key), []).append({"date": day, "Q_m3s": sum(values) / len(values)})
    for rows in out.values():
        rows.sort(key=lambda row: row["date"])
    return out


def _aggregate_kwater_hourly(text: str, start: date, end: date) -> dict[str, list[dict]]:
    """Daily mean discharge keyed by the discharge-file station name, inside ``start``..``end``."""
    groups: dict[tuple, list[float]] = {}
    for name, day, q in _iter_kwater_hours(text):
        if start <= day <= end:
            groups.setdefault((name.strip(), day), []).append(q)
    return _means_by_key(groups)


def _kwater_name_index(stations: list[dict]) -> tuple[dict[str, dict], dict[str, dict]]:
    """Exact stripped names, plus names with every space removed when that key is unique."""
    exact: dict[str, dict] = {}
    grouped: dict[str, list[dict]] = {}
    for station in stations:
        name = str(station.get("name") or "").strip()
        if not name:
            continue
        exact.setdefault(name, station)
        grouped.setdefault("".join(name.split()), []).append(station)
    folded = {key: rows[0] for key, rows in grouped.items() if len(rows) == 1}
    return exact, folded


def _match_kwater_name(name: str, exact: dict[str, dict], folded: dict[str, dict]) -> dict | None:
    """Join a discharge name to a specification station.

    Exact match after strip. If that misses, try the same name with spaces removed, and only when
    one specification station has that form. Anything still unmatched is left unused.
    """
    stripped = str(name).strip()
    if stripped in exact:
        return exact[stripped]
    return folded.get("".join(stripped.split()))


def _kwater_series_for_stations(stations: list[dict], text: str, start: date, end: date) -> dict[str, list[dict]]:
    """Daily means for specification stations. Discharge names that do not join are ignored."""
    exact, folded = _kwater_name_index(stations)
    groups: dict[tuple, list[float]] = {}
    for name, day, q in _iter_kwater_hours(text):
        if day < start or day > end:
            continue
        station = _match_kwater_name(name, exact, folded)
        if station is None:
            continue
        groups.setdefault((station["id"], day), []).append(q)
    return _means_by_key(groups)


def _kwater_download(url: str) -> bytes:
    """One file download. A connection or HTTP failure raises ``_KwaterDown`` and does not retry."""
    import requests

    try:
        resp = session().get(
            url,
            timeout=(10, 180),
            headers={"Referer": "https://www.data.go.kr/"},
        )
        resp.raise_for_status()
    except requests.exceptions.RequestException as exc:
        raise _KwaterDown(_KWATER_DOWN) from exc
    raw = resp.content or b""
    if not raw or raw.lstrip()[:1] in (b"<", b"{"):
        raise _KwaterDown(_KWATER_DOWN)
    return raw


def _kwater_cached_file(
    cache_dir: Path,
    filename: str,
    url: str,
    refresh: bool,
    is_canceled: Callable[[], bool] | None = None,
) -> bytes:
    """Raw K-water CSV under ``cache_dir``, reused for ``CACHE_DAYS``."""
    path = Path(cache_dir) / filename
    if _cache_ok(path, refresh):
        return path.read_bytes()
    if is_canceled is not None and is_canceled():
        raise InterruptedError("Run canceled")
    raw = _kwater_download(url)
    path.parent.mkdir(parents=True, exist_ok=True)
    part = path.with_suffix(path.suffix + ".part")
    part.write_bytes(raw)
    part.replace(path)
    return raw


def _series_to_json(series: dict[str, list[dict]]) -> dict:
    return {
        sid: [{"date": row["date"].isoformat(), "Q_m3s": row["Q_m3s"]} for row in rows]
        for sid, rows in series.items()
    }


def _series_from_json(payload: dict) -> dict[str, list[dict]]:
    return {
        str(sid): [{"date": date.fromisoformat(row["date"]), "Q_m3s": float(row["Q_m3s"])} for row in rows]
        for sid, rows in payload.items()
    }


def _kwater_daily_index(
    cache_dir: Path,
    refresh: bool,
    is_canceled: Callable[[], bool] | None = None,
) -> dict[str, list[dict]]:
    """All joined daily means from the two national files. The hourly file is downloaded once."""
    key = str(Path(cache_dir).resolve())
    if refresh:
        _KWATER_FAIL.pop(key, None)
    elif key in _KWATER_FAIL:
        raise _KWATER_FAIL[key]
    try:
        station_raw = _kwater_cached_file(
            cache_dir, "kwater_stations.csv", KWATER_STATIONS_URL, refresh, is_canceled,
        )
        hourly_raw = _kwater_cached_file(
            cache_dir, "kwater_hourly.csv", KWATER_HOURLY_URL, refresh, is_canceled,
        )
    except _KwaterDown as exc:
        _KWATER_FAIL[key] = exc
        raise
    station_path = Path(cache_dir) / "kwater_stations.csv"
    hourly_path = Path(cache_dir) / "kwater_hourly.csv"
    stamp = (station_path.stat().st_mtime_ns, hourly_path.stat().st_mtime_ns)
    remembered = _KWATER_SERIES.get(key)
    if remembered is not None and remembered[0] == stamp and not refresh:
        return remembered[1]
    parsed = Path(cache_dir) / "kwater_daily.json"
    if parsed.is_file() and not refresh:
        try:
            payload = json.loads(parsed.read_text(encoding="utf-8"))
            if tuple(payload.get("stamp") or ()) == stamp:
                series = _series_from_json(payload["series"])
                _KWATER_SERIES[key] = (stamp, series)
                return series
        except (OSError, json.JSONDecodeError, KeyError, TypeError, ValueError):
            pass
    if is_canceled is not None and is_canceled():
        raise InterruptedError("Run canceled")
    stations = _parse_kwater_stations(_decode_table(station_raw))
    series = _kwater_series_for_stations(stations, _decode_table(hourly_raw), date.min, date.max)
    parsed.write_text(
        json.dumps({"stamp": list(stamp), "series": _series_to_json(series)}, ensure_ascii=False),
        encoding="utf-8",
    )
    _KWATER_SERIES[key] = (stamp, series)
    return series


def _kwater_stations(
    bbox: GeoBBox,
    cache_dir: Path,
    refresh: bool,
    is_canceled: Callable[[], bool] | None = None,
    log: Callable[[str], None] = print,
) -> list[dict]:
    """K-water specification stations inside ``bbox``. Empty when ``bbox`` misses South Korea.

    Does not download the national hourly file. A connection or HTTP failure is logged once.
    """
    if not SOUTH_KOREA.intersects(bbox):
        return []
    try:
        raw = _kwater_cached_file(cache_dir, "kwater_stations.csv", KWATER_STATIONS_URL, refresh, is_canceled)
        stations = _parse_kwater_stations(_decode_table(raw))
    except InterruptedError:
        raise
    except _KwaterDown as exc:
        log(f"WARNING: {exc}")
        return []
    except Exception as exc:  # noqa: BLE001
        log(f"WARNING: K-water station search failed: {exc}")
        return []
    return [station for station in stations if _in_bbox(bbox, float(station["lon"]), float(station["lat"]))]


def _slice_kwater_daily(rows: list[dict], start: date, end: date) -> list[dict]:
    out = []
    for row in rows:
        day = row["date"]
        if isinstance(day, str):
            day = date.fromisoformat(day)
        if start <= day <= end:
            out.append({"date": day, "Q_m3s": float(row["Q_m3s"])})
    return out


def _kwater_daily(
    station_id: str,
    start: date,
    end: date,
    cache_dir: Path,
    refresh: bool,
    is_canceled: Callable[[], bool] | None = None,
) -> list[dict]:
    """Daily mean discharge (m³/s) for one joined station, sliced from the cached national file.

    Days outside the requested window are omitted. A window that only partly overlaps the file
    returns that overlap. An empty overlap is an empty list, not an error.
    """
    series = _kwater_daily_index(cache_dir, refresh, is_canceled)
    return _slice_kwater_daily(series.get(str(station_id), []), start, end)


def _aggregate_q(daily: list[dict]) -> tuple[dict, dict, list[dict]]:
    if not daily:
        return {}, {}, []
    vals = np.asarray([r["Q_m3s"] for r in daily], dtype=float)
    lta = {
        "mean_m3s": float(np.nanmean(vals)),
        "median_m3s": float(np.nanmedian(vals)),
        "p5_m3s": float(np.nanpercentile(vals, 5)),
        "p95_m3s": float(np.nanpercentile(vals, 95)),
        "min_m3s": float(np.nanmin(vals)),
        "max_m3s": float(np.nanmax(vals)),
        "n_days": int(np.isfinite(vals).sum()),
        "from": daily[0]["date"].isoformat(),
        "to": daily[-1]["date"].isoformat(),
    }
    monthly_lta: dict[str, float] = {}
    for m in range(1, 13):
        subset = vals[[r["date"].month == m for r in daily]]
        if subset.size:
            monthly_lta[str(m)] = float(np.nanmedian(subset))
    buckets: dict[tuple[int, int], list[float]] = {}
    for r in daily:
        buckets.setdefault((r["date"].year, r["date"].month), []).append(r["Q_m3s"])
    monthly = []
    for (y, m) in sorted(buckets):
        arr = np.asarray(buckets[(y, m)], dtype=float)
        monthly.append({
            "year": y,
            "month": m,
            "year_month": f"{y:04d}-{m:02d}",
            "days": monthrange(y, m)[1],
            "Q_m3s_mean": float(np.nanmean(arr)),
            "Q_m3s_median": float(np.nanmedian(arr)),
        })
    return lta, monthly_lta, monthly


def _write_q_daily(path: Path, daily: list[dict]) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["date", "Q_m3s"])
        for r in daily:
            w.writerow([r["date"].isoformat(), f"{r['Q_m3s']:.6g}"])
    return path


def _write_q_monthly(path: Path, monthly: list[dict]) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["year_month", "year", "month", "days", "Q_m3s_mean", "Q_m3s_median"])
        for r in monthly:
            w.writerow([r["year_month"], r["year"], r["month"], r["days"], f"{r['Q_m3s_mean']:.6g}", f"{r['Q_m3s_median']:.6g}"])
    return path


def _write_gauges_geojson(path: Path, gauges: list[GaugeMatch]) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    features = []
    for g in gauges:
        features.append({
            "type": "Feature",
            "geometry": {"type": "Point", "coordinates": [g.lon, g.lat]},
            "properties": {
                "outlet": g.outlet.name,
                "agency": g.agency,
                "station_id": g.station_id,
                "station_name": g.station_name,
                "distance_km": g.distance_km,
                "mean_m3s": g.lta.get("mean_m3s"),
                "median_m3s": g.lta.get("median_m3s"),
            },
        })
    path.write_text(json.dumps({"type": "FeatureCollection", "features": features}, indent=2), encoding="utf-8")
    return path


def load_flows(project) -> dict | None:
    path = flows_dir(project) / "flows.json"
    if not path.exists():
        return None
    return json.loads(path.read_text(encoding="utf-8"))


# Model time unit is days. A year of 365.25 d converts a constant m/d rate to mm/yr.
_SECONDS_PER_DAY = 86400.0
DAYS_PER_YEAR = 365.25


def downstream_gauge(flows: dict | None) -> dict | None:
    """Gauge with the largest positive long-term mean discharge, or ``None``."""
    if not flows:
        return None
    best: dict | None = None
    best_q = 0.0
    for gauge in flows.get("gauges") or []:
        if not isinstance(gauge, dict):
            continue
        lta = gauge.get("lta") or {}
        q = _positive_q(lta.get("mean_m3s"))
        if q is None:
            continue
        if best is None or q > best_q:
            best = gauge
            best_q = q
    return best


def _area_gauge_q(gauge: dict) -> float | None:
    """Positive mean from an area-gauge row (top-level ``mean_m3s`` or ``lta``)."""
    q = _positive_q(gauge.get("mean_m3s"))
    if q is not None:
        return q
    lta = gauge.get("lta") or {}
    return _positive_q(lta.get("mean_m3s"))


def _nearest_area_gauge(outlet: Outlet, gauges: list, max_km: float = MATCH_KM) -> dict | None:
    """Nearest rough-area gauge within ``max_km`` with a positive mean discharge."""
    best: dict | None = None
    best_dist = 0.0
    for gauge in gauges or []:
        if not isinstance(gauge, dict):
            continue
        q = _area_gauge_q(gauge)
        if q is None:
            continue
        try:
            lon = float(gauge["lon"])
            lat = float(gauge["lat"])
        except (KeyError, TypeError, ValueError):
            continue
        dist = _metres(outlet.lon, outlet.lat, lon, lat) / 1000.0
        if dist > max_km or (best is not None and dist >= best_dist):
            continue
        best_dist = dist
        best = {
            "outlet": outlet.name,
            "agency": gauge.get("agency") or "",
            "station_id": str(gauge.get("station_id") or gauge.get("id") or ""),
            "station_name": gauge.get("station_name") or gauge.get("name") or "",
            "lon": lon,
            "lat": lat,
            "distance_km": dist,
            "lta": {"mean_m3s": q},
        }
    return best


def select_climate_gauge(stored: dict | None, outlets: list[Outlet], area_gauges: list) -> dict | None:
    """Gauge that can drive downstream-gauge recharge.

    A saved ``flows.json`` gauge is used when its mean is positive and it belongs to a
    current level-1 outlet. A project-location match from before the streams were built
    does not count once a stream outlet exists. Otherwise the nearest rough-area gauge
    within ``MATCH_KM`` with a positive mean is used. That mean may be a short K-water
    overlap; ten years of discharge are not required. A mean of zero does not count.
    """
    stream = [outlet for outlet in outlets if outlet.source != "project"]
    targets = stream or list(outlets)
    stream_names = {outlet.name for outlet in stream}
    if stream_names:
        matched = []
        for gauge in (stored or {}).get("gauges") or []:
            if not isinstance(gauge, dict):
                continue
            if str(gauge.get("outlet") or "") not in stream_names:
                continue
            if _positive_q((gauge.get("lta") or {}).get("mean_m3s")) is None:
                continue
            matched.append(gauge)
        chosen = downstream_gauge({"gauges": matched})
        if chosen is not None:
            return chosen
    elif downstream_gauge(stored) is not None:
        return downstream_gauge(stored)
    picks = []
    for outlet in targets:
        gauge = _nearest_area_gauge(outlet, area_gauges)
        if gauge is not None:
            picks.append(gauge)
    return downstream_gauge({"gauges": picks})


def resolve_downstream_gauge(project) -> dict | None:
    """Downstream gauge for the climate choice, from the current outlet.

    Level-1 stream ends win over a saved project-location match. When that saved match
    has no positive discharge, the rough-area gauges already on disk are used.
    """
    stored = load_flows(project)
    try:
        outlets = find_outlets(project)
    except Exception:  # noqa: BLE001
        return downstream_gauge(stored)
    area_gauges: list = []
    path = area_flows_path(project)
    if path.is_file():
        try:
            payload = json.loads(path.read_text(encoding="utf-8"))
            area_gauges = list(payload.get("gauges") or [])
        except (OSError, json.JSONDecodeError, TypeError, ValueError):
            area_gauges = []
    return select_climate_gauge(stored, outlets, area_gauges)


def gauge_recharge_m_per_d(q_m3s: float, area_m2: float) -> float:
    """Uniform recharge (m/d) = mean discharge (m3/s) * 86400 / domain area (m2)."""
    area = float(area_m2)
    q = float(q_m3s)
    if not math.isfinite(area) or area <= 0.0:
        raise ValueError("Domain area must be positive")
    if not math.isfinite(q) or q <= 0.0:
        raise ValueError("Gauge discharge must be positive")
    return q * _SECONDS_PER_DAY / area


def m_per_d_to_mm_per_yr(rate_m_per_d: float) -> float:
    """Convert a constant recharge from m/d to mm/yr (365.25 d/yr)."""
    return float(rate_m_per_d) * 1000.0 * DAYS_PER_YEAR


def mm_per_yr_to_m_per_d(rate_mm_per_yr: float) -> float:
    """Convert a constant recharge from mm/yr to m/d (365.25 d/yr)."""
    return float(rate_mm_per_yr) / (1000.0 * DAYS_PER_YEAR)


def retrieve_flows(
    project,
    log: Callable[[str], None] = print,
    refresh: bool = False,
    is_canceled: Callable[[], bool] | None = None,
    match_km: float = MATCH_KM,
) -> FlowsResult:
    """Match gauges to outlets and download daily discharge for the climate record window."""
    is_canceled = is_canceled or (lambda: False)
    start, end = record_window()
    outlets = find_outlets(project)
    cache = project.downloads_dir
    cache.mkdir(parents=True, exist_ok=True)
    out_dir = flows_dir(project)
    out_dir.mkdir(parents=True, exist_ok=True)
    result = FlowsResult()
    used: set[str] = set()

    # Expand search bbox around all outlets
    lons = [o.lon for o in outlets]
    lats = [o.lat for o in outlets]
    pad = match_km / 80.0
    search = GeoBBox(min(lons) - pad, min(lats) - pad, max(lons) + pad, max(lats) + pad)

    eccc_stations: list[dict] = []
    try:
        if is_canceled():
            raise InterruptedError("Run canceled")
        eccc_stations = _eccc_stations(search, cache, refresh)
        log(f"Flows: {len(eccc_stations)} ECCC station(s) in search area")
    except InterruptedError:
        raise
    except Exception as exc:  # noqa: BLE001
        result.warnings.append(f"ECCC station search failed: {exc}")

    kwater_stations: list[dict] = []
    kwater_down = False
    if SOUTH_KOREA.intersects(search):
        try:
            if is_canceled():
                raise InterruptedError("Run canceled")
            kwater_stations = _kwater_stations(search, cache, refresh, is_canceled, log)
            log(f"Flows: {len(kwater_stations)} K-water station(s) in search area")
        except InterruptedError:
            raise
        except Exception as exc:  # noqa: BLE001
            result.warnings.append(f"K-water station search failed: {exc}")

    for outlet in outlets:
        if is_canceled():
            raise InterruptedError("Run canceled")
        match = _nearest(outlet, eccc_stations, match_km) if eccc_stations else None
        agency = "eccc"
        daily: list[dict] = []
        if match is not None:
            try:
                daily = _eccc_daily(match["id"], start, end, cache, refresh)
                used.add("eccc")
            except Exception as exc:  # noqa: BLE001
                result.warnings.append(f"ECCC {match['id']}: {exc}")
                match = None
                daily = []
        if match is None or not daily:
            try:
                usgs = _usgs_sites(outlet.lon, outlet.lat, cache, refresh, match_km)
                match = _nearest(outlet, usgs, match_km)
                if match is not None:
                    daily = _usgs_daily(match["id"], start, end, cache, refresh)
                    if daily:
                        agency = "usgs"
                        used.add("usgs")
            except Exception as exc:  # noqa: BLE001
                result.warnings.append(f"USGS near {outlet.name}: {exc}")
                match = None
                daily = []
        # ECCC and USGS keep their nearest series. K-water then fills a gap, including when that
        # series is empty or averages to zero. A nearer K-water gauge with no positive discharge
        # is skipped; the mean may be only the days present in the published file.
        if _positive_daily_mean(daily) is None and kwater_stations and not kwater_down:
            previous = (match, daily, agency)
            try:
                kmatch, kdaily = _nearest_positive(
                    outlet,
                    kwater_stations,
                    lambda station: _kwater_daily(
                        station["id"], start, end, cache, refresh, is_canceled,
                    ),
                    match_km,
                )
                if kmatch is not None:
                    match = kmatch
                    daily = kdaily
                    agency = "kwater"
                    used.add("kwater")
            except InterruptedError:
                raise
            except _KwaterDown as exc:
                result.warnings.append(str(exc))
                kwater_down = True
                match, daily, agency = previous
            except Exception as exc:  # noqa: BLE001
                result.warnings.append(f"K-water near {outlet.name}: {exc}")
                match, daily, agency = previous
        if match is None or not daily:
            result.warnings.append(f"No discharge gauge within {match_km:g} km of outlet '{outlet.name}'")
            continue
        lta, monthly_lta, monthly = _aggregate_q(daily)
        sid = str(match["id"]).replace("/", "_")
        daily_path = _write_q_daily(out_dir / f"outlet_{sid}_daily.csv", daily)
        monthly_path = _write_q_monthly(out_dir / f"outlet_{sid}_monthly.csv", monthly)
        gauge = GaugeMatch(
            outlet=outlet,
            agency=agency,
            station_id=str(match["id"]),
            station_name=match.get("name") or "",
            lon=float(match["lon"]),
            lat=float(match["lat"]),
            distance_km=float(match["distance_km"]),
            daily_path=daily_path,
            monthly_path=monthly_path,
            lta=lta,
            monthly_lta=monthly_lta,
        )
        result.gauges.append(gauge)
        log(
            f"Flows: {outlet.name} → {agency.upper()} {gauge.station_id} "
            f"({gauge.distance_km:.1f} km), mean Q={lta['mean_m3s']:.2f} m3/s"
        )

    if result.gauges:
        result.gauges_path = _write_gauges_geojson(out_dir / "gauges.geojson", result.gauges)
        lta_payload = {
            "start": start.isoformat(),
            "end": end.isoformat(),
            "gauges": result.stats()["gauges"],
            "citations": {k: CITATIONS[k] for k in used},
            "retrieved": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        }
        result.lta_path = out_dir / "flows_lta.json"
        result.lta_path.write_text(json.dumps(lta_payload, indent=2), encoding="utf-8")
        summary = result.stats()
        summary["citations"] = {k: CITATIONS[k] for k in used}
        result.summary_path = out_dir / "flows.json"
        result.summary_path.write_text(json.dumps(summary, indent=2), encoding="utf-8")
        if "eccc" in used:
            result.records.append(SourceRecord(
                role="discharge", provider="eccc_hydrometric", title="ECCC hydrometric daily discharge",
                path=str(out_dir), quantity="river discharge", licence="Open Government Licence - Canada",
                citation=CITATIONS["eccc"], urls=[ECCC_DAILY],
                notes=f"last {RECORD_YEARS} complete years",
            ))
        if "usgs" in used:
            result.records.append(SourceRecord(
                role="discharge", provider="usgs_nwis", title="USGS daily discharge",
                path=str(out_dir), quantity="river discharge", licence="USGS public domain",
                citation=CITATIONS["usgs"], urls=[USGS_DV],
                notes=f"last {RECORD_YEARS} complete years",
            ))
        if "kwater" in used:
            result.records.append(SourceRecord(
                role="discharge", provider="kwater", title="K-water hourly discharge (daily mean)",
                path=str(out_dir), quantity="river discharge", licence="K-water public-data files",
                citation=CITATIONS["kwater"],
                urls=[KWATER_STATIONS_PAGE, KWATER_HOURLY_PAGE, KWATER_HOME],
                notes=(
                    "Daily mean of published hourly discharge. The posted file is a short 2025 extract, "
                    "not the full climate window. Only specification-file stations are located."
                ),
            ))
    else:
        log("Flows: no gauges matched")
    return result


def _rough_area_geometry(path: Path) -> tuple[GeoBBox, ogr.Geometry]:
    """Bounding box and polygon of a rough-area GeoJSON written in EPSG:4326."""
    ds = ogr.Open(str(path))
    if ds is None:
        raise ValueError(f"Rough area file not found: '{path}'")
    layer = ds.GetLayer(0)
    feature = layer.GetNextFeature() if layer is not None else None
    geom = feature.GetGeometryRef().Clone() if feature is not None and feature.GetGeometryRef() is not None else None
    if geom is None:
        raise ValueError(f"Rough area file has no polygon: '{path}'")
    minx, maxx, miny, maxy = geom.GetEnvelope()
    return GeoBBox(minx, miny, maxx, maxy), geom


def _inside_area(geom: ogr.Geometry, lon: float, lat: float) -> bool:
    point = ogr.Geometry(ogr.wkbPoint)
    point.AddPoint_2D(lon, lat)
    return geom.Intersects(point)


def list_area_stations(
    project,
    log: Callable[[str], None] = print,
    refresh: bool = False,
    is_canceled: Callable[[], bool] | None = None,
) -> list[dict]:
    """ECCC, USGS, and (in South Korea) K-water stations inside the rough-area polygon."""
    is_canceled = is_canceled or (lambda: False)
    path = Path(project.rough_area_file)
    if not path.is_file():
        raise ValueError("Draw a rough project area before searching for gauging stations.")
    bbox, geom = _rough_area_geometry(path)
    cache = project.downloads_dir
    cache.mkdir(parents=True, exist_ok=True)
    found: list[dict] = []
    seen: set[tuple[str, str]] = set()

    def add(agency: str, stations: list[dict]) -> None:
        for station in stations:
            if is_canceled():
                raise InterruptedError("Run canceled")
            lon, lat = station.get("lon"), station.get("lat")
            sid = str(station.get("id") or "")
            if lon is None or lat is None or not sid:
                continue
            if not _inside_area(geom, float(lon), float(lat)):
                continue
            key = (agency, sid)
            if key in seen:
                continue
            seen.add(key)
            found.append({
                "agency": agency,
                "id": sid,
                "name": station.get("name") or "",
                "lon": float(lon),
                "lat": float(lat),
            })

    try:
        add("eccc", _eccc_stations(bbox, cache, refresh))
    except InterruptedError:
        raise
    except Exception as exc:  # noqa: BLE001
        log(f"WARNING: ECCC station search failed: {exc}")
    try:
        add("usgs", _usgs_sites_bbox(bbox, cache, refresh))
    except InterruptedError:
        raise
    except Exception as exc:  # noqa: BLE001
        log(f"WARNING: USGS station search failed: {exc}")
    if SOUTH_KOREA.intersects(bbox):
        try:
            add("kwater", _kwater_stations(bbox, cache, refresh, is_canceled, log))
        except InterruptedError:
            raise
        except Exception as exc:  # noqa: BLE001
            log(f"WARNING: K-water station search failed: {exc}")
    log(f"Gauging stations inside the rough area: {len(found)}")
    return found


def _write_area_gauges(path: Path, stations: list[dict]) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    features = []
    for station in stations:
        features.append({
            "type": "Feature",
            "geometry": {"type": "Point", "coordinates": [station["lon"], station["lat"]]},
            "properties": {
                "agency": station["agency"],
                "station_id": station["id"],
                "station_name": station.get("name") or "",
                "mean_m3s": station.get("mean_m3s"),
            },
        })
    path.write_text(json.dumps({"type": "FeatureCollection", "features": features}, indent=2), encoding="utf-8")
    return path


def inventory_area_gauges(
    project,
    stations: list[dict],
    *,
    download_daily: bool,
    log: Callable[[str], None] = print,
    refresh: bool = False,
    is_canceled: Callable[[], bool] | None = None,
) -> dict:
    """Write the rough-area station list. Download daily discharge when ``download_daily`` is set.

    ``flows.json`` from the outlet match is left alone.
    """
    is_canceled = is_canceled or (lambda: False)
    start, end = record_window()
    cache = project.downloads_dir
    cache.mkdir(parents=True, exist_ok=True)
    written: list[dict] = []
    warnings: list[str] = []
    with_discharge = 0
    kwater_down = False
    for station in stations:
        if is_canceled():
            raise InterruptedError("Run canceled")
        row = dict(station)
        if download_daily:
            try:
                if station["agency"] == "eccc":
                    daily = _eccc_daily(station["id"], start, end, cache, refresh)
                elif station["agency"] == "kwater":
                    daily = [] if kwater_down else _kwater_daily(
                        station["id"], start, end, cache, refresh, is_canceled,
                    )
                else:
                    daily = _usgs_daily(station["id"], start, end, cache, refresh)
                lta, _, _monthly = _aggregate_q(daily)
                if lta:
                    row["mean_m3s"] = lta.get("mean_m3s")
                    with_discharge += 1
            except InterruptedError:
                raise
            except _KwaterDown as exc:
                if not kwater_down:
                    warnings.append(str(exc))
                    kwater_down = True
            except Exception as exc:  # noqa: BLE001
                warnings.append(f"{station['agency'].upper()} {station['id']}: {exc}")
        written.append(row)
    gauges_path = _write_area_gauges(area_gauges_path(project), written)
    payload = {
        "rough_area_file": project.rough_area_file,
        "station_count": len(written),
        "discharge_downloaded": download_daily,
        "with_discharge": with_discharge,
        "start": start.isoformat(),
        "end": end.isoformat(),
        "gauges": [
            {
                "agency": row["agency"],
                "station_id": row["id"],
                "station_name": row.get("name") or "",
                "lon": row["lon"],
                "lat": row["lat"],
                "mean_m3s": row.get("mean_m3s"),
            }
            for row in written
        ],
        "warnings": warnings,
        "retrieved": datetime.now(timezone.utc).isoformat(timespec="seconds"),
    }
    summary_path = area_flows_path(project)
    summary_path.parent.mkdir(parents=True, exist_ok=True)
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    if download_daily:
        log(f"Rough-area gauges: {with_discharge} of {len(written)} have a discharge record ({gauges_path})")
    else:
        log(f"Rough-area gauges: {len(written)} station location(s) written ({gauges_path})")
    for text in warnings:
        log(f"WARNING: {text}")
    return payload
