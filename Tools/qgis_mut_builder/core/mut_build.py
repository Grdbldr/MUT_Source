"""Generate starter ``3_models/<name>/_build.mut`` and ``_post.mut`` from a built mesh and regional surfaces."""

from __future__ import annotations

import csv
import json
import shutil
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path
from typing import Callable

import numpy as np

from .climate import (
    AVERAGE_ATS_DELTAT_DAYS,
    AVERAGE_ATS_TADJAT,
    AVERAGE_ATS_TMAXAT_DAYS,
    AVERAGE_ATS_TMINAT_DAYS,
    AVERAGE_SPINUP_DAYS,
    NET_RECHARGE_ASC,
    load_climate,
    load_daily_climate,
    load_monthly_climate,
    net_recharge_m_per_d,
    write_climate_forcing_instructions,
    write_constant_arcascii,
    write_precipitation_rts,
)
from .cln_export import (
    cln_files,
    export_cln,
    has_stream_geometry,
    load_stream_paths,
    sample_raster,
    stream_preview_candidates,
)
from .flows import (
    gauge_recharge_m_per_d,
    load_flows,
    m_per_d_to_mm_per_yr,
    mm_per_yr_to_m_per_d,
    resolve_downstream_gauge,
    retrieve_flows,
)
from .initial_conditions import (
    GWF_INITIAL_HEADS_CSV,
    SWF_INITIAL_HEADS_CSV,
    compute_hydro_ic,
    expand_gwf_heads_ncv,
    lake_water_levels_at_nodes,
    stream_mask_from_nchos,
    swf_head_and_depth,
    write_initial_heads_csv,
)
from .flow_control import (
    INSTRUCTIONS_NAME as FLOW_CONTROL_INSTRUCTIONS,
    find_flow_control_structures,
    seasonal_dam_status,
    write_flow_control_instructions,
)
from .lake_obs import (
    INSTRUCTIONS_NAME as LAKE_OBS_INSTRUCTIONS,
    find_lake_level_obs_points,
    write_swf_lake_level_obs_instructions,
)
from .mesh import (
    GB_PATH_MAX,
    Mesh,
    gb_path_too_long,
    SOURCES,
    mesh_outputs,
    model_polygon,
    mut_snippet,
    outlet_node_mask,
    read_gridbuilder,
    write_nchos,
)
from .net import prepare_network
from .project import MeshSpec, ModelSpec, Project, StreamOptions

# Starter material IDs from USERBIN GWF.csv / SWF.csv / CLN.csv
DEFAULT_GWF_MATERIAL = 6  # Borden sand (surficial)
DEFAULT_GWF_BEDROCK_MATERIAL = 21  # Fractured crystalline rock
DEFAULT_SWF_MATERIAL = 4  # Grass
DEFAULT_CLN_MATERIAL = 3  # Channel (rectangular 10 m × 1 m)
CLN_CHANNEL_WIDTH_M = 10.0  # plan width for Channel material 3 (matches DEFAULT_CLN_MATERIAL)
BEDROCK_EXTENSION_M = 200.0  # flat model base = min(surficial base) - this
SURFICIAL_SUBLAYERS = 5  # log-proportional with depth
BEDROCK_SUBLAYERS = 3  # uniform
LOG_SUBLAYER_DECADE = 10.0  # deepest/shallowest proportional thickness (Surficial)
DEFAULT_SMS_SET = 3


def log_proportional_weights(n: int, decade: float = LOG_SUBLAYER_DECADE) -> list[float]:
    """Geometric relative thicknesses (top→bottom) with deepest/shallowest = ``decade``."""
    if n < 1:
        raise ValueError(f"n must be >= 1, got {n}")
    if n == 1:
        return [1.0]
    r = float(decade) ** (1.0 / (n - 1))
    return [r**i for i in range(n)]


def format_proportional_weight(w: float) -> str:
    """Compact decimal for MUT proportional sublayering lines."""
    return f"{w:.6g}"


@dataclass
class BuildMutResult:
    ok: bool = False
    model_dir: Path | None = None
    outputs: dict[str, Path] = field(default_factory=dict)
    warnings: list[str] = field(default_factory=list)


def _rel_to(model_dir: Path, target: Path) -> str:
    """Windows-style relative path from ``model_dir`` to ``target`` (MUT path convention)."""
    rel = Path(os_path_rel(model_dir, target))
    return str(rel).replace("/", "\\")


def os_path_rel(start: Path, target: Path) -> str:
    try:
        return str(target.resolve().relative_to(start.resolve()))
    except ValueError:
        return str(Path(os_relpath(str(target), str(start))))


def os_relpath(path: str, start: str) -> str:
    import os

    return os.path.relpath(path, start)


def read_mesh_xy(xy_csv: Path) -> np.ndarray:
    """Node coordinates in mesh order from ``*_xyCoord.csv``."""
    rows = []
    with open(xy_csv, newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        for row in reader:
            rows.append((float(row["xcoord"]), float(row["ycoord"])))
    if not rows:
        raise ValueError(f"No nodes in {xy_csv}")
    return np.asarray(rows, dtype=float)


def write_elevation_list(path: Path, values: np.ndarray, header: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    lines = [header] + [f"{v:.6f}" for v in values]
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return path


def nchos_paths(project: Project, spec: MeshSpec) -> list[Path]:
    """``.nchos.Stream level k`` then ``.nchos.Streams``, if present."""
    prefix = mesh_outputs(project, spec)["gb_prefix"]
    levels = sorted(prefix.parent.glob(f"{prefix.name}.nchos.Stream level *"), key=lambda p: p.name)
    streams = prefix.with_name(f"{prefix.name}.nchos.Streams")
    out = list(levels)
    if streams.exists():
        out.append(streams)
    return out


def _swf_block(project: Project, spec: MeshSpec) -> str:
    """SWF domain. A refined Grid Builder mesh is used only when that mesh was written."""
    from .swf_refine import swf_mesh_ready

    if swf_mesh_ready(project, spec):
        rel = f"..\\..\\2_mesh\\{spec.slug}_swf\\{spec.slug}_swf"
        elev = "SWF_GroundElevation.list"
        mesh_lines = [
            "    swf mesh from gb",
            f"    {rel}",
        ]
    else:
        elev = "GroundElevation.list"
        mesh_lines = []
    lines = [
        "    generate swf domain",
        *mesh_lines,
        "        top elevation",
        "            elevation from list file",
        f"            {elev}",
        "        end top elevation",
        "    end generate swf domain",
    ]
    return "\n".join(lines)


def _mesh_block(project: Project, spec: MeshSpec) -> str:
    """Mesh load instructions (no stream comments - those are handled separately)."""
    rel = f"..\\..\\2_mesh\\{spec.slug}\\{spec.slug}"
    return (
        f"! Delaunay mesh '{spec.name}' from MUT Model Builder; path assumes this folder is\n"
        f"! two levels below {project.output_path} (edit otherwise; MUT reads at most {GB_PATH_MAX} characters).\n"
        "nodal control volumes\n"
        "2d mesh from gb\n"
        f"{rel}\n"
    )


def _cln_block(
    project: Project,
    spec: MeshSpec,
    model_dir: Path,
    *,
    include_streams: bool = True,
    wells: list | None = None,
) -> str:
    from .wells import load_wells, well_xyz_paths

    files: list[Path] = []
    if include_streams:
        files = cln_files(project, spec)
        if not files:
            primary = Path(spec.cln_xyz_file) if spec.cln_xyz_file else None
            files = [primary] if primary and primary.exists() else []
    well_rows = wells if wells is not None else load_wells(project)
    well_files = well_xyz_paths(project) if well_rows else []
    if not files and not well_files:
        return ""
    # One generate cln domain (MUT resets the domain each time that block is entered).
    # Each xyz list is its own zone, streams first, then one zone per water well.
    lines = ["! CLN: streams (when requested) and vertical water wells"]
    entries: list[tuple[str, Path]] = []
    for i, path in enumerate(files, start=1):
        stem = f"Streams_CLN_{i}" if len(files) > 1 else "Streams_CLN"
        entries.append((stem, path))
    for i, path in enumerate(well_files, start=1):
        entries.append((f"Well_CLN_{i}", path))
    for stem, path in entries:
        lines += [
            "",
            "cln mesh intersection",
            _rel_to(model_dir, path),
            f"{stem}_split.dat",
        ]
    lines += ["", "generate cln domain"]
    for stem, _path in entries:
        lines += [
            "    cln from xyz list",
            f"    {stem}_split.xyzList",
        ]
    lines += [
        "end generate cln domain",
        "",
        "cln materials database",
        "CLN.csv",
        "",
        "active domain",
        "cln",
        "    clear chosen zones",
        "    choose all zones",
        "    ! Channel 10 m × 1 m (wells included; edit the material if a pipe diameter is required)",
        "    chosen zones use cln material number",
        f"    {DEFAULT_CLN_MATERIAL}",
    ]
    n_stream = len(files)
    for i, well in enumerate(well_rows, start=1):
        if i > len(well_files):
            break
        zone = n_stream + i
        rate = float(getattr(well, "rate_m3d", 0.0))
        lines += [
            "",
            "    clear chosen zones",
            "    choose zone number",
            f"    {zone}",
            "    clear chosen cells",
            "    choose cells by chosen zones",
            f"    ! {getattr(well, 'name', f'Well {i}')}",
            "    cln well",
            f"    {rate:.8g}",
        ]
    return "\n".join(lines) + "\n"


def _observation_block(project: Project, model_dir: Path, *, include_swf: bool, include_cln: bool) -> str:
    """``observation points from csv file`` for each domain the user saved."""
    from .observations import load_observations

    saved = load_observations(project)
    if saved is None:
        return ""
    rel = _rel_to(model_dir, saved.csv)
    lines = ["! --- observation points ---"]
    for domain in saved.domains:
        if domain == "swf" and not include_swf:
            continue
        if domain == "cln" and not include_cln:
            continue
        lines += [
            "active domain",
            domain,
            "    observation points from csv file",
            f"    {rel}",
        ]
    if len(lines) == 1:
        return ""
    return "\n".join(lines) + "\n"


def _nchos_block(project: Project, spec: MeshSpec, model_dir: Path) -> str:
    files = nchos_paths(project, spec)
    if not files:
        return ""
    lines = [
        "! Stream nodes on the template mesh (SWF / tmplt only; not layered GWF)",
        "active domain",
        "swf",
        "    clear chosen cells",
    ]
    for path in files:
        lines.append("    choose cells from gb nodes")
        lines.append(f"    {_rel_to(model_dir, path)}")
    return "\n".join(lines) + "\n"


def _nchos_node_count(path: Path) -> int | None:
    """Number of node flags in a Fortran-unformatted ``.nchos`` file, or None if it cannot be read."""
    import struct

    try:
        data = path.read_bytes()
    except OSError:
        return None
    if len(data) < 12:
        return None
    (n_header,) = struct.unpack_from("<i", data, 0)
    pos = 8 + n_header
    if n_header < 0 or pos + 4 > len(data):
        return None
    (n_flags,) = struct.unpack_from("<i", data, pos)
    if n_flags < 0 or n_flags % 4:
        return None
    return n_flags // 4


def _outlet_target_mesh(
    project: Project, spec: MeshSpec, log: Callable[[str], None]
) -> tuple[np.ndarray, np.ndarray, Path] | None:
    """``(xy, 0-based triangles, Grid Builder prefix)`` for the mesh the SWF domain is numbered by.

    A refined ``2_mesh/<slug>_swf`` mesh is used when it has been written. Otherwise the template
    mesh CSVs are used. Ranked stream paths are mapped onto this mesh even when its ``stream_level``
    column is all zeros.
    """
    from .stream_map import load_mesh_from_csvs
    from .swf_refine import swf_mesh_prefix, swf_mesh_ready

    if swf_mesh_ready(project, spec):
        prefix = swf_mesh_prefix(project, spec)
        try:
            xy, tris, _zones = read_gridbuilder(prefix)
        except (OSError, ValueError) as exc:
            log(f"  WARNING: could not read SWF mesh for Outlet .nchos: {exc}")
            return None
        xy = np.array(xy, dtype=np.float64, copy=True)
        tris = np.array(tris, dtype=np.int64) - 1
        return xy, tris, prefix

    outs = mesh_outputs(project, spec)
    xy_csv, id_csv = outs["xy_csv"], outs["idnode_csv"]
    if not xy_csv.exists() or not id_csv.exists():
        return None
    try:
        mesh = load_mesh_from_csvs(xy_csv, id_csv)
    except (OSError, ValueError) as exc:
        log(f"  WARNING: could not rebuild outlet .nchos from mesh CSVs: {exc}")
        return None
    if mesh.triangles is None:
        return None
    return mesh.xy, mesh.triangles, outs["gb_prefix"]


def _ensure_outlet_nchos(project: Project, spec: MeshSpec, log: Callable[[str], None] = print) -> Path | None:
    """Write or refresh ``.nchos.Outlet`` (downstream level-1 ends on the mesh boundary).

    The file has one flag per node of the mesh the SWF domain uses (the refined SWF mesh when that
    exists, otherwise the template mesh). Ranked stream paths are rematched onto that mesh, including
    when the template CSV ``stream_level`` column is all zeros. Outlets are the downstream ends of
    level-1 chains on the outer boundary, not every level-1 node. Returns the path when at least one
    outlet node is flagged.
    """
    from .stream_map import map_paths_to_levels

    loaded = _outlet_target_mesh(project, spec, log)
    if loaded is None:
        return None
    xy, tris, prefix = loaded
    n = len(xy)
    outlet_path = prefix.with_name(f"{prefix.name}.nchos.Outlet")

    outlet_indices: list[int] | None = None
    levels: np.ndarray | None = None
    try:
        paths = load_stream_paths(project, spec)
    except (OSError, ValueError, RuntimeError) as exc:
        log(f"  WARNING: could not load stream paths for Outlet refresh: {exc}")
        paths = []
    if paths and tris is not None and len(tris):
        ds = (spec.streams.spacing_m if spec.streams else 0.0) or spec.boundary_spacing_m
        try:
            levels, _warns, outlet_indices = map_paths_to_levels(paths, xy, tris, ds)
        except (OSError, ValueError, RuntimeError) as exc:
            log(f"  WARNING: could not remap streams for Outlet refresh: {exc}")
            outlet_indices = None

    if outlet_indices is None:
        # No path rematch — keep a previously written Outlet of the right length rather than
        # inventing all boundary∩level-1 nodes or a Stream level file.
        if outlet_path.exists() and _nchos_node_count(outlet_path) == n:
            log(f"  Keeping existing Outlet .nchos (stream-path rematch unavailable): {outlet_path.name}")
            return outlet_path
        if outlet_path.exists():
            outlet_path.unlink()
        log("  WARNING: no stream paths to locate critical-depth Outlet nodes")
        return None

    target = Mesh(
        xy=xy,
        fixed=np.ones(n, dtype=bool),
        source=np.full(n, SOURCES.index("interior"), dtype=np.int8),
        triangles=np.ascontiguousarray(tris, dtype=np.int64),
        level=np.asarray(levels, dtype=np.int8),
    )
    mask = outlet_node_mask(target, outlet_indices=outlet_indices)
    if not mask.any():
        if outlet_path.exists():
            outlet_path.unlink()
        log("  WARNING: no downstream level-1 outlet on the mesh boundary for critical-depth Outlet")
        return None
    write_nchos(outlet_path, "Outlet", mask)
    log(f"  Outlet .nchos: {int(mask.sum())} downstream level-1 node(s) on boundary -> {outlet_path.name}")
    return outlet_path


def _stream_mask_on_mesh(project: Project, spec: MeshSpec, xy: np.ndarray, tris: np.ndarray | None) -> np.ndarray:
    """Nodes on ranked streams, mapped onto ``xy`` (0-based ``tris``). Empty if paths cannot be loaded."""
    from .stream_map import map_paths_to_levels

    mask = np.zeros(len(xy), dtype=bool)
    try:
        paths = load_stream_paths(project, spec)
    except (OSError, ValueError, RuntimeError):
        return mask
    if not paths or tris is None or len(tris) == 0:
        return mask
    ds = (spec.streams.spacing_m if spec.streams else 0.0) or spec.boundary_spacing_m
    try:
        levels, _warns, _outlets = map_paths_to_levels(paths, xy, tris, ds)
    except (OSError, ValueError, RuntimeError):
        return mask
    return np.asarray(levels) > 0


def _swf_critical_depth_lines(outlet_rel: str) -> list[str]:
    """Critical-depth SWBC on the level-1 outlet, indented as instructions inside ``_build.mut``."""
    return [
        "    active domain",
        "    swf",
        "        clear chosen cells",
        "        choose cells from gb nodes",
        f"        {outlet_rel}",
        "        swbc zone name",
        "        Outlet",
        "        swf critical depth",
        "",
    ]


def _outlet_nchos(project: Project, spec: MeshSpec, log: Callable[[str], None] = print) -> Path | None:
    """``.nchos.Outlet`` (downstream level-1 ends on boundary) for critical-depth SWBC; never Stream level 1."""
    path = _ensure_outlet_nchos(project, spec, log=log)
    if path is not None and "Stream level" in path.name:
        raise RuntimeError(
            f"Internal error: critical-depth outlet resolved to Stream level file {path.name}"
        )
    return path


def _mesh_area_m2(project: Project, spec: MeshSpec) -> float:
    """Mesh plan area from ``mesh.json`` (triangle total), else boundary area."""
    summary = mesh_outputs(project, spec)["summary"]
    if summary.exists():
        data = json.loads(summary.read_text(encoding="utf-8"))
        stats = data.get("stats") or {}
        for key in ("final", "smoothed", "initial"):
            block = stats.get(key) or {}
            area = (block.get("area_m2") or {}).get("total")
            if area and float(area) > 0:
                return float(area)
        bnd = stats.get("boundary") or {}
        if bnd.get("area_km2"):
            return float(bnd["area_km2"]) * 1.0e6
    return 0.0


def _xyz_polyline_length_m(path: Path) -> float:
    """Sum segment lengths from an ``ID X Y Z`` XYZ list."""
    coords: list[tuple[float, float]] = []
    for line in path.read_text(encoding="utf-8").splitlines():
        parts = line.split()
        if len(parts) < 4:
            continue
        try:
            coords.append((float(parts[1]), float(parts[2])))
        except ValueError:
            continue
    if len(coords) < 2:
        return 0.0
    xy = np.asarray(coords, dtype=float)
    return float(np.hypot(*np.diff(xy, axis=0).T).sum())


def _stream_length_m(project: Project, spec: MeshSpec) -> float:
    """Total ranked-stream length (m) for CLN footprint accounting."""
    try:
        paths = load_stream_paths(project, spec)
        if paths:
            return float(sum(p.length_m for p in paths))
    except (FileNotFoundError, ValueError, OSError):
        pass
    total = 0.0
    for xyz in cln_files(project, spec):
        total += _xyz_polyline_length_m(xyz)
    return total


def _cln_area_m2(project: Project, spec: MeshSpec) -> float:
    """Plan channel area = Channel width × stream length."""
    return CLN_CHANNEL_WIDTH_M * _stream_length_m(project, spec)


def gauge_uniform_recharge(project: Project, spec: MeshSpec) -> dict | None:
    """Downstream-gauge uniform recharge, or ``None`` when discharge or area is missing.

    Rate is mean Q (m3/s) * 86400 / mesh area (m2). The gauge is the positive-discharge
    station at the current level-1 outlet (a short K-water overlap counts). A saved
    project-location gauge with no positive discharge does not disable this when a
    rough-area gauge at the stream outlet has a positive mean.
    """
    gauge = resolve_downstream_gauge(project)
    area = _mesh_area_m2(project, spec)
    if gauge is None or area <= 0.0:
        return None
    q = float((gauge.get("lta") or {})["mean_m3s"])
    rate = gauge_recharge_m_per_d(q, area)
    return {
        "gauge": gauge,
        "area_m2": area,
        "q_m3s": q,
        "rate_m_per_d": rate,
        "rate_mm_per_yr": m_per_d_to_mm_per_yr(rate),
    }


def _oc_times(monthly: list[dict], mode: str, *, spinup_days: float | None = None) -> list[str]:
    if mode in ("average", "gauge", "specified"):
        from .climate import average_oc_times

        return average_oc_times(spinup_days)
    if not monthly:
        return ["1.0"]
    # Cumulative month-end times; keep at most 24 print times (every Nth month)
    ends = []
    t = 0.0
    for row in monthly:
        t += float(row["days"])
        ends.append(t)
    if len(ends) <= 24:
        return [f"{x:.1f}" for x in ends]
    step = max(1, len(ends) // 24)
    chosen = ends[step - 1 :: step]
    if ends[-1] not in chosen:
        chosen.append(ends[-1])
    return [f"{x:.1f}" for x in chosen[:24]]


def _copy_observed_flows(project: Project, model_dir: Path) -> list[str]:
    """Copy outlet Q CSVs into the model folder; return comment lines for _build.mut."""
    flows = load_flows(project)
    if not flows:
        return []
    notes = []
    for g in flows.get("gauges") or []:
        sid = str(g.get("station_id", "unknown")).replace("/", "_")
        for key, suffix in (("daily", "daily"), ("monthly", "monthly")):
            src = g.get(key)
            if not src or not Path(src).exists():
                continue
            dest = model_dir / f"ObservedOutletQ_{sid}_{suffix}.csv"
            shutil.copy2(src, dest)
        lta = g.get("lta") or {}
        notes.append(
            f"Observed outlet Q: {g.get('agency', '').upper()} {g.get('station_id')} "
            f"({g.get('station_name', '')}), mean {lta.get('mean_m3s', float('nan')):.2f} m3/s "
            f"({lta.get('from', '')} to {lta.get('to', '')}); see ObservedOutletQ_{sid}_*.csv "
            f"(compare to SWBC Outlet, do not prescribe as a well)"
        )
    return notes


def write_build_mut(
    project: Project,
    spec: MeshSpec,
    model: ModelSpec,
    model_dir: Path,
    *,
    has_bedrock: bool,
    model_base_m: float,
    include_swf: bool,
    include_cln: bool,
    include_nchos: bool,
    climate_mode: str = "none",
    oc_times: list[str] | None = None,
    lake_level_obs: bool = False,
    flow_control_structures: bool = False,
    initial_heads: str = "surface",
    outlet_rel: str | None = None,
    restart_domains: list | None = None,
    restart_source: Path | str | None = None,
) -> str:
    min_thik = project.options.min_thickness_m
    surf_w = log_proportional_weights(SURFICIAL_SUBLAYERS)
    desc = project.description.strip() or "(no description)"
    header = (
        f"! {project.name} - auto-generated by MUT Model Builder\n"
        f"! {desc}\n"
        f"! Mesh: {spec.name} (stream_mode={spec.stream_mode})\n"
        f"! Generated {datetime.now().isoformat(timespec='seconds')}\n"
        "build modflow usg\n"
        "\n"
        "    units of length\n"
        f"    {project.length_units}\n"
        "\n"
        "    units of time\n"
        f"    {project.time_units}\n"
        "\n"
    )
    body = ["    ! --- template mesh ---"]
    for line in _mesh_block(project, spec).splitlines():
        body.append(f"    {line}" if line else "")

    if include_swf:
        body += [
            "",
            "    ! --- SWF at ground surface ---",
            _swf_block(project, spec),
        ]

    body += [
        "",
        "    ! --- GWF: Surficial (5 log-proportional) + Bedrock (3 uniform) ---",
        f"    ! Model base elevation constant = min(surficial base) - {BEDROCK_EXTENSION_M:g} m",
        f"    !   -> {model_base_m:.6f} m",
        "    generate layered gwf domain",
        "        top elevation",
        "            elevation from list file",
        "            GroundElevation.list",
        "        end top elevation",
        "",
        "        new layer",
        "            layer name",
        "            Surficial",
        "            proportional sublayering",
        f"            {SURFICIAL_SUBLAYERS}",
    ]
    body += [f"            {format_proportional_weight(w)}" for w in surf_w]
    if has_bedrock:
        body += [
            "            elevation from list file",
            "            BedrockElevation.list",
        ]
    else:
        body += [
            "            ! No bedrock_bottom.tif; offset from ground by min thickness",
            "            elevation from list file",
            "            GroundElevation.list",
            "            offset base",
            f"            {-min_thik}",
        ]
    body += [
        "            minimum layer thickness",
        f"            {min_thik}",
        "        end new layer",
        "",
        "        new layer",
        "            layer name",
            "            Bedrock",
        "            uniform sublayering",
        f"            {BEDROCK_SUBLAYERS}",
        "            elevation constant",
        f"            {model_base_m:.6f}",
        "        end new layer",
        "    end generate layered gwf domain",
        "",
        "    gwf materials database",
        "    GWF.csv",
        "",
        "    active domain",
        "    gwf",
        "        clear chosen zones",
        "        choose zone number",
        "        1",
        "        clear chosen cells",
        "        choose cells by chosen zones",
        "        ! Borden sand",
        "        chosen cells use gwf material number",
        f"        {DEFAULT_GWF_MATERIAL}",
        "",
        "        clear chosen zones",
        "        choose zone number",
        "        2",
        "        clear chosen cells",
        "        choose cells by chosen zones",
        "        ! Fractured crystalline rock",
        "        chosen cells use gwf material number",
        f"        {DEFAULT_GWF_BEDROCK_MATERIAL}",
    ]

    if include_swf:
        body += [
            "",
            "    swf materials database",
            "    SWF.csv",
            "",
            "    active domain",
            "    swf",
            "        clear chosen zones",
            "        choose zone number",
            "        1",
            "        ! Grass",
            "        chosen zones use swf material number",
            f"        {DEFAULT_SWF_MATERIAL}",
        ]
        if include_nchos and nchos_paths(project, spec):
            body.append("")
            for line in _nchos_block(project, spec, model_dir).splitlines():
                body.append(f"    {line}" if line else "")
        if lake_level_obs:
            body += [
                "",
                "    ! --- lake level observation points ---",
                f"    include {LAKE_OBS_INSTRUCTIONS}",
            ]
        if flow_control_structures:
            body += [
                "",
                "    ! --- flow control structures (dam DRT) ---",
                f"    include {FLOW_CONTROL_INSTRUCTIONS}",
            ]

    from .wells import load_wells

    well_rows = load_wells(project)
    wrote_cln = False
    if include_cln or well_rows:
        cln_block = _cln_block(
            project, spec, model_dir, include_streams=include_cln, wells=well_rows
        )
        wrote_cln = bool(cln_block.strip())
        body.append("")
        for line in cln_block.splitlines():
            body.append(f"    {line}" if line else "")

    obs = _observation_block(project, model_dir, include_swf=include_swf, include_cln=include_cln or bool(well_rows))
    if obs:
        body.append("")
        for line in obs.splitlines():
            body.append(f"    {line}" if line else "")

    if initial_heads == "hydro":
        body += [
            "",
            "    ! --- initial conditions (drain-anchored water table; lake/stream SWF) ---",
            "    active domain",
            "    gwf",
            "        initial head from csv file",
            f"        {GWF_INITIAL_HEADS_CSV}",
        ]
        if include_swf:
            body += [
                "",
                "    active domain",
                "    swf",
                "        choose all cells",
                "        initial head from csv file",
                f"        {SWF_INITIAL_HEADS_CSV}",
            ]
    elif initial_heads == "restart":
        from .restart_heads import restart_instructions

        if not restart_domains or not restart_source:
            raise ValueError(
                "Starting heads from another run need a source model and at least one domain."
            )
        block = restart_instructions(restart_domains, Path(restart_source)).rstrip("\n")
        body.append("")
        body.extend(block.splitlines())
    else:
        body += [
            "",
            "    ! --- initial conditions (legacy: land surface / thin film) ---",
            "    active domain",
            "    gwf",
            "        gwf initial head equals surface elevation",
        ]
        if wrote_cln:
            body += [
                "",
                "    active domain",
                "    cln",
                "        cln initial head equals nearest gwf cell",
            ]
        if include_swf:
            body += [
                "",
                "    active domain",
                "    swf",
                "        choose all cells",
                "        swf initial depth",
                "        1.0d-4",
            ]
    if climate_mode in ("average", "transient", "gauge", "specified"):
        if climate_mode == "average":
            climate_note = "P-ET -> CLN GSTR then SWF RCH; TR spin-up (no GWF EVT)"
        elif climate_mode == "transient":
            climate_note = "P -> SWF RCH, PET -> GWF EVT"
        elif climate_mode == "gauge":
            climate_note = "downstream gauge Q/area -> uniform recharge; TR spin-up"
        else:
            climate_note = "specified uniform recharge; TR spin-up"
        body += [
            "",
            f"    ! --- climate condition ({climate_note}) ---",
            "    include ClimateForcing.instructions",
            "",
        ]
    else:
        body += [
            "",
            "    ! --- stress period ---",
            "    stress period",
            "        type",
            "        SS",
            "        duration",
            "        1.0",
            "    end stress period",
            "",
        ]
        if include_swf and outlet_rel:
            body += _swf_critical_depth_lines(outlet_rel)

    times = oc_times or ["1.0"]
    body += [
        "    generate output control file",
    ]
    for t in times:
        body.append(f"        {t}")
    body += [
        "    end generate output control file",
        "",
        "    sms database",
        "    SMS.csv",
        "    sms parameter set number",
        f"    {DEFAULT_SMS_SET}",
        "",
        "end build modflow usg",
        "",
    ]
    return header + "\n".join(body)


def write_post_mut(project: Project, model: ModelSpec, *, prefix: str = "modflow") -> str:
    """Default ``_post.mut``: post-process the USG run written by ``_build.mut`` (prefix ``modflow``)."""
    desc = project.description.strip() or "(no description)"
    return (
        f"! {project.name} / {model.name} - auto-generated by MUT Model Builder\n"
        f"! {desc}\n"
        f"! Run after usgs_1: mut _post\n"
        f"! Generated {datetime.now().isoformat(timespec='seconds')}\n"
        "postprocess existing modflow model\n"
        f"    {prefix}\n"
    )


def build_mut_project(
    project: Project,
    spec: MeshSpec,
    model: ModelSpec,
    log: Callable[[str], None] = print,
    progress: Callable[[float], None] | None = None,
    is_canceled: Callable[[], bool] | None = None,
) -> BuildMutResult:
    """Sample elevations, write list files, ``_build.mut`` and ``_post.mut``, record ``ModelSpec`` on the project."""
    progress = progress or (lambda pct: None)
    result = BuildMutResult()
    outs = mesh_outputs(project, spec)
    grd = outs["folder"] / f"{spec.slug}.grd"
    if not grd.exists():
        raise FileNotFoundError(f"Mesh '{spec.name}' is not built ({outs['folder']})")
    levels = list(range(1, int(spec.streams.levels) + 1)) if spec.streams is not None else []
    too_long = gb_path_too_long(spec.slug, levels)
    if too_long:
        raise ValueError(too_long)

    xy_csv = outs["xy_csv"]
    if not xy_csv.exists():
        raise FileNotFoundError(f"Mesh node CSV not found: {xy_csv}")
    ground = project.surfaces_dir / "ground_top.tif"
    if not ground.exists():
        raise FileNotFoundError(f"Regional ground surface not found: {ground}")
    bedrock = project.surfaces_dir / "bedrock_bottom.tif"
    has_bedrock = bedrock.exists()

    include_swf = model.include_swf
    include_nchos = model.include_stream_nchos and bool(nchos_paths(project, spec))
    if include_nchos and not include_swf:
        result.warnings.append("Stream .nchos selections need the SWF domain; enabling SWF")
        include_swf = True

    # CLN: only when requested. Do not auto-export from stream preview for SWF-mapped/embedded meshes.
    want_cln = model.include_cln
    swf_streams = spec.stream_mode in ("embedded", "mapped")
    have_cln = bool(cln_files(project, spec)) or bool(spec.cln_xyz_file) or spec.stream_mode == "cln"
    if want_cln and not have_cln and not swf_streams and has_stream_geometry(project, spec):
        log("  No Streams_CLN.xyzList on this mesh yet; exporting CLN from ranked streams ...")
        if spec.streams is None:
            spec.streams = StreamOptions()
        cln_result = export_cln(project, spec, log=log)
        if not cln_result.ok:
            raise RuntimeError("CLN export from stream preview failed")
        # reload mesh metadata after export_cln saved project.yaml
        refreshed = project.get_mesh(spec.name)
        if refreshed is not None:
            spec = refreshed
        have_cln = True
        result.warnings.append("Exported Streams_CLN.xyzList from project stream preview during build")
    elif want_cln and not have_cln:
        previews = stream_preview_candidates(project, spec)
        hint = f" (found preview: {previews[0].name})" if previews else ""
        result.warnings.append(
            "Include CLN was requested but no Streams_CLN.xyzList was found"
            + hint
            + "; run Add streams... → Find streams, then Attach streams as CLN"
        )
    include_cln = want_cln and have_cln

    model_dir = project.model_dir(model)
    model_dir.mkdir(parents=True, exist_ok=True)
    log(f"Build MUT project '{model.name}' in {model_dir}")
    log(f"  Mesh: {spec.name} (stream_mode={spec.stream_mode})")
    progress(10)

    xy = read_mesh_xy(xy_csv)
    swf_xy = None
    swf_tris = None
    z_swf = None
    log(f"  Sampling ground at {len(xy):,} mesh nodes ...")
    z_ground = sample_raster(ground, xy)
    filled = int(np.isnan(z_ground).sum())
    if filled:
        # nearest-neighbour fill from finite samples
        finite = np.isfinite(z_ground)
        if not finite.any():
            raise ValueError(f"No ground elevations sampled from {ground}")
        from scipy.spatial import cKDTree

        tree = cKDTree(xy[finite])
        _, idx = tree.query(xy[~finite], k=1)
        z_ground[~finite] = z_ground[finite][idx]
        result.warnings.append(f"Filled {filled} ground elevation(s) from nearest nodes")
    from .manual_dams import apply_manual_crest_elevations

    dam_h = float(getattr(spec, "swf_dam_cell_m", 20.0) or 20.0)
    n_crest = apply_manual_crest_elevations(
        project,
        xy,
        z_ground,
        spacing_m=max(dam_h * 0.5, 10.0),
        log=log,
    )
    if n_crest:
        log(f"  Applied manual dam crest elevations at {n_crest:,} mesh node(s)")
    write_elevation_list(model_dir / "GroundElevation.list", z_ground, "Ground elevation (m)")
    if include_swf:
        from .mesh import read_gridbuilder
        from .swf_refine import swf_mesh_prefix, swf_mesh_ready

        if getattr(spec, "coincident_surface", False):
            log("  SWF uses the ground surface mesh (same nodes as GWF)")
        elif swf_mesh_ready(project, spec):
            swf_xy, swf_tris, _swf_zones = read_gridbuilder(swf_mesh_prefix(project, spec))
            swf_xy = np.array(swf_xy, copy=True)
            swf_tris = np.array(swf_tris, dtype=np.int64) - 1
            log(f"  Sampling ground at {len(swf_xy):,} SWF nodes ...")
            z_swf = sample_raster(ground, swf_xy)
            missing = np.isnan(z_swf)
            if missing.any():
                finite = np.isfinite(z_swf)
                if not finite.any():
                    raise ValueError("No ground elevations sampled on the SWF mesh")
                from scipy.spatial import cKDTree

                tree = cKDTree(swf_xy[finite])
                _, idx = tree.query(swf_xy[~finite], k=1)
                z_swf[~finite] = z_swf[finite][idx]
                result.warnings.append(f"Filled {int(missing.sum())} SWF ground elevation(s) from nearest nodes")
            n_swf_crest = apply_manual_crest_elevations(
                project,
                swf_xy,
                z_swf,
                spacing_m=max(dam_h * 0.5, 10.0),
                save=False,
                log=log,
            )
            if n_swf_crest:
                log(f"  Applied manual dam crest elevations at {n_swf_crest:,} SWF node(s)")
            write_elevation_list(model_dir / "SWF_GroundElevation.list", z_swf, "SWF ground elevation (m)")
    progress(40)

    min_thik = project.options.min_thickness_m
    if has_bedrock:
        log(f"  Sampling bedrock at {len(xy):,} mesh nodes ...")
        z_bed = sample_raster(bedrock, xy)
        bad = np.isnan(z_bed)
        if bad.any():
            z_bed[bad] = z_ground[bad] - min_thik
            result.warnings.append(f"Filled {int(bad.sum())} bedrock value(s) as ground - min thickness")
        # enforce bottom <= top - min thickness
        too_thick = z_bed > z_ground - min_thik
        if too_thick.any():
            z_bed[too_thick] = z_ground[too_thick] - min_thik
            result.warnings.append(f"Enforced minimum thickness at {int(too_thick.sum())} node(s)")
        write_elevation_list(model_dir / "BedrockElevation.list", z_bed, "Bedrock elevation (m)")
        z_surf_base_min = float(np.min(z_bed))
    else:
        result.warnings.append(
            "No bedrock_bottom.tif; Surficial uses offset base from ground; "
            "Bedrock still extends below"
        )
        z_surf_base_min = float(np.min(z_ground)) - min_thik
    model_base_m = z_surf_base_min - BEDROCK_EXTENSION_M
    log(
        f"  Model base elevation constant = {model_base_m:.3f} m "
        f"(min surficial base {z_surf_base_min:.3f} - {BEDROCK_EXTENSION_M:g} m); "
        f"Surficial {SURFICIAL_SUBLAYERS} log-proportional + Bedrock {BEDROCK_SUBLAYERS} uniform sublayers"
    )
    progress(60)

    climate_mode = model.climate
    climate_summary = load_climate(project)
    monthly = load_monthly_climate(project)
    daily = load_daily_climate(project)
    if climate_mode in ("average", "transient") and (not climate_summary or (climate_mode == "transient" and not monthly)):
        result.warnings.append(
            f"Climate mode '{climate_mode}' requested but 1_data/climate/ is missing or incomplete; "
            "using a steady SS stub without climate forcing"
        )
        climate_mode = "none"
    if climate_mode == "average" and not (climate_summary or {}).get("lta"):
        result.warnings.append("No long-term average climate; using SS stub")
        climate_mode = "none"

    # Refresh outlet gauges once streams exist on the mesh (regional run may have used the project location only).
    if not project.options.include_climate and climate_mode in ("average", "transient", "gauge"):
        result.warnings.append(
            "Climate is not included. Downloaded climate and outlet flows stay on disk and are not used."
        )
        climate_mode = "none"
    if project.options.include_climate and project.options.climate_retrieval:
        try:
            prepare_network()
            log("  Refreshing outlet river-flow gauges ...")
            retrieve_flows(project, log=log)
        except Exception as exc:  # noqa: BLE001
            result.warnings.append(f"Outlet flow refresh failed: {exc}")

    observed_notes = _copy_observed_flows(project, model_dir)
    outlet = _outlet_nchos(project, spec, log=log) if include_swf else None
    outlet_rel = _rel_to(model_dir, outlet) if outlet is not None else None
    if include_swf:
        if outlet_rel:
            log(f"  Critical-depth SWBC Outlet file: {outlet_rel}")
        else:
            result.warnings.append(
                "No .nchos.Outlet for critical-depth SWBC (need level-1 stream ends on the mesh "
                "boundary). SWF critical depth is omitted — not Stream level 1."
            )
    want_flow_control = bool(model.flow_control_structures) and project.options.include_dams
    flow_structures: list = []
    if include_swf and want_flow_control:
        node_xy = swf_xy if swf_xy is not None else xy
        node_z = z_swf if z_swf is not None else z_ground
        flow_structures, fcs_warns = find_flow_control_structures(
            project, spec, xy=node_xy, z_ground=node_z
        )
        for warning in fcs_warns:
            result.warnings.append(warning)
        if climate_mode == "transient":
            for structure in flow_structures:
                if seasonal_dam_status(structure) == "incomplete":
                    result.warnings.append(
                        f"{structure.dam_name} has winter and summer levels but not both date windows; "
                        "the drain stays at the winter level"
                    )

    oc_times = ["1.0"]
    if climate_mode in ("average", "transient", "gauge", "specified"):
        lta = (climate_summary or {}).get("lta") or {}
        net_asc_rel = None
        a_mesh = None
        a_cln = None
        net_rate = None
        swf_rate = None
        spinup_days = None
        spinup_detail = None
        uniform_rate = None
        rate_notes: list[str] = []
        if climate_mode == "average":
            net_rate, clamped = net_recharge_m_per_d(lta)
            if clamped:
                result.warnings.append(
                    f"LTA PET exceeds P; net recharge clamped to 0 "
                    f"(P={lta.get('P_m_per_d', 0):.6g}, PET={lta.get('PET_m_per_d', 0):.6g} m/d)"
                )
            a_mesh = _mesh_area_m2(project, spec)
            a_cln = _cln_area_m2(project, spec) if include_cln else 0.0
            use_cln_partition = bool(include_cln and a_cln > 0 and a_mesh > 0)
            if include_cln and a_cln <= 0:
                result.warnings.append("CLN included but stream length is zero; precip goes to SWF only")
            if a_mesh <= 0:
                result.warnings.append(
                    "Mesh area unavailable; SWF RCH uses full net rate (CLN precip omitted to avoid double-count)"
                )
                swf_rate = net_rate
                a_cln = 0.0
            elif use_cln_partition:
                if a_cln >= a_mesh:
                    result.warnings.append(
                        f"CLN footprint ({a_cln:.0f} m2) >= mesh area ({a_mesh:.0f} m2); "
                        "SWF RCH set to 0, all net precip on CLN"
                    )
                    swf_rate = 0.0
                else:
                    swf_rate = net_rate * (a_mesh - a_cln) / a_mesh
            else:
                swf_rate = net_rate
                a_cln = 0.0
            if use_cln_partition:
                xmin, ymin = float(xy[:, 0].min()), float(xy[:, 1].min())
                xmax, ymax = float(xy[:, 0].max()), float(xy[:, 1].max())
                asc_path = write_constant_arcascii(
                    model_dir / NET_RECHARGE_ASC,
                    xmin=xmin,
                    ymin=ymin,
                    xmax=xmax,
                    ymax=ymax,
                    value=net_rate,
                )
                result.outputs["net_recharge_asc"] = asc_path
                net_asc_rel = NET_RECHARGE_ASC
                log(
                    f"  Net P-ET={net_rate:.6g} m/d; A_mesh={a_mesh:.3g} m2; "
                    f"A_cln={a_cln:.3g} m2; SWF_RCH={swf_rate:.6g} m/d"
                )
            else:
                log(f"  Net P-ET={net_rate:.6g} m/d -> SWF RCH (no CLN partition)")
            spinup_days = AVERAGE_SPINUP_DAYS
            spinup_detail = None
            log(
                f"  TR spin-up duration={spinup_days:.6g} d "
                f"(fixed; deltat={AVERAGE_ATS_DELTAT_DAYS:.0e} d, tminat={AVERAGE_ATS_TMINAT_DAYS:.0e} d, "
                f"tmaxat={AVERAGE_ATS_TMAXAT_DAYS:.0e} d, tadjat={AVERAGE_ATS_TADJAT}; SMS set {DEFAULT_SMS_SET})"
            )
        elif climate_mode == "gauge":
            info = gauge_uniform_recharge(project, spec)
            if info is None:
                raise RuntimeError(
                    "Climate condition 'gauge' needs a downstream gauge with a positive mean "
                    "discharge in 1_data/flows/flows.json and a positive mesh area. "
                    "Choose another climate condition."
                )
            uniform_rate = info["rate_m_per_d"]
            g = info["gauge"]
            agency = str(g.get("agency") or "").upper()
            sid = str(g.get("station_id") or "")
            name = str(g.get("station_name") or "")
            who = f"{agency} {sid}".strip()
            if name:
                who = f"{who} ({name})"
            rate_notes = [
                f"Downstream gauge {who}, mean Q={info['q_m3s']:.6g} m3/s",
                (
                    f"A_mesh={info['area_m2']:.3f} m2; uniform recharge={uniform_rate:.8f} m/d "
                    f"({info['rate_mm_per_yr']:.6g} mm/yr) = Q*86400/A over the entire domain"
                ),
            ]
            spinup_days = AVERAGE_SPINUP_DAYS
            log(
                f"  Gauge recharge: {who}, Q={info['q_m3s']:.6g} m3/s, "
                f"A={info['area_m2']:.6g} m2, R={uniform_rate:.6g} m/d "
                f"({info['rate_mm_per_yr']:.6g} mm/yr)"
            )
        elif climate_mode == "specified":
            mm = float(model.recharge_mm_per_yr)
            if mm <= 0.0:
                raise RuntimeError(
                    "Climate condition 'specified' needs a recharge rate greater than zero (mm/yr)."
                )
            uniform_rate = mm_per_yr_to_m_per_d(mm)
            rate_notes = [
                (
                    f"Specified uniform recharge={uniform_rate:.8f} m/d "
                    f"({mm:.6g} mm/yr) over the entire domain"
                ),
            ]
            spinup_days = AVERAGE_SPINUP_DAYS
            log(f"  Specified recharge={mm:.6g} mm/yr ({uniform_rate:.6g} m/d) over the entire domain")
        seasonal_dams = flow_structures if climate_mode == "transient" else None
        forcing = write_climate_forcing_instructions(
            model_dir / "ClimateForcing.instructions",
            mode=climate_mode,
            monthly=monthly,
            lta=lta,
            include_swf=include_swf,
            outlet_rel=outlet_rel,
            observed_notes=observed_notes,
            include_cln=include_cln and climate_mode == "average" and bool(net_asc_rel),
            net_rate=net_rate,
            swf_rate=swf_rate,
            net_asc_rel=net_asc_rel,
            a_mesh_m2=a_mesh,
            a_cln_m2=a_cln,
            spinup_days=spinup_days,
            spinup_detail=spinup_detail,
            uniform_rate=uniform_rate,
            rate_notes=rate_notes,
            seasonal_dams=seasonal_dams,
            season_warnings=result.warnings,
        )
        result.outputs["climate_forcing"] = forcing
        climate_text = forcing.read_text(encoding="utf-8")
        if "swf critical depth" in climate_text and "Stream level" in climate_text:
            raise RuntimeError(
                f"{forcing.name} still references a Stream level .nchos for critical depth; "
                "expected .nchos.Outlet only"
            )
        log(f"  Wrote {forcing.name} ({climate_mode})" + (f"; Outlet={outlet_rel}" if outlet_rel else ""))
        if daily:
            rts = write_precipitation_rts(model_dir / "Precipitation.rts", daily)
            result.outputs["precipitation_rts"] = rts
            log(f"  Wrote {rts.name} ({len(daily)} daily rates; optional RTS)")
        oc_times = _oc_times(monthly, climate_mode, spinup_days=spinup_days)
    elif observed_notes:
        # Still document observed Q even without climate forcing
        (model_dir / "ObservedFlows.txt").write_text("\n".join(observed_notes) + "\n", encoding="utf-8")

    want_lake_obs = bool(model.lake_level_obs) and project.options.include_lakes
    lake_obs_written = False
    if include_swf and want_lake_obs:
        lakes_gj = project.surfaces_dir / "lakes.geojson"
        lake_depth = project.surfaces_dir / "lake_depth.tif"
        try:
            outer = model_polygon(project)
        except (OSError, ValueError) as exc:
            result.warnings.append(f"Lake observation points: could not load model boundary ({exc})")
            outer = None
        points, lake_warns = find_lake_level_obs_points(
            lakes_gj, lake_depth, epsg=project.epsg, boundary=outer
        )
        for w in lake_warns:
            result.warnings.append(w)
        if points:
            obs_path = write_swf_lake_level_obs_instructions(model_dir / LAKE_OBS_INSTRUCTIONS, points)
            result.outputs["lake_level_obs"] = obs_path
            lake_obs_written = True
            log(f"  Wrote {obs_path.name} ({len(points)} lake observation point(s))")
        elif not lake_warns:
            result.warnings.append("Lake level observation points requested but none were written")
    elif want_lake_obs and not include_swf:
        result.warnings.append("Lake level observation points need the SWF domain; skipped")

    flow_control_written = False
    if include_swf and want_flow_control:
        structures = flow_structures
        if structures:
            fcs_path = write_flow_control_instructions(model_dir / FLOW_CONTROL_INSTRUCTIONS, structures)
            result.outputs["flow_control"] = fcs_path
            flow_control_written = True
            log(f"  Wrote {fcs_path.name} ({len(structures)} dam flow-control structure(s))")
        elif not fcs_warns:
            result.warnings.append("Flow control structures requested but none were written")
    elif want_flow_control and not include_swf:
        result.warnings.append("Flow control structures need the SWF domain; skipped")

    initial_heads = model.initial_heads if model.initial_heads in ("hydro", "surface", "restart") else "surface"
    restart_domains = None
    restart_source: Path | None = None
    if initial_heads == "restart":
        from .restart_heads import restart_from_run
        from .wells import load_wells as _load_wells_for_ic

        source = Path(model.restart_source)
        if not source.is_dir():
            raise ValueError(
                "Initial heads 'starting heads from another run' need the folder of a completed model "
                "(Initial heads source run)."
            )
        wanted = ["GWF"]
        if include_swf:
            wanted.append("SWF")
        if include_cln or _load_wells_for_ic(project):
            wanted.append("CLN")

        def _restart_progress(pct: float) -> None:
            progress(60.0 + 22.0 * max(0.0, min(100.0, pct)) / 100.0)

        restarted = restart_from_run(
            source,
            model_dir,
            domains=wanted,
            required=wanted,
            patch=False,
            log=log,
            progress=_restart_progress,
            is_canceled=is_canceled,
        )
        restart_domains = restarted.domains
        restart_source = source
        names = ", ".join(f"{item.domain} ({item.method})" for item in restarted.domains)
        log(f"  Starting heads from {source.name}: {names}")
    elif initial_heads == "hydro":
        if has_bedrock:
            z_bed_ic = z_bed
        else:
            z_bed_ic = z_ground - min_thik
        stream_mask = stream_mask_from_nchos(nchos_paths(project, spec), len(xy))
        lakes_gj = project.surfaces_dir / "lakes.geojson"
        lake_wl, lake_ic_warns = lake_water_levels_at_nodes(xy, lakes_gj, project.epsg)
        for w in lake_ic_warns:
            result.warnings.append(w)
        lta = (climate_summary or {}).get("lta") or None
        hydro = compute_hydro_ic(
            xy,
            z_ground,
            z_bed_ic,
            stream_mask=stream_mask,
            lake_water_level=lake_wl,
            lta=lta,
        )
        n_node_layers = SURFICIAL_SUBLAYERS + BEDROCK_SUBLAYERS + 1
        gwf_csv = write_initial_heads_csv(
            model_dir / GWF_INITIAL_HEADS_CSV,
            expand_gwf_heads_ncv(hydro.gwf_head, n_node_layers),
            "GWF initial heads (drain-anchored water table)",
        )
        result.outputs["gwf_initial_heads"] = gwf_csv
        log(
            f"  Hydro IC: d0={hydro.d0_m:.2f} m; {hydro.n_drain} drain(s) "
            f"({hydro.n_stream} stream, {hydro.n_lake} lake); wrote {gwf_csv.name} "
            f"({n_node_layers} NCV node layers)"
        )
        if include_swf:
            # The refined SWF mesh is a different node set from the GWF template. MUT reads one
            # starting head per SWF cell, so the CSV must follow that mesh, not the template.
            if swf_xy is not None and z_swf is not None:
                swf_lakes = project.surfaces_dir / "lakes.geojson"
                swf_wl, swf_lake_warns = lake_water_levels_at_nodes(swf_xy, swf_lakes, project.epsg)
                for w in swf_lake_warns:
                    result.warnings.append(w)
                swf_streams = _stream_mask_on_mesh(project, spec, swf_xy, swf_tris)
                swf_head_out, swf_depth_out = swf_head_and_depth(
                    z_swf,
                    stream_mask=swf_streams,
                    lake_water_level=swf_wl,
                )
                log(
                    f"  SWF IC on the refined mesh: {len(swf_xy):,} nodes "
                    f"({int(swf_streams.sum()):,} stream, {int(np.isfinite(swf_wl).sum()):,} lake); "
                    f"template plan nodes {len(xy):,}"
                )
            else:
                swf_head_out = hydro.swf_head
                swf_depth_out = hydro.swf_depth
            swf_csv = write_initial_heads_csv(
                model_dir / SWF_INITIAL_HEADS_CSV,
                swf_head_out,
                "SWF initial heads (lake spill / stream channel / thin film)",
            )
            result.outputs["swf_initial_heads"] = swf_csv
            log(
                f"  SWF IC: depth min/mean/max = "
                f"{float(swf_depth_out.min()):.4g}/"
                f"{float(swf_depth_out.mean()):.4g}/"
                f"{float(swf_depth_out.max()):.4g} m; wrote {swf_csv.name} "
                f"({len(swf_head_out):,} values)"
            )
    else:
        log("  Initial heads: legacy surface elevation + SWF thin film 1e-4 m")

    from .observations import load_observations
    from .wells import load_wells as _load_wells

    saved_obs = load_observations(project)
    if saved_obs is not None:
        log(f"  Observation points: {saved_obs.csv.name} ({', '.join(saved_obs.domains)})")
    saved_wells = _load_wells(project)
    if saved_wells:
        log(f"  Water wells as CLN: {len(saved_wells)}")

    text = write_build_mut(
        project,
        spec,
        model,
        model_dir,
        has_bedrock=has_bedrock,
        model_base_m=model_base_m,
        include_swf=include_swf,
        include_cln=include_cln,
        include_nchos=include_nchos,
        climate_mode=climate_mode,
        oc_times=oc_times,
        lake_level_obs=lake_obs_written,
        flow_control_structures=flow_control_written,
        initial_heads=initial_heads,
        outlet_rel=outlet_rel,
        restart_domains=restart_domains,
        restart_source=restart_source,
    )
    mut_path = model_dir / "_build.mut"
    mut_path.write_text(text, encoding="utf-8")
    post_path = model_dir / "_post.mut"
    post_path.write_text(write_post_mut(project, model), encoding="utf-8")
    progress(85)

    # Also refresh mesh mut_snippet for convenience
    levels = []
    for p in nchos_paths(project, spec):
        if "Stream level" in p.name:
            try:
                levels.append(int(p.name.rsplit(" ", 1)[-1]))
            except ValueError:
                pass
    has_outlet = bool(outlet is not None and Path(outlet).exists())
    outs["snippet"].write_text(
        mut_snippet(project, spec, levels or None, has_outlet=has_outlet), encoding="utf-8"
    )

    model.status = "built"
    model.include_swf = include_swf
    model.include_cln = include_cln
    model.include_stream_nchos = include_nchos
    model.climate = climate_mode
    model.lake_level_obs = want_lake_obs and include_swf
    model.flow_control_structures = want_flow_control and include_swf and flow_control_written
    model.initial_heads = initial_heads
    project.set_model(model)
    project.save()

    result.ok = True
    result.model_dir = model_dir
    result.outputs["mut"] = mut_path
    result.outputs["post"] = post_path
    result.outputs["ground"] = model_dir / "GroundElevation.list"
    if has_bedrock:
        result.outputs["bedrock"] = model_dir / "BedrockElevation.list"
    for w in result.warnings:
        log(f"WARNING: {w}")
    log(f"Wrote {mut_path}")
    log(f"Wrote {post_path}")
    progress(100)
    return result
