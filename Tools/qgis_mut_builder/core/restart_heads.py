"""Starting heads for one built model from the final heads of another.

Reads each domain's GSF cell centres and ``{DOMAIN}_FinalHeads.csv``. When the
target cell coordinates match the source within 1 mm, heads are copied in cell
order. Otherwise they are local 3D kriging (32 nearest source cells) with a
linear trend in every direction that neighbourhood spans, so a finer vertical
stack is not pulled toward the column average. Results are
``{DOMAIN}_InitialHeads.csv`` plus a ``! --- restart initial heads ---`` block
at the end of the target ``_build.mut`` (``initial head from csv file``).
"""

from __future__ import annotations

from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from typing import Callable

import numpy as np
from scipy.spatial import cKDTree

from .initial_conditions import write_initial_heads_csv

DOMAINS = ("GWF", "SWF", "CLN")
IDENTICAL_ATOL_M = 1.0e-3
DEFAULT_NEIGHBORS = 32
# MODFLOW no-flow / dry sentinels (HNOFLO, HDRY) are far outside any real head.
HEAD_REJECT = 1.0e20
# Neighbourhood std below this (m) means that axis does not vary, so it is left
# out of the linear drift and the system stays ordinary kriging in the other axes.
AXIS_EPS_M = 1.0e-2
NUGGET = 1.0e-10
KRIGE_CHUNK = 1500
RESTART_SENTINEL = "! --- restart initial heads ---"
_END_BUILD = "end build modflow usg"

Log = Callable[[str], None]
Progress = Callable[[float], None]
Cancel = Callable[[], bool]


@dataclass
class MeshCells:
    """Cell-centre coordinates in MODFLOW cell order (the head-array order)."""

    xyz: np.ndarray
    n_layers: int
    n_cells: int
    mesh_type: str


@dataclass
class DomainResult:
    """One domain that was copied or kriged onto the target mesh."""

    domain: str
    method: str
    n_source: int
    n_target: int
    head_min: float
    head_max: float
    csv_path: Path


@dataclass
class RestartResult:
    """CSVs written into the target folder and the patched ``_build.mut``."""

    source: Path
    target: Path
    domains: list[DomainResult]
    build_mut: Path


def _log(log: Log | None, message: str) -> None:
    if log is not None:
        log(message)


def _canceled(is_canceled: Cancel | None) -> None:
    if is_canceled is not None and is_canceled():
        raise InterruptedError("Restart heads canceled.")


def find_domain_gsf(folder: Path, domain: str) -> Path | None:
    """``Modflow.{domain}.gsf`` in ``folder``, or any ``*.{domain}.gsf``."""
    domain_l = domain.lower()
    if not folder.is_dir():
        return None
    preferred: list[Path] = []
    others: list[Path] = []
    for path in folder.iterdir():
        if not path.is_file():
            continue
        name = path.name.lower()
        if name == f"modflow.{domain_l}.gsf":
            preferred.append(path)
        elif name.endswith(f".{domain_l}.gsf"):
            others.append(path)
    if preferred:
        return preferred[0]
    if others:
        return others[0]
    return None


def find_final_heads(folder: Path, domain: str) -> Path | None:
    """``{DOMAIN}_FinalHeads.csv`` in ``folder`` (any case)."""
    target = f"{domain.lower()}_finalheads.csv"
    if not folder.is_dir():
        return None
    for path in folder.iterdir():
        if path.is_file() and path.name.lower() == target:
            return path
    return None


def read_heads_csv(path: Path) -> np.ndarray:
    """Header line, then free-format heads (the MUT CSV layout)."""
    text = path.read_text(encoding="utf-8", errors="replace")
    nl = text.find("\n")
    if nl < 0:
        raise ValueError(f"{path} has no header line")
    vals = np.fromstring(text[nl + 1 :], sep=" ")
    if vals.size == 0:
        raise ValueError(f"No head values in {path}")
    return np.asarray(vals, dtype=float)


def _next_data_line(handle, path: Path) -> str:
    for line in handle:
        stripped = line.strip()
        if stripped and not stripped.startswith("#"):
            return stripped
    raise ValueError(f"Unexpected end of GSF file {path}")


def read_gsf_cells(path: Path) -> MeshCells:
    """Cell centres in head order from a MODFLOW-USG GSF.

    Nodal-control-volume GWF/SWF files store cell centres in the first
    coordinate block (``nCells = nNodes``). Elemental and CLN files store node
    coordinates there and cell centres on the following cell records.
    """
    with path.open(encoding="utf-8-sig", errors="replace") as handle:
        mesh_type = _next_data_line(handle, path)
        counts = _next_data_line(handle, path).split()
        if len(counts) < 2:
            raise ValueError(f"{path} is missing the GSF count line")
        n_first = int(counts[0])
        n_layers = int(counts[1])
        n_nodes = int(_next_data_line(handle, path).split()[0])
        if n_nodes < 1:
            raise ValueError(f"{path} has no nodes")
        needed = n_nodes * 3
        coords: list[float] = []
        while len(coords) < needed:
            tokens = _next_data_line(handle, path).split()
            vals = [float(tok) for tok in tokens]
            if len(coords) + len(vals) > needed:
                raise ValueError(f"GSF node block is not line-aligned in {path}")
            coords.extend(vals)
        xyz_nodes = np.asarray(coords, dtype=float).reshape(n_nodes, 3)
        if "NODALCONTROLVOLUME" in mesh_type.upper():
            return MeshCells(xyz=xyz_nodes, n_layers=n_layers, n_cells=n_nodes, mesh_type=mesh_type)

        n_cells = n_first
        if n_cells < 1:
            raise ValueError(f"{path} has no cells")
        cells = np.empty((n_cells, 3), dtype=float)
        for i in range(n_cells):
            tokens = _next_data_line(handle, path).split()
            if len(tokens) < 4:
                raise ValueError(f"GSF cell record {i + 1} in {path} has no coordinates")
            cells[i, 0] = float(tokens[1])
            cells[i, 1] = float(tokens[2])
            cells[i, 2] = float(tokens[3])
        return MeshCells(xyz=cells, n_layers=n_layers, n_cells=n_cells, mesh_type=mesh_type)


def meshes_identical(source: np.ndarray, target: np.ndarray, atol: float = IDENTICAL_ATOL_M) -> bool:
    """Same cell count and every coordinate within ``atol`` metres."""
    if source.shape != target.shape:
        return False
    if source.size == 0:
        return True
    return float(np.max(np.abs(source - target))) <= atol


def _as_query(dist: np.ndarray, idx: np.ndarray, k: int) -> tuple[np.ndarray, np.ndarray]:
    dist_a = np.asarray(dist, dtype=float)
    idx_a = np.asarray(idx, dtype=int)
    if k == 1:
        return dist_a.reshape(-1, 1), idx_a.reshape(-1, 1)
    return dist_a, idx_a


def _idw(dist: np.ndarray, values: np.ndarray) -> np.ndarray:
    d = np.maximum(np.asarray(dist, dtype=float), 1.0e-6)
    weights = 1.0 / d
    weights /= np.sum(weights, axis=1, keepdims=True)
    return np.sum(weights * values, axis=1)


def _solve_systems(matrix: np.ndarray, rhs: np.ndarray) -> np.ndarray:
    """Solve a batch of linear systems; a singular row becomes NaN weights.

    ``matrix`` is ``(n, m, m)`` and ``rhs`` is ``(n, m)``. NumPy 2 treats a
    stacked solve as ``(m, m)`` against ``(m, k)``, so the right-hand side
    needs a trailing length-1 axis.
    """
    try:
        return np.linalg.solve(matrix, rhs[..., None])[..., 0]
    except np.linalg.LinAlgError:
        solved = np.empty_like(rhs)
        for i in range(rhs.shape[0]):
            try:
                solved[i] = np.linalg.solve(matrix[i], rhs[i])
            except np.linalg.LinAlgError:
                solved[i] = np.nan
        return solved


def _independent_axes(neigh: np.ndarray, k: int) -> tuple[int, ...]:
    """Axes a neighbourhood actually spans, largest spread first.

    A direction is kept only when it is not a linear combination of the ones
    already chosen (two columns on a straight line would otherwise put both x
    and y in the drift and make the kriging matrix singular).
    """
    chosen: list[int] = []
    basis: np.ndarray | None = None
    order = sorted(range(3), key=lambda axis: -float(neigh[:, axis].std()))
    for axis in order:
        column = neigh[:, axis]
        if float(column.std()) <= AXIS_EPS_M:
            continue
        centered = column - column.mean()
        if basis is None:
            chosen.append(axis)
            basis = centered.reshape(-1, 1)
        else:
            coef, _, _, _ = np.linalg.lstsq(basis, centered, rcond=None)
            residual = centered - basis @ coef
            if float(residual.std()) <= AXIS_EPS_M:
                continue
            chosen.append(axis)
            basis = np.column_stack([basis, centered])
        if len(chosen) + 1 > k:
            chosen.pop()
            break
    return tuple(sorted(chosen))


def _krige_group(
    neigh: np.ndarray,
    tgt: np.ndarray,
    dist: np.ndarray,
    idx: np.ndarray,
    src_h: np.ndarray,
    axes: tuple[int, ...],
    range_a: float,
) -> np.ndarray:
    """Universal kriging on one drift signature. ``axes`` are 0=x, 1=y, 2=z."""
    m, k, _ = neigh.shape
    diff = neigh[:, :, None, :] - neigh[:, None, :, :]
    dij = np.sqrt(np.sum(diff * diff, axis=-1))
    cov = np.exp(-dij / range_a)
    diag = np.arange(k)
    cov[:, diag, diag] += NUGGET
    n_drift = 1 + len(axes)
    nsys = k + n_drift
    drift = np.empty((m, k, n_drift), dtype=float)
    drift0 = np.empty((m, n_drift), dtype=float)
    drift[:, :, 0] = 1.0
    drift0[:, 0] = 1.0
    for j, axis in enumerate(axes):
        col = neigh[:, :, axis]
        mu = col.mean(axis=1)
        scale = np.maximum(col.std(axis=1), 1.0)
        drift[:, :, j + 1] = (col - mu[:, None]) / scale[:, None]
        drift0[:, j + 1] = (tgt[:, axis] - mu) / scale
    system = np.zeros((m, nsys, nsys), dtype=float)
    system[:, :k, :k] = cov
    system[:, :k, k:] = drift
    system[:, k:, :k] = np.transpose(drift, (0, 2, 1))
    rhs = np.zeros((m, nsys), dtype=float)
    rhs[:, :k] = np.exp(-np.maximum(dist, 0.0) / range_a)
    rhs[:, k:] = drift0
    weights = _solve_systems(system, rhs)
    values = src_h[idx]
    pred = np.sum(weights[:, :k] * values, axis=1)
    bad = ~np.isfinite(weights).all(axis=1) | ~np.isfinite(pred)
    if np.any(bad):
        pred[bad] = _idw(dist[bad], values[bad])
    return pred


def local_krige_heads(
    src_xyz: np.ndarray,
    src_h: np.ndarray,
    tgt_xyz: np.ndarray,
    *,
    neighbors: int = DEFAULT_NEIGHBORS,
    log: Log | None = None,
    progress: Progress | None = None,
    is_canceled: Cancel | None = None,
) -> np.ndarray:
    """Local 3D kriging of ``src_h`` onto ``tgt_xyz``.

    Each target uses its ``neighbors`` nearest source cells. The drift is
    ``[1, x, y, z]`` reduced to the axes those neighbours actually span, so a
    linear field (including ``h = z`` down a column) is reproduced and a flat
    neighbourhood falls back to ordinary kriging. Non-finite heads and
    ``|h| > HEAD_REJECT`` are dropped from the sample.
    """
    if neighbors < 1:
        raise ValueError(f"neighbors must be >= 1, got {neighbors}")
    src_xyz = np.asarray(src_xyz, dtype=float)
    src_h = np.asarray(src_h, dtype=float).ravel()
    tgt_xyz = np.asarray(tgt_xyz, dtype=float)
    if len(src_xyz) != len(src_h):
        raise ValueError(f"Source heads ({len(src_h)}) != source cells ({len(src_xyz)})")
    if src_xyz.ndim != 2 or src_xyz.shape[1] != 3 or tgt_xyz.ndim != 2 or tgt_xyz.shape[1] != 3:
        raise ValueError("Cell coordinates must have shape (n, 3)")
    valid = np.isfinite(src_h) & (np.abs(src_h) < HEAD_REJECT)
    n_dropped = int((~valid).sum())
    if not np.any(valid):
        raise ValueError("No finite source heads to krige")
    src_xyz = src_xyz[valid]
    src_h = src_h[valid]
    if float(np.var(src_h)) == 0.0:
        _log(log, f"  constant head {src_h[0]:.6g}; {n_dropped} no-flow values dropped")
        return np.full(len(tgt_xyz), float(src_h[0]))

    _canceled(is_canceled)
    k_use = min(int(neighbors), len(src_h))
    tree = cKDTree(src_xyz)
    n_tgt = len(tgt_xyz)
    sample_n = min(n_tgt, 2000)
    sample_idx = np.random.default_rng(0).choice(n_tgt, size=sample_n, replace=False)
    sample_dist, _ = _as_query(*tree.query(tgt_xyz[sample_idx], k=k_use), k_use)
    kth = sample_dist[:, -1]
    positive = kth[np.isfinite(kth) & (kth > 0.0)]
    range_a = float(np.median(positive)) if positive.size else 1.0
    if range_a <= 0.0:
        range_a = 1.0
    _log(log, f"  neighbourhood {k_use}, range {range_a:.6g} m, {n_dropped} no-flow values dropped")

    out = np.empty(n_tgt, dtype=float)
    for start in range(0, n_tgt, KRIGE_CHUNK):
        _canceled(is_canceled)
        end = min(start + KRIGE_CHUNK, n_tgt)
        dist, idx = _as_query(*tree.query(tgt_xyz[start:end], k=k_use), k_use)
        neigh = src_xyz[idx]
        groups: dict[tuple[int, ...], list[int]] = defaultdict(list)
        for i in range(end - start):
            groups[_independent_axes(neigh[i], k_use)].append(i)
        pred = np.empty(end - start, dtype=float)
        tgt = tgt_xyz[start:end]
        for axes, members in groups.items():
            ids = np.asarray(members, dtype=int)
            pred[ids] = _krige_group(neigh[ids], tgt[ids], dist[ids], idx[ids], src_h, axes, range_a)
        out[start:end] = pred
        if progress is not None:
            progress(100.0 * end / n_tgt)
    return out


def restart_instructions(domains: list[str], source_name: str) -> str:
    """``_build.mut`` block that loads the restart CSV files. Later instructions win."""
    safe = source_name.replace("!", " ").replace("\n", " ").strip() or "source"
    lines = [
        f"    {RESTART_SENTINEL}",
        f"    ! source: {safe}",
    ]
    for domain in domains:
        name = domain.upper()
        lines.append("    active domain")
        lines.append(f"    {name.lower()}")
        if name != "GWF":
            lines.append("        choose all cells")
        lines.append("        initial head from csv file")
        lines.append(f"        {name}_InitialHeads.csv")
        lines.append("")
    return "\n".join(lines).rstrip() + "\n\n"


def patch_build_mut(path: Path, domains: list[str], source_name: str) -> None:
    """Insert the restart block immediately before ``end build modflow usg``.

    A previous block that starts with the sentinel is replaced, so running the
    command again does not duplicate it. Line endings of ``path`` are kept.
    """
    if not domains:
        raise ValueError("No domains to write into _build.mut")
    raw = path.read_bytes()
    newline = "\r\n" if b"\r\n" in raw else "\n"
    text = raw.decode("utf-8").replace("\r\n", "\n").replace("\r", "\n")
    if text and not text.endswith("\n"):
        text += "\n"
    lines = text.splitlines(keepends=True)
    end_idx = None
    for i, line in enumerate(lines):
        if line.strip().lower() == _END_BUILD:
            end_idx = i
    if end_idx is None:
        raise ValueError(f"{path} has no '{_END_BUILD}'")
    sent_idx = None
    for i in range(end_idx):
        if RESTART_SENTINEL in lines[i]:
            sent_idx = i
    if sent_idx is not None:
        lines = lines[:sent_idx] + lines[end_idx:]
        end_idx = sent_idx
    lines.insert(end_idx, restart_instructions(domains, source_name))
    path.write_bytes("".join(lines).replace("\n", newline).encode("utf-8"))


def _load_source_heads(folder: Path, domain: str, gsf: Path) -> tuple[MeshCells, np.ndarray]:
    heads_path = find_final_heads(folder, domain)
    if heads_path is None:
        raise ValueError(f"{domain} grid {gsf.name} has no {domain}_FinalHeads.csv in {folder}")
    mesh = read_gsf_cells(gsf)
    heads = read_heads_csv(heads_path)
    if heads.size != mesh.n_cells:
        raise ValueError(
            f"{domain} head count {heads.size} does not match {mesh.n_cells} cells in {gsf.name}"
        )
    return mesh, heads


def restart_from_run(
    source: Path | str,
    target: Path | str,
    *,
    neighbors: int = DEFAULT_NEIGHBORS,
    log: Log | None = None,
    progress: Progress | None = None,
    is_canceled: Cancel | None = None,
) -> RestartResult:
    """Write target starting-head CSVs from a completed run and patch ``_build.mut``."""
    source = Path(source)
    target = Path(target)
    if not source.is_dir():
        raise ValueError(f"Source model folder does not exist: {source}")
    if not target.is_dir():
        raise ValueError(f"Target model folder does not exist: {target}")
    build_mut = target / "_build.mut"
    if not build_mut.is_file():
        raise ValueError(f"Target has no _build.mut: {build_mut}")
    if neighbors < 1:
        raise ValueError(f"neighbors must be >= 1, got {neighbors}")

    _log(log, f"Source: {source}")
    _log(log, f"Target: {target}")
    jobs: list[tuple[str, MeshCells, np.ndarray, MeshCells, str]] = []
    for domain in DOMAINS:
        _canceled(is_canceled)
        src_gsf = find_domain_gsf(source, domain)
        tgt_gsf = find_domain_gsf(target, domain)
        src_heads = find_final_heads(source, domain)
        if src_gsf is None and tgt_gsf is None:
            continue
        if src_gsf is None or src_heads is None or tgt_gsf is None:
            missing = []
            if src_gsf is None:
                missing.append(f"source {domain} grid")
            if src_heads is None:
                missing.append(f"source {domain}_FinalHeads.csv")
            if tgt_gsf is None:
                missing.append(f"target {domain} grid")
            _log(log, f"{domain}: skipped ({', '.join(missing)})")
            continue
        src_mesh, heads = _load_source_heads(source, domain, src_gsf)
        tgt_mesh = read_gsf_cells(tgt_gsf)
        method = "copy" if meshes_identical(src_mesh.xyz, tgt_mesh.xyz) else "krige"
        jobs.append((domain, src_mesh, heads, tgt_mesh, method))

    if not jobs:
        raise ValueError(f"No domain has a grid and final heads in {source} and a grid in {target}")

    total = sum(max(job[3].n_cells, 1) if job[4] == "krige" else 1 for job in jobs)
    done = 0.0
    results: list[DomainResult] = []
    for domain, src_mesh, heads, tgt_mesh, method in jobs:
        _canceled(is_canceled)
        weight = float(max(tgt_mesh.n_cells, 1) if method == "krige" else 1)

        def _progress(pct: float, base: float = done, span: float = weight) -> None:
            if progress is not None:
                progress(100.0 * (base + span * pct / 100.0) / total)

        if method == "copy":
            out_heads = np.array(heads, dtype=float, copy=True)
            _log(log, f"{domain}: identical mesh ({src_mesh.n_cells} cells); copied heads")
            _progress(100.0)
        else:
            _log(
                log,
                f"{domain}: 3D kriging {src_mesh.n_cells} source cells "
                f"({src_mesh.n_layers} layers) -> {tgt_mesh.n_cells} target cells "
                f"({tgt_mesh.n_layers} layers)",
            )
            out_heads = local_krige_heads(
                src_mesh.xyz,
                heads,
                tgt_mesh.xyz,
                neighbors=neighbors,
                log=log,
                progress=_progress,
                is_canceled=is_canceled,
            )
        finite = out_heads[np.isfinite(out_heads)]
        head_min = float(np.min(finite)) if finite.size else float("nan")
        head_max = float(np.max(finite)) if finite.size else float("nan")
        csv_path = target / f"{domain}_InitialHeads.csv"
        header = (
            f"Restart heads from {source.name} ({method}); "
            f"min={head_min:.8g} max={head_max:.8g}"
        )
        write_initial_heads_csv(csv_path, out_heads, header)
        _log(log, f"  wrote {csv_path.name}  min={head_min:.6g} max={head_max:.6g}")
        results.append(
            DomainResult(
                domain=domain,
                method=method,
                n_source=src_mesh.n_cells,
                n_target=tgt_mesh.n_cells,
                head_min=head_min,
                head_max=head_max,
                csv_path=csv_path,
            )
        )
        done += weight
        if progress is not None:
            progress(100.0 * done / total)

    patch_build_mut(build_mut, [item.domain for item in results], source.name)
    _log(log, f"Updated {build_mut.name} ({', '.join(item.domain for item in results)})")
    return RestartResult(source=source, target=target, domains=results, build_mut=build_mut)
