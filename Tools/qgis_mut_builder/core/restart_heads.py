"""Starting heads for one built model from the final heads of another.

Reads each domain's cell centres and ``{DOMAIN}_FinalHeads.csv``. Cell centres
come from the GSF when that file has a mesh body. A run that stops while
writing the GSF (the file is only the version comment) still has
``Modflow.<domain>.DomainBIN`` or ``{DOMAIN}_cells.csv`` from the mesh build;
those are used instead. When the target cell coordinates match the source
within 1 mm, heads are copied in cell order. Otherwise they are local 3D
kriging (32 nearest source cells) with a linear trend in every direction that
neighbourhood spans, so a finer vertical stack is not pulled toward the column
average. Results are ``{DOMAIN}_InitialHeads.csv``. The target
``_build.mut`` loads those files from its original initial-condition
section (``initial head from csv file``), which names the source run.
A block appended by an older plugin is removed. Earlier instructions
are replaced, not commented out.
"""

from __future__ import annotations

import struct
from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Iterator, Sequence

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
RESTART_SENTINEL = "! --- initial conditions: starting heads from another run ---"
# Previous builds used this banner. A second run still replaces that block.
_OLD_RESTART_SENTINEL = "! --- restart initial heads ---"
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


# Intel sequential unformatted, written by SaveDomainBIN (MUSG_DomainCache.f90).
_DOMAINBIN_MAGIC = 20250341


def find_domain_bin(folder: Path, domain: str) -> Path | None:
    """``Modflow.{domain}.DomainBIN`` in ``folder``, or any ``*.{domain}.DomainBIN``."""
    domain_l = domain.lower()
    if not folder.is_dir():
        return None
    preferred = f"modflow.{domain_l}.domainbin"
    suffix = f".{domain_l}.domainbin"
    preferred_hit: Path | None = None
    other: Path | None = None
    for path in folder.iterdir():
        if not path.is_file():
            continue
        name = path.name.lower()
        if name == preferred:
            preferred_hit = path
        elif name.endswith(suffix) and other is None:
            other = path
    return preferred_hit or other


def _iter_unformatted_records(path: Path) -> Iterator[bytes]:
    """Records of a Fortran sequential unformatted file (4-byte markers)."""
    with path.open("rb") as handle:
        while True:
            header = handle.read(4)
            if not header:
                return
            if len(header) != 4:
                raise ValueError(f"Truncated Fortran record header in {path}")
            (length,) = struct.unpack("<i", header)
            if length < 0:
                raise ValueError(f"Unsupported Fortran record marker {length} in {path}")
            payload = handle.read(length)
            end = handle.read(4)
            if len(payload) != length or len(end) != 4:
                raise ValueError(f"Truncated Fortran record in {path}")
            (end_length,) = struct.unpack("<i", end)
            if end_length != length:
                raise ValueError(f"Fortran record marker mismatch in {path}")
            yield payload


def _next_record(records: Iterator[bytes], path: Path) -> bytes:
    try:
        return next(records)
    except StopIteration:
        raise ValueError(f"Unexpected end of DomainBIN file {path}") from None


def read_domain_bin_cells(path: Path) -> MeshCells:
    """Cell centres in head order from a MUT ``DomainBIN`` mesh cache.

    ``SaveDomainBIN`` writes one cell record per ``nCells`` after the node,
    element, zone, and connection blocks. That array is the head order.
    """
    records = _iter_unformatted_records(path)

    def nxt() -> bytes:
        return _next_record(records, path)

    (magic,) = struct.unpack("<i", nxt())
    if magic != _DOMAINBIN_MAGIC:
        raise ValueError(f"{path.name} is not a MUT DomainBIN (magic {magic})")
    nxt()  # domain name
    mesh_type = nxt().decode("ascii", errors="replace").rstrip()
    nxt()  # Tecplot element type
    n_nodes, n_elem, npe, n_layers, n_zones = struct.unpack("<5i", nxt())
    n_cells, _n_per_cell, _nodelay, _njag = struct.unpack("<4i", nxt())
    nxt()  # bounding box
    if n_cells < 1:
        raise ValueError(f"{path.name} has no cells")
    if n_nodes < 0 or n_elem < 0 or n_zones < 0 or npe < 0:
        raise ValueError(f"{path.name} has a negative mesh count")
    for _ in range(n_nodes):
        nxt()
    id_node = nxt()
    expect = npe * n_elem * 4
    if len(id_node) != expect:
        raise ValueError(
            f"{path.name} node-index block is {len(id_node)} bytes, expected {expect}"
        )
    # SaveDomainBIN writes min(4, nNodesPerElement) side triplets per element.
    n_side = min(4, npe)
    for _ in range(n_elem):
        nxt()
        nxt()
        nxt()
        nxt()
        for _side in range(n_side):
            nxt()
    for _ in range(n_zones):
        nxt()
        nxt()
    (n_conn,) = struct.unpack("<i", nxt())
    if n_conn > 0:
        nxt()
        for _ in range(n_conn):
            nxt()
    has_tf, n_tf = struct.unpack("<2i", nxt())
    if has_tf == 1 and n_tf > 0:
        for _ in range(n_tf):
            nxt()
    has_face, _n_faces, _n_npf, _n_fpe, n_host = struct.unpack("<5i", nxt())
    if has_face == 1:
        nxt()  # LocalFaceNodes, including when the host count is zero
        if n_host > 0:
            for _ in range(n_host):
                for _field in range(5):
                    nxt()
    xyz = np.empty((n_cells, 3), dtype=float)
    for i in range(n_cells):
        raw = nxt()
        if len(raw) != 24:
            raise ValueError(f"{path.name} cell {i + 1} coordinates are not 3 doubles")
        xyz[i, 0], xyz[i, 1], xyz[i, 2] = struct.unpack("<3d", raw)
        nxt()
        nxt()
        nxt()
    return MeshCells(xyz=xyz, n_layers=int(n_layers), n_cells=int(n_cells), mesh_type=mesh_type)


def read_cells_csv(path: Path) -> MeshCells:
    """``x,y,z`` cell centres from ``CellsToQGIS`` (``{DOMAIN}_cells.csv``)."""
    with path.open(encoding="utf-8-sig", errors="replace") as handle:
        first = handle.readline()
    token = first.strip().split(",")[0].strip()
    skip = 0
    try:
        float(token)
    except ValueError:
        skip = 1
    arr = np.loadtxt(path, delimiter=",", skiprows=skip, ndmin=2)
    arr = np.asarray(arr, dtype=float)
    if arr.ndim != 2 or arr.shape[1] != 3 or arr.shape[0] < 1:
        raise ValueError(f"No x,y,z cell coordinates in {path}")
    return MeshCells(xyz=arr, n_layers=1, n_cells=int(arr.shape[0]), mesh_type="CELLS.CSV")


def mesh_for_restart(folder: Path, domain: str, log: Log | None = None) -> MeshCells | None:
    """Cell centres for ``domain``, or ``None`` when that domain is absent.

    A GSF that is only a comment (mut.exe opened the file, then stopped before
    the mesh body) is not treated as the mesh. The DomainBIN cache and
    ``{DOMAIN}_cells.csv`` are the coordinates from the same build.
    """
    gsf = find_domain_gsf(folder, domain)
    gsf_error: str | None = None
    if gsf is not None:
        try:
            return read_gsf_cells(gsf)
        except ValueError as exc:
            gsf_error = str(exc)
    bin_path = find_domain_bin(folder, domain)
    if bin_path is not None:
        mesh = read_domain_bin_cells(bin_path)
        if gsf_error:
            _log(log, f"{domain}: {gsf.name} has no mesh body; using {bin_path.name}")
        else:
            _log(log, f"{domain}: no GSF; using {bin_path.name}")
        return mesh
    csv_path = folder / f"{domain}_cells.csv"
    if csv_path.is_file():
        mesh = read_cells_csv(csv_path)
        if gsf_error and gsf is not None:
            _log(log, f"{domain}: {gsf.name} has no mesh body; using {csv_path.name}")
        else:
            _log(log, f"{domain}: no GSF; using {csv_path.name}")
        return mesh
    if gsf_error:
        raise ValueError(
            f"{domain}: {gsf.name} has no usable mesh body ({gsf_error}). "
            f"Need Modflow.{domain.lower()}.DomainBIN or {domain}_cells.csv "
            "from the mesh build."
        ) from None
    return None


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


def _safe_comment(text: str) -> str:
    """One comment fragment: no bangs or line breaks."""
    cleaned = " ".join(text.replace("!", " ").replace("\r", " ").replace("\n", " ").split())
    return cleaned or "source"


def _domain_comment(item: DomainResult) -> str:
    name = item.domain.upper()
    final = f"{name}_FinalHeads.csv"
    initial = f"{name}_InitialHeads.csv"
    if item.method == "copy":
        detail = f"copied {final} (identical cell centres), written to {initial}"
    else:
        detail = (
            f"3D kriging of {final} "
            f"({item.n_source} source cells -> {item.n_target} target cells), "
            f"written to {initial}"
        )
    return f"    ! {name}: {detail}"


def restart_instructions(domains: list[DomainResult], source: Path) -> str:
    """Original initial-condition section that loads the restart CSV files.

    This is the section Build writes before climate or the steady stress period.
    It is not an extra block at the end of ``_build.mut``.
    """
    lines = [
        f"    {RESTART_SENTINEL}",
        f"    ! Source model: {_safe_comment(source.name)}",
        f"    ! Source folder: {_safe_comment(source.as_posix())}",
    ]
    for item in domains:
        lines.append(_domain_comment(item))
    for item in domains:
        name = item.domain.upper()
        lines.append("    active domain")
        lines.append(f"    {name.lower()}")
        if name != "GWF":
            lines.append("        choose all cells")
        lines.append("        initial head from csv file")
        lines.append(f"        {name}_InitialHeads.csv")
        lines.append("")
    return "\n".join(lines).rstrip() + "\n\n"


def _comment_body(line: str) -> str:
    """Text after a leading ``!``, lower case. Empty when the line is not a comment."""
    stripped = line.strip()
    if not stripped.startswith("!"):
        return ""
    return stripped[1:].strip().lower()


def _is_restart_banner(line: str) -> bool:
    body = _comment_body(line)
    return "starting heads from another run" in body or "restart initial heads" in body


def _section_end(lines: list[str], start: int, limit: int) -> int:
    """Index of the first line after the section that begins at ``start``."""
    for j in range(start + 1, limit):
        stripped = lines[j].strip().lower()
        if _is_restart_banner(lines[j]):
            return j
        if _comment_body(lines[j]).startswith("---"):
            return j
        if stripped in ("generate output control file", "sms database", "stress period", _END_BUILD):
            return j
    return limit


def _find_original_initial_conditions(lines: list[str], limit: int) -> tuple[int, int] | None:
    """Span of the builder's initial-condition section, ignoring a restart banner."""
    for i in range(limit):
        body = _comment_body(lines[i])
        if "initial conditions" in body and not _is_restart_banner(lines[i]):
            return i, _section_end(lines, i, limit)
    return None


def _find_restart_banner(lines: list[str], limit: int) -> tuple[int, int] | None:
    for i in range(limit):
        if _is_restart_banner(lines[i]):
            return i, _section_end(lines, i, limit)
    return None


def _insert_before_following_section(lines: list[str], limit: int) -> int:
    """Where a missing initial-condition section should sit."""
    for i in range(limit):
        body = _comment_body(lines[i])
        stripped = lines[i].strip().lower()
        if body.startswith("---") and ("climate" in body or "stress period" in body):
            return i
        if stripped in ("stress period", "generate output control file", "sms database"):
            return i
    return limit


def patch_build_mut(path: Path, domains: list[DomainResult], source: Path) -> None:
    """Replace the original initial-condition section with the restart heads.

    A block appended by an older plugin (before ``end build modflow usg``) is
    removed. The new section stays in the original slot and earlier instructions
    are replaced, not commented out. Running the command again replaces that
    section. Line endings of ``path`` are kept.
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
    block = restart_instructions(domains, source)
    if not block.endswith("\n"):
        block += "\n"
    original = _find_original_initial_conditions(lines, end_idx)
    banner = _find_restart_banner(lines, end_idx)
    if original is not None and banner is not None and banner[0] >= original[1]:
        lines = lines[: banner[0]] + lines[banner[1] :]
        end_idx -= banner[1] - banner[0]
        original = (original[0], min(original[1], end_idx))
        banner = None
    if original is not None:
        lines = lines[: original[0]] + [block] + lines[original[1] :]
    elif banner is not None:
        lines = lines[: banner[0]] + [block] + lines[banner[1] :]
    else:
        at = _insert_before_following_section(lines, end_idx)
        lines.insert(at, block)
    path.write_bytes("".join(lines).replace("\n", newline).encode("utf-8"))


def restart_from_run(
    source: Path | str,
    target: Path | str,
    *,
    neighbors: int = DEFAULT_NEIGHBORS,
    log: Log | None = None,
    progress: Progress | None = None,
    is_canceled: Cancel | None = None,
    domains: Sequence[str] | None = None,
    required: Sequence[str] | None = None,
    patch: bool = True,
) -> RestartResult:
    """Write target starting-head CSVs from a completed run.

    ``domains`` limits which domains are attempted (default: GWF, SWF and CLN).
    Each name in ``required`` must transfer; other missing domains are skipped.
    When ``patch`` is true, the target ``_build.mut`` original initial-condition
    section is replaced with these heads. Build passes ``patch=False`` and writes
    that section itself.
    """
    source = Path(source)
    target = Path(target)
    if not source.is_dir():
        raise ValueError(f"Source model folder does not exist: {source}")
    if not target.is_dir():
        raise ValueError(f"Target model folder does not exist: {target}")
    build_mut = target / "_build.mut"
    if patch and not build_mut.is_file():
        raise ValueError(f"Target has no _build.mut: {build_mut}")
    if neighbors < 1:
        raise ValueError(f"neighbors must be >= 1, got {neighbors}")
    wanted = tuple(name.upper() for name in domains) if domains is not None else DOMAINS
    must = {name.upper() for name in required} if required is not None else set()
    unknown = [name for name in wanted if name not in DOMAINS]
    if unknown:
        raise ValueError(f"Unknown domain(s) {unknown}; expected one of {DOMAINS}")

    _log(log, f"Source: {source}")
    _log(log, f"Target: {target}")
    jobs: list[tuple[str, MeshCells, np.ndarray, MeshCells, str]] = []
    skip_notes: list[str] = []
    for domain in wanted:
        _canceled(is_canceled)
        src_heads_path = find_final_heads(source, domain)
        src_mesh = mesh_for_restart(source, domain, log)
        tgt_mesh = mesh_for_restart(target, domain, log)
        if src_mesh is None and tgt_mesh is None:
            if domain in must:
                raise ValueError(
                    f"Starting heads could not be written for {domain}, which this build includes. "
                    f"Need source Modflow.{domain.lower()}.gsf + {domain}_FinalHeads.csv and "
                    f"target Modflow.{domain.lower()}.gsf (run mut.exe on the target first)."
                )
            continue
        if src_mesh is None or src_heads_path is None or tgt_mesh is None:
            missing = []
            if src_mesh is None:
                missing.append(f"source Modflow.{domain.lower()}.gsf (or *.{domain.lower()}.gsf)")
            if src_heads_path is None:
                missing.append(f"source {domain}_FinalHeads.csv")
            if tgt_mesh is None:
                missing.append(
                    f"target Modflow.{domain.lower()}.gsf (run mut.exe on the target first)"
                )
            note = f"{domain}: skipped — missing {'; '.join(missing)}"
            if domain in must:
                raise ValueError(
                    f"Starting heads could not be written for {domain}, which this build includes. {note}"
                )
            skip_notes.append(note)
            _log(log, note)
            continue
        heads = read_heads_csv(src_heads_path)
        if heads.size != src_mesh.n_cells:
            raise ValueError(
                f"{domain} head count {heads.size} does not match "
                f"{src_mesh.n_cells} cells in {src_heads_path.name}"
            )
        method = "copy" if meshes_identical(src_mesh.xyz, tgt_mesh.xyz) else "krige"
        jobs.append((domain, src_mesh, heads, tgt_mesh, method))

    if not jobs:
        detail = "; ".join(skip_notes) if skip_notes else (
            "neither folder has a GWF/SWF/CLN GSF"
        )
        raise ValueError(
            "No domain can transfer heads. Need source "
            "Modflow.<domain>.gsf + <DOMAIN>_FinalHeads.csv and target "
            f"Modflow.<domain>.gsf (after a successful mut.exe build). {detail}"
        )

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

    if patch:
        patch_build_mut(build_mut, results, source)
        _log(log, f"Updated {build_mut.name} ({', '.join(item.domain for item in results)})")
    return RestartResult(source=source, target=target, domains=results, build_mut=build_mut)
