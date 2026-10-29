"""Merge dialog field values into Project dataclasses without wiping unrelated state.

Pure Python (no QGIS imports) so tests can round-trip without a GUI.
"""

from __future__ import annotations

from copy import deepcopy
from dataclasses import replace

from .project import FocusArea, MeshSpec, ModelSpec, StreamOptions


def pick_saved_name(candidates: list[str], last: str = "") -> str:
    """Return ``last`` if it is still in ``candidates``, else the first candidate, else \"\"."""
    if last and last in candidates:
        return last
    return candidates[0] if candidates else ""


def merge_mesh_gridding(
    existing: MeshSpec | None,
    *,
    name: str,
    boundary_spacing_m: float,
    boundary_tolerance_m: float,
    interior_points: int,
    smoothing_iterations: int,
    smoothing_tolerance_m: float,
    fixed_points_file: str | None = None,
) -> MeshSpec:
    """Build a MeshSpec from gridding UI values, keeping streams / mode / status from ``existing``."""
    streams = deepcopy(existing.streams) if existing and existing.streams is not None else None
    stream_mode = existing.stream_mode if existing else "none"
    cln = existing.cln_xyz_file if existing else ""
    status = existing.status if existing else "defined"
    created = existing.created if existing else None
    fixed = (
        fixed_points_file
        if fixed_points_file is not None
        else (existing.fixed_points_file if existing else "")
    )
    kwargs: dict = {
        "name": name or (existing.name if existing else "mesh"),
        "boundary_spacing_m": boundary_spacing_m,
        "boundary_tolerance_m": boundary_tolerance_m,
        "interior_points": interior_points,
        "smoothing_iterations": smoothing_iterations,
        "smoothing_tolerance_m": smoothing_tolerance_m,
        "fixed_points_file": fixed,
        "streams": streams,
        "stream_mode": stream_mode,
        "cln_xyz_file": cln,
        "status": status,
    }
    if created is not None:
        kwargs["created"] = created
    return MeshSpec(**kwargs)


def merge_mesh_streams(
    existing: MeshSpec,
    streams: StreamOptions,
    stream_mode: str,
) -> MeshSpec:
    """Update stream options / mode on an existing mesh, keeping gridding fields."""
    return replace(existing, streams=deepcopy(streams), stream_mode=stream_mode)


def merge_model_settings(
    existing: ModelSpec | None,
    *,
    name: str,
    mesh: str,
    include_swf: bool,
    include_cln: bool,
    include_stream_nchos: bool,
    climate: str,
    lake_level_obs: bool,
    flow_control_structures: bool,
    initial_heads: str,
    status: str | None = None,
) -> ModelSpec:
    """Build a ModelSpec from Build MUT UI values, keeping status/created when appropriate."""
    kwargs: dict = {
        "name": name,
        "mesh": mesh,
        "include_swf": include_swf,
        "include_cln": include_cln,
        "include_stream_nchos": include_stream_nchos,
        "climate": climate,
        "lake_level_obs": lake_level_obs,
        "flow_control_structures": flow_control_structures,
        "initial_heads": initial_heads,
        "status": status if status is not None else (existing.status if existing else "defined"),
    }
    if existing is not None:
        kwargs["created"] = existing.created
    return ModelSpec(**kwargs)


def merge_focus_settings(
    existing: FocusArea,
    *,
    margin_m: float,
    resolution_m: float,
) -> FocusArea:
    """Update margin/resolution on an existing focus area."""
    return replace(existing, margin_m=margin_m, resolution_m=resolution_m)
