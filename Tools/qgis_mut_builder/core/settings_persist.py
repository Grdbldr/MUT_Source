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
    target_element_size_m: float,
    smoothing_iterations: int,
    smoothing_tolerance_m: float,
    fixed_points_file: str | None = None,
    interior_points: int | None = None,
    swf_stream_cell_m: float | None = None,
    swf_lake_cell_m: float | None = None,
    swf_lake_edge_cell_m: float | None = None,
    swf_dam_cell_m: float | None = None,
    streams: StreamOptions | None = None,
    stream_mode: str | None = None,
    coincident_surface: bool | None = None,
) -> MeshSpec:
    """Build a MeshSpec from ground-surface gridding values, keeping unrelated fields from ``existing``."""
    if streams is not None:
        stream_opts = deepcopy(streams)
    else:
        stream_opts = deepcopy(existing.streams) if existing and existing.streams is not None else None
    mode = stream_mode if stream_mode is not None else (existing.stream_mode if existing else "none")
    cln = existing.cln_xyz_file if existing else ""
    status = existing.status if existing else "defined"
    created = existing.created if existing else None
    fixed = (
        fixed_points_file
        if fixed_points_file is not None
        else (existing.fixed_points_file if existing else "")
    )
    n_interior = (
        interior_points
        if interior_points is not None
        else (existing.interior_points if existing else 5000)
    )
    kwargs: dict = {
        "name": name or (existing.name if existing else "mesh"),
        "boundary_spacing_m": boundary_spacing_m,
        "boundary_tolerance_m": boundary_tolerance_m,
        "target_element_size_m": target_element_size_m,
        "interior_points": n_interior,
        "smoothing_iterations": smoothing_iterations,
        "smoothing_tolerance_m": smoothing_tolerance_m,
        "fixed_points_file": fixed,
        "streams": stream_opts,
        "stream_mode": mode,
        "cln_xyz_file": cln,
        "swf_dam_cell_m": swf_dam_cell_m if swf_dam_cell_m is not None else (existing.swf_dam_cell_m if existing else 50.0),
        "swf_lake_cell_m": swf_lake_cell_m if swf_lake_cell_m is not None else (existing.swf_lake_cell_m if existing else 200.0),
        "swf_lake_edge_cell_m": (
            swf_lake_edge_cell_m
            if swf_lake_edge_cell_m is not None
            else (existing.swf_lake_edge_cell_m if existing else 0.0)
        ),
        "swf_stream_cell_m": (
            swf_stream_cell_m
            if swf_stream_cell_m is not None
            else (existing.swf_stream_cell_m if existing else 200.0)
        ),
        "coincident_surface": (
            coincident_surface
            if coincident_surface is not None
            else (existing.coincident_surface if existing else False)
        ),
        "status": status,
    }
    if created is not None:
        kwargs["created"] = created
    return MeshSpec(**kwargs)


def merge_swf_refine(
    existing: MeshSpec,
    *,
    swf_stream_cell_m: float,
    swf_lake_cell_m: float,
    swf_dam_cell_m: float,
    swf_lake_edge_cell_m: float | None = None,
    streams: StreamOptions | None = None,
    stream_mode: str | None = None,
) -> MeshSpec:
    """Update SWF cell sizes (and optional stream options) on an existing mesh."""
    kwargs: dict = {
        "swf_stream_cell_m": swf_stream_cell_m,
        "swf_lake_cell_m": swf_lake_cell_m,
        "swf_dam_cell_m": swf_dam_cell_m,
    }
    if swf_lake_edge_cell_m is not None:
        kwargs["swf_lake_edge_cell_m"] = swf_lake_edge_cell_m
    if streams is not None:
        kwargs["streams"] = deepcopy(streams)
    if stream_mode is not None:
        kwargs["stream_mode"] = stream_mode
    return replace(existing, **kwargs)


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
    recharge_mm_per_yr: float,
    lake_level_obs: bool,
    flow_control_structures: bool,
    initial_heads: str,
    restart_source: str = "",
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
        "recharge_mm_per_yr": recharge_mm_per_yr,
        "lake_level_obs": lake_level_obs,
        "flow_control_structures": flow_control_structures,
        "initial_heads": initial_heads,
        "restart_source": restart_source,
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
