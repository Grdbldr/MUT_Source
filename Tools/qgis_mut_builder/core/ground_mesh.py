"""One ground-surface mesh for both the GWF and SWF domains.

Boundary and interior targets set the regional spacing. Rivers, lakes, lake edges
and dams are constrained on that same triangulation, so the two domains are
coincident at ground surface (no separate ``2_mesh/<slug>_swf`` grid).
Observation points and water wells already saved for the project are fixed nodes.
A manual dam crest, when dams are included, is pinned the same way as a ranked
stream: every digitized vertex is a fixed node in the triangulation.
"""

from __future__ import annotations

import json
from pathlib import Path
from typing import Callable

import numpy as np

from .mesh import SOURCES, build_mesh, model_polygon, quality, user_points, write_outputs
from .observations import observation_points_path
from .project import MeshSpec, Project
from .swf_refine import dam_crests_path, mesh_gap_warnings, refine_lakes, shore_target_m
from .wells import wells_points_path


def _combine_fixed_points(project: Project, spec: MeshSpec, polygon) -> str:
    """GeoJSON of the user's fixed points plus saved observation points and wells.

    Returns the path build_mesh should read. Empty when there is nothing to add
    beyond ``spec.fixed_points_file`` (the caller keeps that path).
    """
    sources: list[Path] = []
    if spec.fixed_points_file and Path(spec.fixed_points_file).is_file():
        sources.append(Path(spec.fixed_points_file))
    for path in (observation_points_path(project), wells_points_path(project)):
        if path.is_file():
            sources.append(path)
    if len(sources) <= (1 if spec.fixed_points_file else 0) and not (
        observation_points_path(project).is_file() or wells_points_path(project).is_file()
    ):
        return spec.fixed_points_file
    chunks = []
    for path in sources:
        pts = user_points(path, project.epsg, polygon)
        if len(pts):
            chunks.append(pts)
    if not chunks:
        return spec.fixed_points_file
    arr = np.unique(np.vstack(chunks), axis=0)
    folder = project.mesh_dir(spec)
    folder.mkdir(parents=True, exist_ok=True)
    dest = folder / "surface_fixed_points.geojson"
    features = [
        {"type": "Feature", "properties": {"id": i}, "geometry": {"type": "Point", "coordinates": [float(x), float(y)]}}
        for i, (x, y) in enumerate(arr, start=1)
    ]
    dest.write_text(json.dumps({"type": "FeatureCollection", "features": features}) + "\n", encoding="utf-8")
    return str(dest)


def _warn_open_faces(mesh, result, log) -> None:
    """Log a gap or a backwards face the sealer left behind, with area and centroid."""
    if mesh is None or mesh.triangles is None or len(mesh.triangles) == 0:
        return
    for msg in mesh_gap_warnings(mesh.xy, mesh.triangles):
        result.warnings.append(msg)
        log(f"  WARNING: {msg}")


def _feature_inputs(project: Project, spec: MeshSpec, log):
    """Lake groups and ranked stream lines for the size field. Either list may be empty."""
    from .swf_refine import _ranked_streams, control_lakes, surface_lakes

    opts = project.options
    inventory = project.output_path / "1_data" / "dams" / "control_structures.geojson"
    lakes_path = project.output_path / "1_data" / "surfaces" / "lakes.geojson"
    groups: list[dict] = []
    if opts.include_lakes and opts.include_dams and inventory.is_file() and lakes_path.is_file():
        try:
            groups = control_lakes(inventory, lakes_path, project.epsg)
        except (OSError, ValueError) as exc:
            log(f"  Control-lake matching skipped: {exc}")
    if opts.include_lakes and not groups and lakes_path.is_file():
        try:
            groups = surface_lakes(lakes_path, project.epsg)
            if groups:
                log(f"  Lakes: {len(groups)} polygon(s)")
        except (OSError, ValueError) as exc:
            log(f"  Lake load skipped: {exc}")
    elif not opts.include_lakes:
        log("  Lakes are not included.")
    if opts.include_streams:
        lines, stream_h = _ranked_streams(project, spec, log)
    else:
        lines, stream_h = [], float(spec.swf_stream_cell_m)
        log("  Streams are not included.")
    if not opts.include_dams:
        log("  Dams are not included.")
    return groups, lines, stream_h


def build_ground_surface_mesh(
    project: Project,
    spec: MeshSpec,
    log: Callable[[str], None] = print,
    progress: Callable[[float], None] | None = None,
    is_canceled: Callable[[], bool] | None = None,
):
    """Build the shared ground-surface mesh and record it as coincident."""
    progress = progress or (lambda _pct: None)
    is_canceled = is_canceled or (lambda: False)
    edge_h = shore_target_m(spec.swf_lake_cell_m, spec.swf_lake_edge_cell_m)
    spec.swf_lake_edge_cell_m = edge_h
    spec.coincident_surface = True
    if spec.streams is not None:
        spec.streams.spacing_m = float(spec.swf_stream_cell_m)
        spec.stream_mode = "embedded"
    saved_fixed = spec.fixed_points_file
    polygon = model_polygon(project)
    combined = _combine_fixed_points(project, spec, polygon)
    if combined and combined != saved_fixed:
        log("  Fixed nodes include observation points and water wells saved for this project")
        spec.fixed_points_file = combined
    log(
        f"Ground surface mesh '{spec.name}': boundary {spec.boundary_spacing_m:g} m, "
        f"interior {spec.target_element_size_m:g} m, streams {spec.swf_stream_cell_m:g} m, "
        f"lakes {spec.swf_lake_cell_m:g} m, lake edges {edge_h:g} m, dams {spec.swf_dam_cell_m:g} m"
    )
    log("  This mesh is the planform for both GWF and SWF.")

    def early(pct: float) -> None:
        progress(min(40.0, float(pct) * 0.40))

    result = build_mesh(project, spec, log=log, progress=early, is_canceled=is_canceled)
    spec.fixed_points_file = saved_fixed
    if not result.ok or result.mesh is None:
        project.set_mesh(spec)
        project.save()
        return result
    if is_canceled():
        raise InterruptedError("Run canceled")

    groups, lines, _stream_h = _feature_inputs(project, spec, log)
    from .manual_dams import manual_crest_lines

    manual = manual_crest_lines(project)
    if manual:
        nvert = sum(len(xy) for _name, xy in manual)
        log(f"  Manual dams: {len(manual)} crest(s), {nvert} digitized vertices")
    if not groups and not lines and not manual:
        log("  No lakes, ranked streams, or manual dam crests; boundary and interior spacing only.")
        _warn_open_faces(result.mesh, result, log)
        spec.coincident_surface = True
        spec.status = "built"
        project.set_mesh(spec)
        project.save()
        progress(100)
        log(f"Done: GWF and SWF share {project.mesh_dir(spec)}")
        return result

    log("  Grading rivers, lakes, lake edges and dams into the same mesh…")
    mesh = result.mesh
    user = mesh.xy[mesh.source == SOURCES.index("user")] if mesh.source is not None else np.zeros((0, 2))
    refined, crests = refine_lakes(
        mesh,
        groups,
        lake_h=float(spec.swf_lake_cell_m),
        dam_h=float(spec.swf_dam_cell_m),
        streams=lines,
        stream_h=float(spec.swf_stream_cell_m),
        edge_h=edge_h,
        extra_fixed=user if len(user) else None,
        smooth_iterations=int(spec.smoothing_iterations),
        smooth_tolerance_m=float(spec.smoothing_tolerance_m),
        manual_crests=manual,
        log=log,
        progress=lambda pct: progress(40.0 + 0.45 * float(pct)),
    )
    outlets: list[int] | None = None
    try:
        from .cln_export import load_stream_paths
        from .stream_map import map_paths_to_levels

        paths = load_stream_paths(project, spec)
    except (OSError, ValueError):
        paths = []
    if paths and refined.triangles is not None and len(refined.triangles):
        levels, warnings, outlets = map_paths_to_levels(
            paths,
            refined.xy,
            refined.triangles,
            max(float(spec.swf_stream_cell_m), 1.0),
        )
        refined.level = levels.astype(np.int8)
        for msg in warnings:
            result.warnings.append(msg)
            log(f"  {msg}")
        spec.stream_mode = "embedded"
    result.mesh = refined
    result.stats["final"] = quality(refined)
    _warn_open_faces(refined, result, log)
    spec.coincident_surface = True
    crests_path = dam_crests_path(project, spec)
    crests_path.parent.mkdir(parents=True, exist_ok=True)
    crests_path.write_text(json.dumps({"dams": crests}, indent=2) + "\n", encoding="utf-8")
    log("  Writing the shared mesh (Grid Builder, GeoPackage, CSVs)…")
    result.outputs = write_outputs(project, spec, result, outlet_indices=outlets)
    spec.status = "built"
    project.set_mesh(spec)
    project.save()
    progress(100)
    final = result.stats.get("final") or {}
    n_nodes = int(len(refined.xy))
    n_tri = int(len(refined.triangles)) if refined.triangles is not None else int(final.get("elements") or 0)
    log(f"Done: {n_nodes:,} nodes, {n_tri:,} triangles in {project.mesh_dir(spec)}")
    log("  GWF and SWF use this mesh (identical discretization at ground surface).")
    return result
