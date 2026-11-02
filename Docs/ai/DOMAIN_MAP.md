# MUT — Domain map

Navigation for agents. User-facing prose lives in TeX; this table only points at owners.

## Entry points

| Role | File | Notes |
|------|------|--------|
| Program | `pre.f90` | `program PreMUT` → `OpenMUT` / `ProcessMUT` / `CloseMUT` |
| Orchestrator | `TGModule.f90` (`MUT`) | Build vs post-process commands |
| Facade | `Modflow_USG.f90` (`MUSG`) | Large module; still the writer/coordinator |
| Core types | `MUSG_Core.f90` | `cell`, `ModflowDomain`, `ModflowProject`, `GSTRInstance` |
| Instruction DSL | `MUSG_InstructionParser.f90` | Routes `_build.mut` verbs to domain modules |

## Feature owners

| Topic | Fortran | USG / output | User's Guide | Notes |
|-------|---------|--------------|--------------|-------|
| Instruction DSL | `MUSG_InstructionParser.f90` | — | `ModelBuild.tex` | `_build.mut` verbs |
| Mesh / GSF | `MUSG_Mesh.f90`, `MeshGeneration.f90`, `NumericalMesh.f90`, `GrdBldr.f90` | GSF | `TemplateMesh.tex` | Grid Builder + template mesh |
| Cell selection | `MUSG_Selection.f90` | — | `ModelBuild.tex` | Chosen-cell bit flags |
| Material DBs | `MUSG_Database.f90`, `Materials.f90` | SMS, GWF/CLN/SWF/ET CSV | `Excel.tex` | Sparse IDs allowed |
| Material assign | `MUSG_MaterialProperties.f90` | LPF/BCF, CLN, SWF props | `GWF.tex`, `CLN.tex`, `SWF.tex` | GWF porosity for ALV; CLN `InfillPorosity` |
| BCs | `MUSG_BoundaryConditions.f90` | CHD, DRN, RCH/RTS, WEL, critical depth, … | `BoundaryConditions.tex` (Model Build section) | By BC type; domain forms for GWF/SWF/CLN; RTS zone merge; `chd zone name`; `swbc zone name` (named SWBC outlets, NAM `SWBZ`) |
| GSTR | `MUSG_Core.f90` (`GSTRInstance`), `raster.f90` | GSTR in USG-Beta | `GSTR.tex` (Model Build / Boundary Conditions / Recharge) | ArcASCII snapshots; named instances on GWF/CLN/SWF |
| ICs | `MUSG_InitialConditions.f90` | STRT | domain chapters | |
| Stress periods | `MUSG_StressPeriods.f90` | DIS / TDIS | `StressPeriods.tex` | |
| OC / VEL | `MUSG_OutputControl.f90` | OC, NAM `VEL`; USG-Beta `glo2velu1.f` | `OutputControl.tex`, `SWF.tex` | `SAVE DARCY/LINEAR VELOCITY`; optional VEL `ORIGINAL_SWF_VELOCITY` |
| Observations | `MUSG_ObservationPoints.f90` | OBS | `ObservationPoints.tex` | |
| CLN intersection | `CLNIntersection.f90` | CLN structure / `.xyzList` | `CLN.tex` | Split CLN at GWF/SWF faces; `.reuse` skip when inputs unchanged; face topology once per build |
| Domain cache | `MUSG_DomainCache.f90` | `*.DomainBIN` + `.reuse`; `*.cln.gwfconn.bin` | `GWF.tex`, `SWF.tex`, `CLN.tex` | Skip Generate*/Build* when template + generate block unchanged; skip FindCLNtoGWFConnections when GWF/CLN checksums match |
| Tecplot | `Tecplot.f90` | `.szplt` / `.dat` | `ModelExecution.tex`, `VisualizeBuild.tex` | Sequential 1-D `Vx`, `Vy`, `Vz`; default TecIO SZL (one full file; post shares later zones from zone 1) |
| Model dossier PDF | `Tools/mut_document/` | `Docs/<folder>.pdf`, `Docs/layouts/*.lay` | `ModelBuild.tex`, `ModelExecution.tex` | Default after `mut _build` / `_post` (`--skip-export`); `no model documentation` skips that run; optional `GWF_VolumeBudget` / `GWF_WaterTable` / `SWF_Infiltration` / `GWF_SaturationSlices` layouts; zone floods follow `GWF_zone_style.lay` (`_zone_flood`, CustomLabels) |
| Release verification | `Tools/mut_verify/`, `Tools/verify_release.ps1` | `Examples-Release\Verification` vs `Examples-Base\Verification` | `VerifyRelease.tex`, `ReleaseComparison.tex` (appendix) | `VerificationFolder.List` only; publish with `Verification\ToRepos.bat`; never copy MUT_Examples → Examples-Release |
| Rasters | `raster.f90` | ArcASCII | `QGIS_Usage.tex`, `GSTR.tex` | DEM / GSTR snapshots |
| Version / I/O | `GeneralRoutines.f90` | — | `Modifications.tex` | `MUTVersion` |
| QGIS | — (workflow, not a MUT package) | shapefiles, rasters | `QGIS_Usage.tex` | Appendix; MUT consumes rasters/shapes |
| Model set-up (QGIS plugin) | `Tools/qgis_mut_builder/` (`core/` pipeline, `plugin/` wizard, `focus_dialog.py`, `mesh_dialog.py`, `streams_dialog.py`, `build_dialog.py`), `Tools/qgis_mut_builder.cmd` | `project.yaml` → `1_data/boundary/model_boundary.geojson` (`core/boundary.py`: rectangle, WBD/OSM/Global Watersheds, file), regional `1_data/surfaces/*.tif`, `sources.json`, report, `.qgz`; focus areas (`core/focus.py`, `core/local_watershed.py`: OSM feature + GRASS or Global Watersheds) → `1_data/focus/<name>/` (~1 m `ground_top_<res>m.tif`, outline, report); lake bathymetry (`core/bathymetry.py`: OSM lakes, local files, Ontario MNRF surveys, estimated) lowers lakes in both and keeps `*_water_surface.tif`, `lake_depth*.tif`, `lakes.geojson`; `core/dams.py` reports dams on those lakes (Ontario Dam Inventory/OSM), GRCA KiWIS measured levels and published targets from `core/data/reservoir_targets.json`; Delaunay meshes (`core/mesh.py`: fixed boundary/user points, free hexagonal interior points, scipy Delaunay clipped to the boundary, Laplacian smoothing of free nodes; optional streams from `core/streams.py`: OHN, NHDPlus HR, OSM or GRASS `r.stream.extract`, ranked into levels) → `2_mesh/<name>/` Grid Builder files; stream mode `cln` (`core/cln_export.py`: `Streams_CLN.xyzList`, MUT `cln mesh intersection`) or `embedded` (fixed stream nodes, `.nchos`); `core/mut_build.py` / Build MUT project → `3_models/<name>/_build.mut` + elevation lists | `QGIS_Usage.tex` §Automated Model Set-up, §Focus Areas, §Lake Bathymetry, §Mesh Generation, §Adding Streams, §Build MUT Project | Runs in QGIS Python (GDAL/requests/scipy/shapely); GRASS via `qgis_process`; install with `install_plugin.ps1` |

## Typical test-case layout (often outside this repo)

```
_model/
  _build.mut          ← MUT instructions
  _buildo.*           ← generated MODFLOW-USG inputs
  mut _post           ← Tecplot from USG binaries
```

Examples may live under `C:\Work\Examples-Release` (`Verification` and `Demonstration`), `C:\_repo\Grdbldr\MUT_Examples` (published subsets via each folder's `ToRepos.bat`), or project trees such as `KURT_Model`.
