"""Project definition stored as ``project.yaml``."""

from __future__ import annotations

import json
import re
from dataclasses import asdict, dataclass, field
from datetime import datetime
from pathlib import Path

import yaml

from .geo import Grid, centred_grid, utm_epsg

BOUNDARY_MODES = ("square", "rectangle", "watershed", "drains", "file")
FOCUS_MODES = ("rectangle", "digitized", "file", "feature_watershed", "feature")
DELINEATIONS = ("none", "regional_dem", "global_watersheds")
STREAM_SOURCES = ("auto", "ohn", "nhdplus", "osm", "dem")
STREAM_MODES = ("none", "cln", "embedded", "mapped")
CLIMATE_MODES = ("gauge", "average", "transient", "specified", "none")
INITIAL_HEAD_MODES = ("hydro", "surface", "restart")
LENGTH_UNITS = ("meters", "feet", "centimeters")
TIME_UNITS = ("seconds", "minutes", "hours", "days", "years")
LEGACY_KEYS = ("site_buffer_km",)
LEGACY_OPTIONS = ("blend_width_m",)

ROLES = (
    "ground_dem",
    "bedrock_elevation",
    "bedrock_depth_m",
    "bedrock_depth_cm",
    "bathymetry_elevation",
    "bathymetry_depth_m",
    "boundary",
    "ignore",
)


@dataclass
class DataFile:
    path: str
    role: str = "ignore"

    def __post_init__(self) -> None:
        if self.role not in ROLES:
            raise ValueError(f"Unknown data role '{self.role}' for {self.path}; expected one of {ROLES}")


@dataclass
class Options:
    coarse_resolution_m: float = 30.0
    fine_resolution_m: float = 1.0
    fine_threshold_m: float = 5.0
    min_thickness_m: float = 1.0
    lake_bathymetry: bool = True
    lake_min_area_ha: float = 2.0
    climate_retrieval: bool = True
    include_streams: bool = False
    include_lakes: bool = False
    include_dams: bool = False
    include_climate: bool = False


def slugify(name: str, default: str = "project") -> str:
    return re.sub(r"[^A-Za-z0-9_-]+", "_", name).strip("_") or default


@dataclass
class FocusArea:
    """A named subregion of the regional model that gets its own high-resolution ground surface."""

    name: str
    mode: str = "rectangle"
    boundary_file: str = ""
    source: str = ""
    feature_name: str = ""
    outlet_lat: float | None = None
    outlet_lon: float | None = None
    delineation: str = "none"
    margin_m: float = 200.0
    resolution_m: float = 1.0
    status: str = "defined"
    created: str = field(default_factory=lambda: datetime.now().isoformat(timespec="seconds"))

    def __post_init__(self) -> None:
        if self.mode not in FOCUS_MODES:
            raise ValueError(f"Focus area mode must be one of {FOCUS_MODES}")
        if self.delineation not in DELINEATIONS:
            raise ValueError(f"Focus area delineation must be one of {DELINEATIONS}")
        if self.resolution_m <= 0 or self.margin_m < 0:
            raise ValueError("Focus area resolution must be positive and margin not negative")

    @property
    def slug(self) -> str:
        return slugify(self.name, "focus")


@dataclass
class StreamOptions:
    """Ranked rivers and streams for embedding or mapping (level 1 = main river, 2 = its tributaries, ...)."""

    source: str = "auto"
    levels: int = 2
    min_length_km: float = 5.0  # legacy default; dialogs replace 5 with 10% of sqrt(boundary area)
    spacing_m: float = 0.0  # 0 = the mesh boundary spacing
    main_river: str = ""
    include_canals: bool = False
    dem_threshold_km2: float = 10.0

    def __post_init__(self) -> None:
        if self.source not in STREAM_SOURCES:
            raise ValueError(f"Stream source must be one of {STREAM_SOURCES}")
        if not 1 <= self.levels <= 6:
            raise ValueError("Stream levels must be between 1 and 6")
        if self.min_length_km < 0 or self.spacing_m < 0 or self.dem_threshold_km2 <= 0:
            raise ValueError("Stream minimum length and spacing must not be negative; DEM threshold must be positive")


SMOOTHING_MAX_CAP = 100


@dataclass
class MeshSpec:
    """A 2D Delaunay triangle mesh (boundary and user points fixed; interior and non-boundary stream nodes free)."""

    name: str
    boundary_spacing_m: float = 300.0
    target_element_size_m: float = 500.0  # hexagonal lattice spacing; 0 = derive from interior_points (legacy)
    interior_points: int = 5000  # legacy YAML / estimated count; not the primary UI control
    fixed_points_file: str = ""
    smoothing_iterations: int = 10  # max Laplacian passes (1..100); stop earlier if tolerance met
    smoothing_tolerance_m: float = 0.01  # stop when largest free-node move is below this (metres)
    boundary_tolerance_m: float = 0.0
    streams: StreamOptions | None = None
    stream_mode: str = "none"
    cln_xyz_file: str = ""
    swf_dam_cell_m: float = 50.0
    swf_lake_cell_m: float = 200.0
    swf_lake_edge_cell_m: float = 0.0  # 0 = shoreline uses the lake interior size
    swf_stream_cell_m: float = 200.0
    coincident_surface: bool = False  # True: GWF and SWF share this mesh (no separate _swf grid)
    status: str = "defined"
    created: str = field(default_factory=lambda: datetime.now().isoformat(timespec="seconds"))

    def __post_init__(self) -> None:
        if isinstance(self.streams, dict):
            self.streams = StreamOptions(**self.streams)
        if self.stream_mode not in STREAM_MODES:
            raise ValueError(f"Mesh stream_mode must be one of {STREAM_MODES}")
        if self.boundary_spacing_m <= 0:
            raise ValueError("Mesh boundary point spacing must be positive")
        if self.boundary_tolerance_m < 0:
            raise ValueError("Mesh boundary simplification tolerance must not be negative")
        if self.target_element_size_m < 0:
            raise ValueError("Mesh target element size must not be negative")
        if self.target_element_size_m == 0.0 and self.interior_points < 1:
            raise ValueError("Mesh interior point count must be at least 1 when target element size is 0")
        if self.interior_points < 1:
            self.interior_points = 1
        if self.swf_dam_cell_m <= 0 or self.swf_lake_cell_m <= 0 or self.swf_stream_cell_m <= 0:
            raise ValueError("SWF dam, lake and stream cell sizes must be positive")
        if self.swf_lake_edge_cell_m < 0:
            raise ValueError("Lake-edge cell size must not be negative")
        if self.smoothing_tolerance_m <= 0:
            raise ValueError("Mesh smoothing tolerance must be positive")
        # Clamp to 1..SMOOTHING_MAX_CAP. Legacy YAML leftovers below the old default of 10
        # are bumped to 10 in Project.from_dict; a saved count up to the cap is kept.
        self.smoothing_iterations = min(SMOOTHING_MAX_CAP, max(1, int(self.smoothing_iterations)))

    @property
    def slug(self) -> str:
        return slugify(self.name, "mesh")


@dataclass
class ModelSpec:
    """A starter MODFLOW-USG model folder under ``3_models/<slug>/`` with ``_build.mut`` and ``_post.mut``."""

    name: str
    mesh: str
    include_swf: bool = True
    include_cln: bool = True
    include_stream_nchos: bool = True
    climate: str = "gauge"
    recharge_mm_per_yr: float = 0.0
    lake_level_obs: bool = True
    flow_control_structures: bool = False
    initial_heads: str = "surface"
    restart_source: str = ""
    status: str = "defined"
    created: str = field(default_factory=lambda: datetime.now().isoformat(timespec="seconds"))

    def __post_init__(self) -> None:
        if self.climate not in CLIMATE_MODES:
            raise ValueError(f"Model climate must be one of {CLIMATE_MODES}")
        if self.recharge_mm_per_yr < 0:
            raise ValueError("Recharge rate must not be negative")
        if self.initial_heads not in INITIAL_HEAD_MODES:
            raise ValueError(f"Model initial_heads must be one of {INITIAL_HEAD_MODES}")

    @property
    def slug(self) -> str:
        return slugify(self.name, "model")


@dataclass
class Project:
    name: str
    lat: float
    lon: float
    output_folder: str
    description: str = ""
    length_units: str = "meters"
    time_units: str = "days"
    data_folder: str = ""
    regional_buffer_km: float = 20.0
    epsg: int = 0
    boundary_mode: str = "square"
    boundary_file: str = ""
    boundary_name: str = ""
    boundary_source: str = ""
    boundary_margin_km: float = 1.0
    rough_area_file: str = ""
    providers: list[str] = field(default_factory=list)
    data_files: list[DataFile] = field(default_factory=list)
    options: Options = field(default_factory=Options)
    focus_areas: list[FocusArea] = field(default_factory=list)
    meshes: list[MeshSpec] = field(default_factory=list)
    models: list[ModelSpec] = field(default_factory=list)
    created: str = field(default_factory=lambda: datetime.now().isoformat(timespec="seconds"))

    def __post_init__(self) -> None:
        if not -90.0 <= self.lat <= 90.0 or not -180.0 <= self.lon <= 180.0:
            raise ValueError(f"Site latitude/longitude out of range: {self.lat}, {self.lon}")
        if self.regional_buffer_km <= 0:
            raise ValueError("The regional half-width must be positive")
        if self.boundary_mode not in BOUNDARY_MODES:
            raise ValueError(f"boundary_mode must be one of {BOUNDARY_MODES}")
        if self.boundary_margin_km < 0:
            raise ValueError("Boundary margin must not be negative")
        if self.length_units not in LENGTH_UNITS:
            raise ValueError(f"length_units must be one of {LENGTH_UNITS}")
        if self.time_units not in TIME_UNITS:
            raise ValueError(f"time_units must be one of {TIME_UNITS}")
        if not self.epsg:
            self.epsg = utm_epsg(self.lat, self.lon)

    @property
    def has_boundary(self) -> bool:
        return self.boundary_mode != "square"

    @property
    def default_boundary_path(self) -> Path:
        return self.output_path / "1_data" / "boundary" / "model_boundary.geojson"

    @property
    def default_rough_area_path(self) -> Path:
        return self.output_path / "1_data" / "area" / "rough_area.geojson"

    @property
    def slug(self) -> str:
        return slugify(self.name)

    @property
    def output_path(self) -> Path:
        return Path(self.output_folder)

    @property
    def downloads_dir(self) -> Path:
        return self.output_path / "0_incoming" / "downloads"

    @property
    def surfaces_dir(self) -> Path:
        return self.output_path / "1_data" / "surfaces"

    @property
    def yaml_path(self) -> Path:
        return self.output_path / "project.yaml"

    @property
    def qgz_path(self) -> Path:
        return self.output_path / f"{self.slug}.qgz"

    def regional_grid(self) -> Grid:
        """Square around the project location, the rough area, or the boundary plus its margin.

        A model boundary wins. Until one is applied, a drawn rough area sets the grid.
        """
        res = self.options.coarse_resolution_m
        outline: Path | None = None
        if self.has_boundary:
            path = Path(self.boundary_file) if self.boundary_file else None
            if path is None or not path.is_file():
                raise ValueError(f"Boundary file not found: '{self.boundary_file}'")
            outline = path
        elif self.rough_area_file and Path(self.rough_area_file).is_file():
            outline = Path(self.rough_area_file)
        if outline is None:
            return centred_grid(self.epsg, self.lat, self.lon, self.regional_buffer_km * 1000.0, res)
        from .boundary import boundary_bounds, snap_out

        xmin, ymin, xmax, ymax = boundary_bounds(outline, self.epsg)
        pad = self.boundary_margin_km * 1000.0
        return Grid(
            self.epsg,
            snap_out(xmin - pad, res, False),
            snap_out(ymin - pad, res, False),
            snap_out(xmax + pad, res, True),
            snap_out(ymax + pad, res, True),
            res,
        )

    @property
    def focus_root(self) -> Path:
        return self.output_path / "1_data" / "focus"

    def focus_dir(self, focus: FocusArea) -> Path:
        return self.focus_root / focus.slug

    def get_focus(self, name: str) -> FocusArea | None:
        return next((f for f in self.focus_areas if f.name == name or f.slug == slugify(name, "focus")), None)

    def set_focus(self, focus: FocusArea) -> None:
        """Add ``focus``, replacing any focus area with the same name."""
        self.focus_areas = [f for f in self.focus_areas if f.slug != focus.slug] + [focus]

    @property
    def mesh_root(self) -> Path:
        return self.output_path / "2_mesh"

    def mesh_dir(self, spec: MeshSpec) -> Path:
        return self.mesh_root / spec.slug

    def get_mesh(self, name: str) -> MeshSpec | None:
        return next((m for m in self.meshes if m.name == name or m.slug == slugify(name, "mesh")), None)

    def set_mesh(self, spec: MeshSpec) -> None:
        """Add ``spec``, replacing any mesh with the same name."""
        self.meshes = [m for m in self.meshes if m.slug != spec.slug] + [spec]

    @property
    def model_root(self) -> Path:
        return self.output_path / "3_models"

    def model_dir(self, model: ModelSpec) -> Path:
        return self.model_root / model.slug

    def get_model(self, name: str) -> ModelSpec | None:
        return next((m for m in self.models if m.name == name or m.slug == slugify(name, "model")), None)

    def set_model(self, model: ModelSpec) -> None:
        """Add ``model``, replacing any model with the same name."""
        self.models = [m for m in self.models if m.slug != model.slug] + [model]

    def files_with_role(self, *roles: str) -> list[Path]:
        return [Path(f.path) for f in self.data_files if f.role in roles]

    def to_dict(self) -> dict:
        data = asdict(self)
        ordered = {
            "name": data.pop("name"),
            "description": data.pop("description"),
            "length_units": data.pop("length_units"),
            "time_units": data.pop("time_units"),
            "site": {"lat": data.pop("lat"), "lon": data.pop("lon")},
            "crs": f"EPSG:{data.pop('epsg')}",
        }
        ordered.update(data)
        return ordered

    @classmethod
    def from_dict(cls, data: dict) -> "Project":
        data = dict(data)
        site = data.pop("site", {})
        data.setdefault("lat", site.get("lat"))
        data.setdefault("lon", site.get("lon"))
        crs = str(data.pop("crs", "") or "")
        if crs.upper().startswith("EPSG:"):
            data["epsg"] = int(crs.split(":", 1)[1])
        for key in LEGACY_KEYS:
            data.pop(key, None)
        options = dict(data.get("options") or {})
        for key in LEGACY_OPTIONS:
            options.pop(key, None)
        known_opts = set(Options.__dataclass_fields__)
        data["options"] = Options(**{k: v for k, v in options.items() if k in known_opts})
        data["focus_areas"] = [FocusArea(**f) for f in (data.get("focus_areas") or [])]
        mesh_fields = set(MeshSpec.__dataclass_fields__)
        meshes = []
        for raw in data.get("meshes") or []:
            m = {k: v for k, v in raw.items() if k in mesh_fields}
            # Legacy project.yaml often stored 0/1 (anything under the old cap of 10).
            # Bump those to the default of 10. Counts up to SMOOTHING_MAX_CAP are kept.
            n = int(m.get("smoothing_iterations", 10) or 0)
            if n < 10:
                m["smoothing_iterations"] = 10
            # Old YAML used interior_points only; 0 target size means derive h from that count at build.
            if "target_element_size_m" not in raw and "interior_points" in raw:
                m["target_element_size_m"] = 0.0
            meshes.append(MeshSpec(**m))
        data["meshes"] = meshes
        model_fields = set(ModelSpec.__dataclass_fields__)
        data["models"] = [
            ModelSpec(**{k: v for k, v in raw.items() if k in model_fields})
            for raw in (data.get("models") or [])
        ]
        data["data_files"] = [DataFile(**f) for f in (data.get("data_files") or [])]
        data["providers"] = list(data.get("providers") or [])
        known = set(cls.__dataclass_fields__)
        unknown = set(data) - known
        if unknown:
            raise ValueError(f"Unknown keys in project file: {sorted(unknown)}")
        project = cls(**data)
        project._infer_include_flags(options)
        return project

    def _feature_on_disk(self, kind: str) -> bool:
        """True when a previous download already wrote this conceptual piece."""
        root = self.output_path
        if kind == "streams":
            if (root / "1_data" / "streams" / "raw_streams.geojson").is_file():
                return True
            preview = self.mesh_root / "_streams"
            return preview.is_dir() and any(preview.glob("*.gpkg"))
        if kind == "lakes":
            return (self.surfaces_dir / "lakes.geojson").is_file()
        if kind == "dams":
            dams = root / "1_data" / "dams"
            return (dams / "control_structures.geojson").is_file() or (dams / "manual_dams.geojson").is_file()
        if kind == "climate":
            return (root / "1_data" / "climate" / "climate.json").is_file()
        return False

    def _infer_include_flags(self, raw: dict) -> None:
        """Old project files have no include flags. Data already on disk stays included."""
        if "include_streams" not in raw:
            self.options.include_streams = self._feature_on_disk("streams")
        if "include_lakes" not in raw:
            self.options.include_lakes = self._feature_on_disk("lakes")
        if "include_dams" not in raw:
            self.options.include_dams = self._feature_on_disk("dams")
        if "include_climate" not in raw:
            included = bool(raw.get("climate_retrieval")) or self._feature_on_disk("climate")
            self.options.include_climate = included
            self.options.climate_retrieval = included

    def save(self, path: Path | None = None) -> Path:
        path = Path(path) if path else self.yaml_path
        path.parent.mkdir(parents=True, exist_ok=True)
        # Another page may still hold a Project loaded before a mesh or focus was
        # written. Keep those records, and a built mesh that exists only as mesh.json.
        self._retain_disk_records(path)
        adopt_built_meshes(self)
        with open(path, "w", encoding="utf-8") as handle:
            yaml.safe_dump(self.to_dict(), handle, sort_keys=False, allow_unicode=True)
        return path

    def _retain_disk_records(self, path: Path) -> None:
        """Keep meshes, focus areas, and models that this object never loaded."""
        if not path.is_file():
            return
        try:
            data = yaml.safe_load(path.read_text(encoding="utf-8")) or {}
            stored = type(self).from_dict(data)
        except (OSError, ValueError, TypeError, yaml.YAMLError):
            return
        have_mesh = {spec.slug for spec in self.meshes}
        for spec in stored.meshes:
            if spec.slug not in have_mesh:
                self.meshes.append(spec)
        have_focus = {focus.slug for focus in self.focus_areas}
        for focus in stored.focus_areas:
            if focus.slug not in have_focus:
                self.focus_areas.append(focus)
        have_model = {model.slug for model in self.models}
        for model in stored.models:
            if model.slug not in have_model:
                self.models.append(model)

    @classmethod
    def load(cls, path: Path) -> "Project":
        path = Path(path)
        with open(path, encoding="utf-8") as handle:
            data = yaml.safe_load(handle) or {}
        project = cls.from_dict(data)
        project.rebase(path.resolve().parent)
        adopt_built_meshes(project)
        return project

    def rebase(self, folder: Path) -> None:
        """Move paths saved under another ``output_folder`` (a copied or cloned project) onto ``folder``."""
        old = Path(self.output_folder)
        new = Path(folder)
        if not self.output_folder or old == new:
            return

        def moved(value: str) -> str:
            if not value:
                return value
            try:
                return str(new / Path(value).relative_to(old))
            except ValueError:
                return value

        self.data_folder = moved(self.data_folder)
        self.boundary_file = moved(self.boundary_file)
        self.rough_area_file = moved(self.rough_area_file)
        for focus in self.focus_areas:
            focus.boundary_file = moved(focus.boundary_file)
        for spec in self.meshes:
            spec.fixed_points_file = moved(spec.fixed_points_file)
            spec.cln_xyz_file = moved(spec.cln_xyz_file)
        for data_file in self.data_files:
            data_file.path = moved(data_file.path)
        self.output_folder = str(new)


def adopt_built_meshes(project: "Project") -> list[MeshSpec]:
    """Add built meshes that are on disk under ``2_mesh`` but missing from ``project``.

    A focus-area save can rewrite ``project.yaml`` from a Project loaded before the
    mesh build, leaving ``meshes: []`` while ``2_mesh/<name>/mesh.json`` and the
    Grid Builder files are still there. The recharge page then has no mesh area and
    disables downstream-gauge recharge even though ``flows.json`` has a mean discharge.
    """
    root = project.mesh_root
    if not root.is_dir():
        return []
    known = {spec.slug for spec in project.meshes}
    mesh_fields = set(MeshSpec.__dataclass_fields__)
    added: list[MeshSpec] = []
    for summary in sorted(root.glob("*/mesh.json")):
        try:
            data = json.loads(summary.read_text(encoding="utf-8"))
        except (OSError, ValueError, TypeError):
            continue
        raw = data.get("mesh")
        if not isinstance(raw, dict):
            continue
        try:
            spec = MeshSpec(**{key: value for key, value in raw.items() if key in mesh_fields})
        except (TypeError, ValueError):
            continue
        if spec.slug in known or spec.status != "built":
            continue
        if not (summary.parent / f"{spec.slug}.grd").is_file():
            continue
        project.set_mesh(spec)
        known.add(spec.slug)
        added.append(spec)
    return added
