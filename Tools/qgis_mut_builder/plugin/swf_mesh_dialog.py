"""'New SWF mesh...' dialog: streams, lakes and dams with target sizes; refine a copy of a built GWF mesh."""

from __future__ import annotations

from pathlib import Path

from qgis.core import QgsApplication, QgsProject, QgsSettings
from qgis.gui import QgsFileWidget
from qgis.PyQt.QtCore import QUrl
from qgis.PyQt.QtGui import QDesktopServices
from qgis.PyQt.QtWidgets import (
    QButtonGroup,
    QCheckBox,
    QComboBox,
    QDialog,
    QFormLayout,
    QGroupBox,
    QHBoxLayout,
    QLabel,
    QLineEdit,
    QMessageBox,
    QPlainTextEdit,
    QProgressBar,
    QPushButton,
    QRadioButton,
    QSpinBox,
    QVBoxLayout,
)

from ..core.project import STREAM_SOURCES, MeshSpec, Project, StreamOptions
from ..core.qgis_project import (
    bind_open_qgz,
    populate_dams,
    populate_mesh,
    refresh_qgz,
    release_dam_layers,
    release_mesh_layers,
    release_streams_preview,
    streams_layer,
)
from ..core.settings_persist import merge_swf_refine
from ..core.streams import (
    SOURCE_LABELS,
    min_length_tooltip,
    project_boundary_area_km2,
    resolve_min_length_km,
)
from ..core.swf_refine import swf_mesh_dir, swf_mesh_ready
from .focus_dialog import FocusAreaDialog
from .settings_ui import remember_name, select_combo_name
from .task import DamsTask, MeshTask, StreamMapTask, StreamsTask, SwfMeshTask
from .wizard import SETTINGS, _spin


def _int_spin(lo: int, hi: int, value: int, step: int = 1, suffix: str = "") -> QSpinBox:
    box = QSpinBox()
    box.setRange(lo, hi)
    box.setSingleStep(step)
    box.setValue(value)
    if suffix:
        box.setSuffix(suffix)
    return box


class SwfMeshDialog(QDialog):
    def __init__(self, iface) -> None:
        super().__init__(iface.mainWindow())
        self.iface = iface
        self.setWindowTitle("MUT Model Builder: new SWF mesh")
        self.resize(760, 820)
        self.project: Project | None = None
        self.task: MeshTask | None = None
        self.stream_task: StreamsTask | None = None
        self.map_task: StreamMapTask | None = None
        self.dams_task: DamsTask | None = None
        self.swf_task: SwfMeshTask | None = None
        self._last_network = None

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Builds a refined <b>SWF</b> mesh (<tt>2_mesh/&lt;name&gt;_swf/</tt>) from an existing "
            "<b>GWF</b> mesh without rewriting the regional triangulation. Define streams, use the lakes "
            "from the regional run, optionally find dams, set target element sizes, then click "
            "<b>Build SWF mesh</b>. Map streams onto the mesh for SWF .nchos, or rebuild the GWF mesh "
            "with embedded stream edges first. For a 1-D CLN network use <b>Add streams (CLN)...</b>."
        )
        intro.setWordWrap(True)
        layout.addWidget(intro)

        form = QFormLayout()
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Project files (*.yaml *.yml)")
        self.yaml.fileChanged.connect(self.load_project)
        form.addRow("Project file", self.yaml)
        self.name = QComboBox()
        self.name.setEditable(True)
        self.name.setInsertPolicy(QComboBox.InsertPolicy.NoInsert)
        self.name.lineEdit().setPlaceholderText("Built GWF mesh name")
        self.name.setToolTip("Select a built GWF mesh (needs 2_mesh/<slug>/ with Grid Builder files)")
        self.name.currentTextChanged.connect(self.name_changed)
        form.addRow("GWF mesh", self.name)
        layout.addLayout(form)

        layout.addWidget(self._streams_box())
        layout.addWidget(self._lakes_box())
        layout.addWidget(self._dams_box())

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)

        row = QHBoxLayout()
        self.build_button = QPushButton("Build SWF mesh")
        self.build_button.clicked.connect(self.build_swf)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self.cancel)
        self.folder_button = QPushButton("Open SWF mesh folder")
        self.folder_button.clicked.connect(self.open_folder)
        for w in (self.build_button, self.cancel_button, self.folder_button):
            row.addWidget(w)
        row.addStretch()
        layout.addLayout(row)
        self.activity = QLabel("")
        self.activity.setWordWrap(True)
        self.progress = QProgressBar()
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        layout.addWidget(self.activity)
        layout.addWidget(self.progress)
        layout.addWidget(self.log, 1)
        self.finished.connect(self._on_finished)

        start = FocusAreaDialog.open_project_yaml() or QgsSettings().value(f"{SETTINGS}/swf_mesh_project", "", type=str)
        if not start:
            start = QgsSettings().value(f"{SETTINGS}/mesh_project", "", type=str)
        if start and Path(start).is_file():
            self.yaml.setFilePath(str(start))
        self.update_buttons()

    def _on_finished(self, _result: int = 0) -> None:
        self.persist_settings()
        self.cleanup()

    def _streams_box(self) -> QGroupBox:
        box = QGroupBox("Streams")
        form = QFormLayout(box)

        self.mode_mapped = QRadioButton("Map onto GWF mesh for SWF (.nchos, no remesh)")
        self.mode_mapped.setToolTip(
            "Snaps ranked streams onto existing mesh nodes and writes .nchos for SWF choose cells from gb nodes."
        )
        self.mode_embedded = QRadioButton("Rebuild GWF mesh with embedded stream edges")
        self.mode_embedded.setToolTip(
            "Rebuilds the regional Delaunay mesh with nodes and constrained edges along rivers first; "
            "then Build SWF mesh can refine lakes/dams/streams on that triangulation."
        )
        self.mode_mapped.setChecked(True)
        self.mode_group = QButtonGroup(box)
        self.mode_group.addButton(self.mode_mapped)
        self.mode_group.addButton(self.mode_embedded)
        form.addRow(self.mode_mapped)
        form.addRow(self.mode_embedded)
        self.mode_group.buttonClicked.connect(lambda _b: self.update_buttons())

        self.stream_source = QComboBox()
        for key in STREAM_SOURCES:
            self.stream_source.addItem(SOURCE_LABELS[key], key)
        self.stream_source.setToolTip(
            "Automatic tries the Ontario Hydro Network (Ontario), USGS NHDPlus HR (United States), then OpenStreetMap. "
            "'From the regional DEM' extracts streams from ground_top.tif with GRASS r.stream.extract."
        )
        self.stream_source.currentIndexChanged.connect(self.stream_source_changed)
        form.addRow("Source", self.stream_source)
        self.stream_levels = _int_spin(1, 6, 2)
        self.stream_levels.setToolTip(
            "1 = the main river only; 2 = also tributaries; 3 = also their tributaries; ..."
        )
        form.addRow("Levels", self.stream_levels)
        self.stream_min_length = _spin(0, 1000, 5, 1, " km", 0.1)
        self.stream_min_length.setToolTip(min_length_tooltip(None))
        form.addRow("Minimum stream length", self.stream_min_length)
        self.stream_cell = _spin(1, 100000, 200, 0, " m", 50)
        self.stream_cell.setToolTip("Target SWF element size along ranked streams (default 200 m)")
        form.addRow("Stream cell size", self.stream_cell)
        self.main_river = QLineEdit()
        self.main_river.setPlaceholderText("optional, e.g. Grand River")
        self.main_river.setToolTip(
            "Name of the main river; at confluences the branch with this name is followed for level 1."
        )
        form.addRow("Main river name", self.main_river)
        self.include_canals = QCheckBox("Include canals (OpenStreetMap)")
        form.addRow("", self.include_canals)
        self.dem_threshold = _spin(0.01, 100000, 10, 2, " km2", 1)
        self.dem_threshold.setToolTip("Smallest drainage area that starts a stream when extracting from the DEM")
        form.addRow("DEM stream threshold", self.dem_threshold)

        row = QHBoxLayout()
        self.find_button = QPushButton("Find streams")
        self.find_button.setToolTip("Download or extract the streams, rank them into levels and show them on the map")
        self.find_button.clicked.connect(self.find_streams)
        self.prep_button = QPushButton("Map streams to mesh")
        self.prep_button.clicked.connect(self.prepare_streams)
        row.addWidget(self.find_button)
        row.addWidget(self.prep_button)
        row.addStretch()
        form.addRow(row)
        self.stream_summary = QLabel("")
        self.stream_summary.setWordWrap(True)
        form.addRow(self.stream_summary)
        self.stream_source_changed()
        return box

    def _lakes_box(self) -> QGroupBox:
        box = QGroupBox("Lakes")
        form = QFormLayout(box)
        self.lake_status = QLabel("Open a project file.")
        self.lake_status.setWordWrap(True)
        form.addRow(self.lake_status)
        self.lake_cell = _spin(1, 100000, 200, 0, " m", 50)
        self.lake_cell.setToolTip("Target SWF element size inside lakes and along the shoreline (default 200 m)")
        form.addRow("Lake cell size", self.lake_cell)
        return box

    def _dams_box(self) -> QGroupBox:
        box = QGroupBox("Dams")
        form = QFormLayout(box)
        self.dam_status = QLabel("Open a project file.")
        self.dam_status.setWordWrap(True)
        form.addRow(self.dam_status)
        self.dam_refresh = QCheckBox("Refresh downloaded inventories")
        self.dam_refresh.setToolTip(
            "Ignore cached Ontario Dam Inventory, OpenStreetMap, Hydro Network and GRCA level files"
        )
        form.addRow("", self.dam_refresh)
        self.dam_cell = _spin(1, 100000, 50, 0, " m", 5)
        self.dam_cell.setToolTip("Target SWF element size in a band along the dam embankment (default 50 m)")
        form.addRow("Dam cell size", self.dam_cell)
        self.dams_button = QPushButton("Find dams")
        self.dams_button.setToolTip(
            "Search the model boundary for dams, weirs and lock gates and estimate control stage and invert"
        )
        self.dams_button.clicked.connect(self.find_dams)
        form.addRow(self.dams_button)
        return box

    def stream_source_changed(self) -> None:
        source = self.stream_source.currentData()
        self.dem_threshold.setEnabled(source == "dem")
        self.include_canals.setEnabled(source in ("auto", "osm"))

    def stream_options(self) -> StreamOptions:
        existing = self.project.get_mesh(self.mesh_name()) if self.project and self.mesh_name() else None
        # GWF stream node spacing (0 = boundary spacing) stays separate from SWF stream cell size.
        spacing = existing.streams.spacing_m if existing and existing.streams is not None else 0.0
        return StreamOptions(
            source=self.stream_source.currentData(),
            levels=self.stream_levels.value(),
            min_length_km=self.stream_min_length.value(),
            spacing_m=spacing,
            main_river=self.main_river.text().strip(),
            include_canals=self.include_canals.isChecked(),
            dem_threshold_km2=self.dem_threshold.value(),
        )

    def _apply_min_length(self, stored: float | None) -> None:
        area = project_boundary_area_km2(self.project) if self.project is not None else None
        self.stream_min_length.setToolTip(min_length_tooltip(area))
        self.stream_min_length.setValue(resolve_min_length_km(stored, area))

    def set_stream_options(self, opts: StreamOptions | None, stream_mode: str = "mapped") -> None:
        if stream_mode == "embedded":
            self.mode_embedded.setChecked(True)
        else:
            self.mode_mapped.setChecked(True)
        self._apply_min_length(None if opts is None else opts.min_length_km)
        if opts is None:
            return
        self.stream_source.setCurrentIndex(max(0, self.stream_source.findData(opts.source)))
        self.stream_levels.setValue(opts.levels)
        self.main_river.setText(opts.main_river)
        self.include_canals.setChecked(opts.include_canals)
        self.dem_threshold.setValue(opts.dem_threshold_km2)

    def stream_prep_mode(self) -> str:
        return "embedded" if self.mode_embedded.isChecked() else "mapped"

    def has_ranked_streams(self) -> bool:
        if self._last_network is not None:
            return True
        if self.project is None or not self.mesh_name():
            return False
        from ..core.cln_export import has_stream_geometry

        return has_stream_geometry(self.project, self.trial_spec())

    def busy(self) -> bool:
        return any(
            t is not None for t in (self.task, self.stream_task, self.map_task, self.dams_task, self.swf_task)
        )

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)
        status = " ".join(text.split())
        if status:
            if len(status) > 180:
                status = status[:177] + "..."
            self.activity.setText(status)
        QgsApplication.processEvents()

    def _arm_progress(self, activity: str) -> None:
        self.activity.setText(activity)
        self.progress.setValue(0)

    def mesh_name(self) -> str:
        return self.name.currentText().strip()

    def _built_meshes(self, project: Project) -> list:
        out = []
        for m in project.meshes:
            if m.status == "built" and (project.mesh_dir(m) / f"{m.slug}.grd").exists():
                out.append(m)
        return out

    def load_project(self, path: str) -> None:
        self.project = None
        self._last_network = None
        self.name.blockSignals(True)
        self.name.clear()
        self.name.blockSignals(False)
        if not path or not Path(path).is_file():
            self.summary.setText("Open a project file.")
            self.update_buttons()
            return
        try:
            project = Project.load(Path(path))
        except (OSError, ValueError, TypeError) as exc:
            self.summary.setText(f"Could not read {path}: {exc}")
            self.update_buttons()
            return
        QgsSettings().setValue(f"{SETTINGS}/swf_mesh_project", path)
        self.project = project
        built = self._built_meshes(project)
        names = [m.name for m in built]
        self.name.blockSignals(True)
        self.name.clear()
        self.name.addItems(names)
        self.name.blockSignals(False)
        chosen = select_combo_name(self.name, names, "swf_mesh_last")
        if chosen:
            self.name_changed(chosen)
        else:
            self.refresh_summary()

    def name_changed(self, name: str) -> None:
        self._last_network = None
        name = name.strip()
        if name:
            remember_name("swf_mesh_last", name)
        spec = self.project.get_mesh(name) if self.project and name else None
        if spec is not None:
            mode = spec.stream_mode if spec.stream_mode in ("mapped", "embedded") else "mapped"
            self.set_stream_options(spec.streams, mode)
            for box, value in (
                (self.stream_cell, spec.swf_stream_cell_m),
                (self.lake_cell, spec.swf_lake_cell_m),
                (self.dam_cell, spec.swf_dam_cell_m),
            ):
                box.blockSignals(True)
                box.setValue(value)
                box.blockSignals(False)
        else:
            self._apply_min_length(None)
        self.refresh_summary()

    def persist_settings(self) -> None:
        if self.project is None or not self.mesh_name():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None:
            return
        try:
            spec = merge_swf_refine(
                existing,
                swf_stream_cell_m=self.stream_cell.value(),
                swf_lake_cell_m=self.lake_cell.value(),
                swf_dam_cell_m=self.dam_cell.value(),
                streams=self.stream_options(),
                stream_mode=self.stream_prep_mode(),
            )
            self.project.set_mesh(spec)
            self.project.save()
            remember_name("swf_mesh_last", spec.name)
        except (OSError, ValueError, TypeError):
            pass

    def trial_spec(self) -> MeshSpec:
        existing = self.project.get_mesh(self.mesh_name()) if self.project and self.mesh_name() else None
        if existing is None:
            return MeshSpec(
                name=self.mesh_name() or "mesh",
                streams=self.stream_options(),
                stream_mode=self.stream_prep_mode(),
                swf_stream_cell_m=self.stream_cell.value(),
                swf_lake_cell_m=self.lake_cell.value(),
                swf_dam_cell_m=self.dam_cell.value(),
            )
        return merge_swf_refine(
            existing,
            swf_stream_cell_m=self.stream_cell.value(),
            swf_lake_cell_m=self.lake_cell.value(),
            swf_dam_cell_m=self.dam_cell.value(),
            streams=self.stream_options(),
            stream_mode=self.stream_prep_mode(),
        )

    def refresh_summary(self) -> None:
        self.update_buttons()
        if self.project is None:
            self.lake_status.setText("Open a project file.")
            self.dam_status.setText("Open a project file.")
            return
        lakes = self.project.surfaces_dir / "lakes.geojson"
        if lakes.is_file():
            self.lake_status.setText(f"Lakes from regional run: <tt>{lakes}</tt>")
        else:
            self.lake_status.setText(
                "<b>No lakes.geojson yet</b> — run <b>New hydrogeological model...</b> with lake bathymetry first "
                "(stream-only SWF mesh is still possible)."
            )
        inventory = self.project.output_path / "1_data" / "dams" / "control_structures.geojson"
        if inventory.is_file():
            self.dam_status.setText(f"Dam inventory: <tt>{inventory}</tt>")
        else:
            self.dam_status.setText("No dam inventory yet — click <b>Find dams</b> when control stages are needed.")

        built = self._built_meshes(self.project)
        existing = self.project.get_mesh(self.mesh_name()) if self.mesh_name() else None
        names = ", ".join(m.name for m in built) or "none"
        bits = [f"<b>{self.project.name}</b>", f"Built GWF meshes: {names}"]
        if existing is None and self.mesh_name():
            bits.append("<b>Mesh name is not a built GWF mesh in this project.</b>")
        elif not built:
            bits.append("<b>No built GWF meshes yet — use New GWF mesh... first.</b>")
        elif existing is not None:
            swf = "ready" if swf_mesh_ready(self.project, existing) else "not built"
            bits.append(
                f"Selected: {existing.name}; SWF mesh {swf}; folder {self.project.mesh_dir(existing)}"
            )
        self.summary.setText("<br>".join(bits))

    def update_buttons(self) -> None:
        if not hasattr(self, "build_button"):
            return
        busy = self.busy()
        existing = self.project.get_mesh(self.mesh_name()) if self.project and self.mesh_name() else None
        mesh_built = (
            existing is not None
            and existing.status == "built"
            and self.project is not None
            and (self.project.mesh_dir(existing) / f"{existing.slug}.grd").exists()
        )
        self.prep_button.setText(
            "Rebuild GWF with streams" if self.stream_prep_mode() == "embedded" else "Map streams to mesh"
        )
        self.find_button.setEnabled(self.project is not None and not busy and mesh_built)
        self.prep_button.setEnabled(
            self.project is not None
            and not busy
            and mesh_built
            and (self.stream_prep_mode() == "embedded" or self.has_ranked_streams())
        )
        dams_ready = (
            self.project is not None
            and self.project.has_boundary
            and bool(self.project.boundary_file)
            and Path(self.project.boundary_file).is_file()
        )
        self.dams_button.setEnabled(dams_ready and not busy)
        self.build_button.setEnabled(self.project is not None and not busy and mesh_built)
        self.cancel_button.setEnabled(busy)
        folder_ok = False
        if existing is not None and self.project is not None:
            folder_ok = swf_mesh_dir(self.project, existing).exists()
        self.folder_button.setEnabled(folder_ok)

    def find_streams(self) -> None:
        if self.project is None or self.busy():
            return
        if not self.mesh_name():
            QMessageBox.warning(self, "Streams", "Choose a built GWF mesh name first.")
            return
        spec = self.trial_spec()
        self._cancel_logged = False
        release_streams_preview(QgsProject.instance(), self.project, spec)
        self.stream_task = StreamsTask(self.project, spec)
        self.stream_task.message.connect(self.append)
        self.stream_task.completed.connect(self.on_streams)
        self.stream_summary.setText("Searching for streams ...")
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.stream_task)

    def on_streams(self, ok: bool) -> None:
        task, self.stream_task = self.stream_task, None
        self.update_buttons()
        if task is None:
            return
        if not ok or task.network is None:
            self._last_network = None
            self.stream_summary.setText("No streams found; see the log.")
            self.append(task.error or "Stream search failed.")
            return
        self._last_network = task.network
        self.stream_summary.setText(task.network.describe().replace("\n", "<br>"))
        title = f"{task.spec.name} streams (preview)"
        qproject = QgsProject.instance()
        for old in qproject.mapLayersByName(title):
            qproject.removeMapLayer(old.id())
        layer = streams_layer(task.path, title)
        if layer.isValid():
            qproject.addMapLayer(layer)
        self.update_buttons()

    def prepare_streams(self) -> None:
        if self.stream_prep_mode() == "embedded":
            self.rebuild_with_streams()
        else:
            self.map_streams()

    def map_streams(self) -> None:
        if self.project is None or not self.mesh_name() or self.busy():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None or existing.status != "built":
            QMessageBox.warning(self, "Map streams", "Build the GWF mesh first (New GWF mesh...).")
            return
        if not self.has_ranked_streams():
            QMessageBox.warning(self, "Map streams", "Find streams first, then map onto the mesh.")
            return
        spec = self.trial_spec()
        spec.stream_mode = "mapped"
        self._cancel_logged = False
        release_mesh_layers(QgsProject.instance(), self.project, spec)
        self.map_task = StreamMapTask(self.project, spec, network=self._last_network)
        self.map_task.message.connect(self.append)
        self.map_task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.map_task.completed.connect(self.on_mapped)
        self._arm_progress("Mapping streams onto the GWF mesh…")
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.map_task)

    def rebuild_with_streams(self) -> None:
        if self.project is None or not self.mesh_name() or self.busy():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None or existing.status != "built":
            QMessageBox.warning(self, "Streams", "Choose a built GWF mesh first.")
            return
        answer = QMessageBox.question(
            self,
            "Mesh",
            f"Rebuild '{existing.name}' with embedded stream edges? This replaces the GWF triangulation.",
        )
        if answer != QMessageBox.StandardButton.Yes:
            return
        if self._last_network is None and not self.has_ranked_streams():
            QMessageBox.warning(self, "Streams", "Find streams first, then rebuild.")
            return
        spec = self.trial_spec()
        spec.stream_mode = "embedded"
        self._cancel_logged = False
        release_mesh_layers(QgsProject.instance(), self.project, spec)
        self.task = MeshTask(self.project, spec)
        self.task.message.connect(self.append)
        self.task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.task.completed.connect(self.on_rebuilt)
        self._arm_progress("Rebuilding the GWF mesh with stream edges…")
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.task)

    def find_dams(self) -> None:
        if self.dams_task is not None or self.project is None:
            return
        release_dam_layers(QgsProject.instance(), self.project)
        self.dams_task = DamsTask(self.project, refresh=self.dam_refresh.isChecked())
        self.dams_task.message.connect(self.append)
        self.dams_task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.dams_task.completed.connect(self.on_dams)
        self._arm_progress("Searching for dams and control structures…")
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.dams_task)

    def on_dams(self, ok: bool) -> None:
        task, self.dams_task = self.dams_task, None
        self.update_buttons()
        if task is None:
            return
        if not ok or task.result is None:
            self.append(task.error or "Dam search failed.")
            return
        populate_dams(QgsProject.instance(), task.project)
        bind_open_qgz(task.project)
        self.append(refresh_qgz(task.project))
        self.append(
            f"Done: {len(task.result.dams)} structure(s). "
            f"{sum(1 for dam in task.result.dams if dam.control_m is not None)} with a control stage."
        )
        self.refresh_summary()

    def build_swf(self) -> None:
        if self.project is None or not self.mesh_name() or self.busy():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None or existing.status != "built":
            QMessageBox.warning(self, "SWF mesh", "Choose a built GWF mesh first.")
            return
        spec = self.trial_spec()
        self.project.set_mesh(spec)
        self.project.save()
        self._cancel_logged = False
        release_mesh_layers(QgsProject.instance(), self.project, spec)
        self.swf_task = SwfMeshTask(self.project, spec)
        self.swf_task.message.connect(self.append)
        self.swf_task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.swf_task.completed.connect(self.on_swf_built)
        self._arm_progress("Building the SWF mesh…")
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.swf_task)

    def on_swf_built(self, ok: bool) -> None:
        task, self.swf_task = self.swf_task, None
        self.update_buttons()
        if task is None:
            return
        if not ok:
            self.append(task.error or "SWF mesh build failed (see warnings above).")
            self.refresh_summary()
            return
        self.append("Updating QGIS map layers…")
        populate_mesh(QgsProject.instance(), task.project, task.spec)
        try:
            self.append(refresh_qgz(task.project))
        except (RuntimeError, OSError, ValueError) as exc:
            self.append(str(exc))
        bind_open_qgz(task.project)
        self.project = task.project
        remember_name("swf_mesh_last", task.spec.name)
        self.append(f"SWF mesh folder: {swf_mesh_dir(task.project, task.spec)}")
        self.refresh_summary()

    def on_mapped(self, ok: bool) -> None:
        task, self.map_task = self.map_task, None
        self.update_buttons()
        if task is None:
            return
        if not ok or task.result is None:
            self.append(task.error or "Stream mapping failed.")
            return
        self.project = task.project
        remember_name("swf_mesh_last", task.spec.name)
        populate_mesh(QgsProject.instance(), task.project, task.spec)
        try:
            self.append(refresh_qgz(task.project))
        except (RuntimeError, OSError, ValueError) as exc:
            self.append(str(exc))
        bind_open_qgz(task.project)
        self.append(f"Mapped {task.result.n_stream_nodes:,} stream nodes on {task.result.n_paths} path(s)")
        self.refresh_summary()

    def on_rebuilt(self, ok: bool) -> None:
        task, self.task = self.task, None
        self.update_buttons()
        if task is None:
            return
        if not ok or task.result is None:
            self.append(task.error or "GWF mesh rebuild failed.")
            return
        self.append("Updating QGIS map layers…")
        populate_mesh(QgsProject.instance(), task.project, task.spec)
        try:
            self.append(refresh_qgz(task.project))
        except (RuntimeError, OSError, ValueError) as exc:
            self.append(str(exc))
        bind_open_qgz(task.project)
        self.project = task.project
        remember_name("swf_mesh_last", task.spec.name)
        self.append("GWF mesh rebuilt with embedded streams. Click Build SWF mesh to refine lakes/dams/streams.")
        self.refresh_summary()

    def cancel(self) -> None:
        tasks = [
            t
            for t in (self.task, self.stream_task, self.map_task, self.dams_task, self.swf_task)
            if t is not None
        ]
        if not tasks:
            return
        if not getattr(self, "_cancel_logged", False):
            self.append("Cancel requested — stopping after the current step…")
            self._cancel_logged = True
        for task in tasks:
            task.cancel()

    def open_folder(self) -> None:
        spec = self.project.get_mesh(self.mesh_name()) if self.project else None
        if spec is not None and self.project is not None:
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(swf_mesh_dir(self.project, spec))))

    def cleanup(self) -> None:
        self.cancel()
