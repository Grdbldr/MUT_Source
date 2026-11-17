"""'Ground surface mesh...' dialog: one triangulation for both the GWF and SWF domains."""

from __future__ import annotations

from pathlib import Path

from qgis.core import (
    QgsApplication,
    QgsCoordinateTransformContext,
    QgsMapLayerProxyModel,
    QgsProject,
    QgsSettings,
    QgsVectorFileWriter,
)
from qgis.gui import QgsFileWidget, QgsMapLayerComboBox
from qgis.PyQt.QtCore import QUrl
from qgis.PyQt.QtGui import QDesktopServices
from qgis.PyQt.QtWidgets import (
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
    QScrollArea,
    QSpinBox,
    QVBoxLayout,
    QWidget,
)

from ..core.mesh import mesh_outputs, preview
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
from ..core.settings_persist import merge_mesh_gridding
from ..core.streams import SOURCE_LABELS
from .focus_dialog import FocusAreaDialog
from .settings_ui import remember_name, select_combo_name
from .task import DamsTask, GroundMeshTask, StreamsTask
from .wizard import SETTINGS, _spin


def _int_spin(lo: int, hi: int, value: int) -> QSpinBox:
    box = QSpinBox()
    box.setRange(lo, hi)
    box.setValue(value)
    return box


class GroundMeshDialog(QDialog):
    def __init__(self, iface, embedded: bool = False) -> None:
        super().__init__(None if embedded else iface.mainWindow())
        self.iface = iface
        self.embedded = embedded
        self.setWindowTitle("MUT Model Builder: ground surface mesh")
        self.resize(780, 860)
        self.project: Project | None = None
        self.task: GroundMeshTask | None = None
        self.stream_task: StreamsTask | None = None
        self.dams_task: DamsTask | None = None
        self._last_network = None

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Builds one 2D Delaunay mesh (<tt>2_mesh/&lt;name&gt;/</tt>) used for <b>both</b> the "
            "<b>GWF</b> and <b>SWF</b> domains, so they are coincident and have the same discretization "
            "at ground surface. Set a target size for the regional boundary and interior, and separate "
            "sizes for rivers, lakes, lake edges and dams. "
            "Observation points and water wells are included as fixed nodes "
            "when this mesh is built (rebuild after you add them)."
        )
        intro.setWordWrap(True)
        self.intro = intro
        layout.addWidget(intro)

        inner = QWidget()
        inner_layout = QVBoxLayout(inner)
        form = QFormLayout()
        self.file_form = form
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Project files (*.yaml *.yml)")
        self.yaml.fileChanged.connect(self.load_project)
        form.addRow("Project file", self.yaml)
        self.name = QComboBox()
        self.name.setEditable(True)
        self.name.setInsertPolicy(QComboBox.InsertPolicy.NoInsert)
        self.name.lineEdit().setPlaceholderText("Existing name or new, e.g. Regional")
        self.name.currentTextChanged.connect(self.name_changed)
        form.addRow("Mesh name", self.name)
        inner_layout.addLayout(form)
        self.sizes_box = self._sizes_box()
        self.streams_box = self._streams_box()
        self.lakes_box = self._lakes_box()
        self.dams_box = self._dams_box()
        self.smooth_box = self._smooth_box()
        inner_layout.addWidget(self.sizes_box)
        inner_layout.addWidget(self.streams_box)
        inner_layout.addWidget(self.lakes_box)
        inner_layout.addWidget(self.dams_box)
        inner_layout.addWidget(self.smooth_box)
        if embedded:
            self._hide_file_row()
            layout.addWidget(inner)
        else:
            scroll = QScrollArea()
            scroll.setWidgetResizable(True)
            scroll.setWidget(inner)
            layout.addWidget(scroll, 1)

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)

        row = QHBoxLayout()
        self.build_button = QPushButton("Build ground surface mesh")
        self.build_button.clicked.connect(self.build)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self.cancel)
        self.folder_button = QPushButton("Open mesh folder")
        self.folder_button.clicked.connect(self.open_folder)
        for widget in (self.build_button, self.cancel_button, self.folder_button):
            row.addWidget(widget)
        row.addStretch()
        layout.addLayout(row)
        self.progress = QProgressBar()
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        self.log.setMaximumHeight(160)
        layout.addWidget(self.progress)
        layout.addWidget(self.log)
        if not embedded:
            self.finished.connect(self._on_finished)

        start = None if embedded else (
            FocusAreaDialog.open_project_yaml() or QgsSettings().value(f"{SETTINGS}/mesh_project", "", type=str)
        )
        if start and Path(start).is_file():
            self.yaml.setFilePath(str(start))
        self.update_buttons()

    def _sizes_box(self) -> QGroupBox:
        box = QGroupBox("Target element sizes")
        self.spacing = _spin(1, 100000, 300, 1, " m", 50)
        self.spacing.setToolTip("Distance between fixed points along the model boundary (and around any holes)")
        self.tolerance = _spin(0, 10000, 0, 1, " m", 10)
        self.tolerance.setSpecialValueText("0 (follow the boundary exactly)")
        self.tolerance.setToolTip("0 keeps every model-boundary vertex. A positive value removes finer boundary detail.")
        self.target_size = _spin(1, 100000, 500, 1, " m", 50)
        self.target_size.setToolTip("Target spacing of free points inside the boundary, away from rivers, lakes and dams")
        self.stream_cell = _spin(1, 100000, 200, 0, " m", 50)
        self.stream_cell.setToolTip("Target spacing along ranked rivers and streams")
        self.lake_cell = _spin(1, 100000, 200, 0, " m", 50)
        self.lake_cell.setToolTip("Target spacing inside lake polygons")
        self.lake_edge = _spin(1, 100000, 100, 0, " m", 10)
        self.lake_edge.setToolTip("Target spacing along the shoreline (the dam face uses the dam size)")
        self.dam_cell = _spin(1, 100000, 50, 0, " m", 5)
        self.dam_cell.setToolTip("Target spacing along the dam embankment")
        self.layer = QgsMapLayerComboBox()
        self.layer.setFilters(QgsMapLayerProxyModel.Filter.PointLayer)
        self.layer.setAllowEmptyLayer(True, "(none)")
        self.layer.setLayer(None)
        self.layer.setToolTip("Other fixed nodes (shafts, structures). Observation points and wells are added automatically.")
        self.file = QgsFileWidget()
        self.file.setFilter("Vector files (*.shp *.gpkg *.geojson *.json *.csv);;All files (*)")
        rows = (
            ("Regional boundary", self.spacing),
            ("Boundary simplification", self.tolerance),
            ("Regional interior", self.target_size),
            ("Rivers / streams", self.stream_cell),
            ("Lakes", self.lake_cell),
            ("Lake edges", self.lake_edge),
            ("Dams", self.dam_cell),
            ("Other fixed points", self.layer),
            ("... or fixed points file", self.file),
        )
        if self.embedded:
            columns = QHBoxLayout(box)
            left = QFormLayout()
            right = QFormLayout()
            columns.addLayout(left)
            columns.addLayout(right)
            split = (len(rows) + 1) // 2
            for caption, widget in rows[:split]:
                left.addRow(caption, widget)
            for caption, widget in rows[split:]:
                right.addRow(caption, widget)
        else:
            form = QFormLayout(box)
            for caption, widget in rows:
                form.addRow(caption, widget)
        for box_ in (self.spacing, self.target_size, self.tolerance):
            box_.valueChanged.connect(self.show_preview)
        return box

    def _streams_box(self) -> QGroupBox:
        box = QGroupBox("Rivers and streams")
        form = QFormLayout(box)
        self.surface_note = QLabel("")
        self.surface_note.setWordWrap(True)
        form.addRow(self.surface_note)
        if self.embedded:
            flag = QLabel(
                "Not a Chapter 3 instruction. Ranked rivers become mesh edges. "
                "Find streams stays off until the ground surface exists."
            )
            flag.setWordWrap(True)
            form.addRow(flag)
        self.stream_source = QComboBox()
        for key in STREAM_SOURCES:
            self.stream_source.addItem(SOURCE_LABELS[key], key)
        self.stream_source.currentIndexChanged.connect(self.stream_source_changed)
        form.addRow("Source", self.stream_source)
        self.stream_levels = _int_spin(1, 6, 2)
        self.stream_levels.setToolTip("1 = the main river only; 2 = also tributaries; ...")
        form.addRow("Levels", self.stream_levels)
        self.stream_min_length = _spin(0, 1000, 5, 1, " km", 1)
        form.addRow("Minimum stream length", self.stream_min_length)
        self.main_river = QLineEdit()
        self.main_river.setPlaceholderText("optional, e.g. Grand River")
        form.addRow("Main river name", self.main_river)
        self.include_canals = QCheckBox("Include canals (OpenStreetMap)")
        form.addRow("", self.include_canals)
        self.dem_threshold = _spin(0.01, 100000, 10, 2, " km2", 1)
        form.addRow("DEM stream threshold", self.dem_threshold)
        self.find_button = QPushButton("Find streams")
        self.find_button.clicked.connect(self.find_streams)
        form.addRow(self.find_button)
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
        return box

    def _dams_box(self) -> QGroupBox:
        box = QGroupBox("Dams")
        form = QFormLayout(box)
        if self.embedded:
            flag = QLabel(
                "Not a Chapter 3 instruction. Dam crests are mesh edges. "
                "The same inventory supplies SWF drain return under Boundary Conditions."
            )
            flag.setWordWrap(True)
            form.addRow(flag)
        self.dam_status = QLabel("Open a project file.")
        self.dam_status.setWordWrap(True)
        form.addRow(self.dam_status)
        self.dam_refresh = QCheckBox("Refresh downloaded inventories")
        form.addRow("", self.dam_refresh)
        self.dams_button = QPushButton("Find dams")
        self.dams_button.clicked.connect(self.find_dams)
        form.addRow(self.dams_button)
        return box

    def _smooth_box(self) -> QGroupBox:
        box = QGroupBox("Smoothing")
        form = QFormLayout(box)
        if self.embedded:
            flag = QLabel(
                "Not a Chapter 3 instruction. Laplacian smoothing of free nodes is a mesh-quality option."
            )
            flag.setWordWrap(True)
            form.addRow(flag)
        self.smooth_tol = _spin(0.001, 10, 0.01, 3, " m", 0.01)
        self.smooth_tol.setToolTip("Stop when the largest free-node move in a pass is below this. Boundary, shore, dam and stream nodes stay fixed.")
        form.addRow("Smoothing tolerance", self.smooth_tol)
        self.smooth_max = _int_spin(1, 100, 10)
        form.addRow("Max smoothing passes", self.smooth_max)
        return box

    def _on_finished(self, _result: int = 0) -> None:
        self.persist_settings()
        self.cleanup()

    def busy(self) -> bool:
        return any(task is not None for task in (self.task, self.stream_task, self.dams_task))

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)
        QgsApplication.processEvents()

    def _surface_ready(self) -> bool:
        return self.project is not None and (self.project.surfaces_dir / "ground_top.tif").is_file()

    def _hide_file_row(self) -> None:
        self.yaml.hide()
        label = self.file_form.labelForField(self.yaml)
        if label is not None:
            label.hide()

    def mesh_name(self) -> str:
        return self.name.currentText().strip()

    def stream_source_changed(self) -> None:
        source = self.stream_source.currentData()
        self.dem_threshold.setEnabled(source == "dem")
        self.include_canals.setEnabled(source in ("auto", "osm"))

    def stream_options(self) -> StreamOptions:
        return StreamOptions(
            source=self.stream_source.currentData() or "auto",
            levels=self.stream_levels.value(),
            min_length_km=self.stream_min_length.value(),
            spacing_m=self.stream_cell.value(),
            main_river=self.main_river.text().strip(),
            include_canals=self.include_canals.isChecked(),
            dem_threshold_km2=self.dem_threshold.value(),
        )

    def trial_spec(self) -> MeshSpec:
        existing = self.project.get_mesh(self.mesh_name()) if self.project and self.mesh_name() else None
        return merge_mesh_gridding(
            existing,
            name=self.mesh_name() or "mesh",
            boundary_spacing_m=self.spacing.value(),
            boundary_tolerance_m=self.tolerance.value(),
            target_element_size_m=self.target_size.value(),
            smoothing_iterations=self.smooth_max.value(),
            smoothing_tolerance_m=self.smooth_tol.value(),
            fixed_points_file=self.file.filePath().strip() or (existing.fixed_points_file if existing else ""),
            swf_stream_cell_m=self.stream_cell.value(),
            swf_lake_cell_m=self.lake_cell.value(),
            swf_lake_edge_cell_m=self.lake_edge.value(),
            swf_dam_cell_m=self.dam_cell.value(),
            streams=self.stream_options(),
            stream_mode=existing.stream_mode if existing else "none",
            coincident_surface=existing.coincident_surface if existing else False,
        )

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
        QgsSettings().setValue(f"{SETTINGS}/mesh_project", path)
        self.project = project
        names = [m.name for m in project.meshes]
        self.name.blockSignals(True)
        self.name.clear()
        self.name.addItems(names)
        self.name.blockSignals(False)
        chosen = select_combo_name(self.name, names, "mesh_last")
        if chosen:
            self.name_changed(chosen)
        else:
            self.show_preview()

    def name_changed(self, name: str) -> None:
        name = name.strip()
        if name:
            remember_name("mesh_last", name)
        spec = self.project.get_mesh(name) if self.project and name else None
        if spec is not None:
            edge = spec.swf_lake_edge_cell_m or 100.0
            for box, value in (
                (self.spacing, spec.boundary_spacing_m),
                (self.tolerance, spec.boundary_tolerance_m),
                (self.target_size, spec.target_element_size_m or 500.0),
                (self.stream_cell, spec.swf_stream_cell_m),
                (self.lake_cell, spec.swf_lake_cell_m),
                (self.lake_edge, edge),
                (self.dam_cell, spec.swf_dam_cell_m),
                (self.smooth_tol, spec.smoothing_tolerance_m),
                (self.smooth_max, spec.smoothing_iterations),
            ):
                box.blockSignals(True)
                box.setValue(value)
                box.blockSignals(False)
            if spec.streams is not None:
                opts = spec.streams
                self.stream_source.setCurrentIndex(max(0, self.stream_source.findData(opts.source)))
                self.stream_levels.setValue(opts.levels)
                self.stream_min_length.setValue(opts.min_length_km)
                self.main_river.setText(opts.main_river)
                self.include_canals.setChecked(opts.include_canals)
                self.dem_threshold.setValue(opts.dem_threshold_km2)
            self.file.setFilePath(spec.fixed_points_file)
        self.show_preview()

    def persist_settings(self) -> None:
        if self.project is None or not self.mesh_name():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None:
            return
        try:
            spec = self.trial_spec()
            spec.name = existing.name
            spec.status = existing.status
            spec.fixed_points_file = self.file.filePath().strip() or existing.fixed_points_file
            self.project.set_mesh(spec)
            self.project.save()
            remember_name("mesh_last", spec.name)
        except (OSError, ValueError, TypeError):
            pass

    def show_preview(self) -> None:
        self.update_buttons()
        if self.project is None:
            return
        lakes = self.project.surfaces_dir / "lakes.geojson"
        self.lake_status.setText(
            f"Lakes from the regional run: <tt>{lakes}</tt>"
            if lakes.is_file()
            else "<b>No lakes.geojson yet</b> — build the ground surface with lake bathymetry first."
        )
        inventory = self.project.output_path / "1_data" / "dams" / "control_structures.geojson"
        self.dam_status.setText(
            f"Dam inventory: <tt>{inventory}</tt>"
            if inventory.is_file()
            else "No dam inventory yet — click Find dams when control stages are needed."
        )
        try:
            info = preview(self.project, self.trial_spec())
        except (RuntimeError, ValueError) as exc:
            self.summary.setText(f"Boundary problem: {exc}")
            return
        existing = ", ".join(f"{m.name} ({m.status})" for m in self.project.meshes) or "none yet"
        self.summary.setText(
            f"<b>{self.project.name}</b>: {info['area_km2']:,.2f} km2, "
            f"about {info['boundary_points']:,} boundary points and "
            f"~{info['interior_points']:,} interior points at {info['interior_spacing_m']:,.0f} m "
            f"before rivers, lakes and dams are graded in.<br>"
            f"Meshes: {existing}."
        )

    def update_buttons(self) -> None:
        if not hasattr(self, "build_button"):
            return
        busy = self.busy()
        ready = self.project is not None and bool(self.mesh_name())
        surface = self._surface_ready()
        self.build_button.setEnabled(ready and not busy)
        self.find_button.setEnabled(ready and not busy and surface)
        dams_ready = (
            self.project is not None
            and self.project.has_boundary
            and bool(self.project.boundary_file)
            and Path(self.project.boundary_file).is_file()
        )
        self.dams_button.setEnabled(dams_ready and not busy and surface)
        if surface:
            self.surface_note.setText("")
        else:
            self.surface_note.setText(
                "Find streams and Find dams stay off until Groundwater Flow / Defining the Top Elevation "
                "has written ground_top.tif. A mesh without rivers, lakes, or dams can be built before that."
            )
        self.cancel_button.setEnabled(busy)
        existing = self.project.get_mesh(self.mesh_name()) if self.project and self.mesh_name() else None
        self.folder_button.setEnabled(existing is not None and self.project.mesh_dir(existing).exists())

    def fixed_points_file(self, spec: MeshSpec) -> str:
        layer = self.layer.currentLayer()
        if layer is None:
            return self.file.filePath().strip()
        folder = self.project.mesh_dir(spec)
        folder.mkdir(parents=True, exist_ok=True)
        path = folder / "fixed_points.gpkg"
        options = QgsVectorFileWriter.SaveVectorOptions()
        options.driverName = "GPKG"
        options.layerName = "fixed_points"
        error = QgsVectorFileWriter.writeAsVectorFormatV3(layer, str(path), QgsCoordinateTransformContext(), options)
        if error[0] != QgsVectorFileWriter.WriterError.NoError:
            raise RuntimeError(f"Could not copy {layer.name()} to {path}: {error[1]}")
        return str(path)

    def build(self) -> None:
        if self.project is None or not self.mesh_name() or self.busy():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is not None and existing.status == "built":
            answer = QMessageBox.question(self.window(), "Mesh", f"'{existing.name}' is already built. Replace it?")
            if answer != QMessageBox.StandardButton.Yes:
                return
        spec = self.trial_spec()
        try:
            copied = self.fixed_points_file(spec)
            if copied:
                spec.fixed_points_file = copied
        except RuntimeError as exc:
            QMessageBox.warning(self.window(), "Mesh", str(exc))
            return
        self._cancel_logged = False
        release_mesh_layers(QgsProject.instance(), self.project, spec)
        self.task = GroundMeshTask(self.project, spec)
        self.task.message.connect(self.append)
        self.task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.task.completed.connect(self.on_built)
        self.progress.setValue(0)
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.task)

    def on_built(self, ok: bool) -> None:
        task, self.task = self.task, None
        self.update_buttons()
        if task is None:
            return
        if not ok or task.result is None:
            self.append(task.error or "Ground surface mesh failed.")
            return
        self.append("Updating QGIS map layers…")
        populate_mesh(QgsProject.instance(), task.project, task.spec)
        try:
            self.append(refresh_qgz(task.project))
        except (RuntimeError, OSError, ValueError) as exc:
            self.append(str(exc))
        bind_open_qgz(task.project)
        self.project = task.project
        remember_name("mesh_last", task.spec.name)
        if self.name.findText(task.spec.name) < 0:
            self.name.blockSignals(True)
            self.name.addItem(task.spec.name)
            self.name.setEditText(task.spec.name)
            self.name.blockSignals(False)
        snippet = mesh_outputs(task.project, task.spec)["snippet"]
        if snippet.exists():
            self.append(snippet.read_text(encoding="utf-8"))
        self.show_preview()

    def find_streams(self) -> None:
        if self.project is None or self.busy() or not self.mesh_name():
            return
        spec = self.trial_spec()
        self.project.set_mesh(spec)
        self.project.save()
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
        if task is None or not ok or task.network is None:
            self._last_network = None
            self.stream_summary.setText("No streams found; see the log.")
            if task is not None:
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

    def find_dams(self) -> None:
        if self.dams_task is not None or self.project is None:
            return
        release_dam_layers(QgsProject.instance(), self.project)
        self.dams_task = DamsTask(self.project, refresh=self.dam_refresh.isChecked())
        self.dams_task.message.connect(self.append)
        self.dams_task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.dams_task.completed.connect(self.on_dams)
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.dams_task)

    def on_dams(self, ok: bool) -> None:
        task, self.dams_task = self.dams_task, None
        self.update_buttons()
        if task is None or not ok or task.result is None:
            if task is not None:
                self.append(task.error or "Dam search failed.")
            return
        populate_dams(QgsProject.instance(), task.project)
        bind_open_qgz(task.project)
        try:
            self.append(refresh_qgz(task.project))
        except (RuntimeError, OSError, ValueError) as exc:
            self.append(str(exc))
        self.append(
            f"Done: {len(task.result.dams)} structure(s). "
            f"{sum(1 for dam in task.result.dams if dam.control_m is not None)} with a control stage."
        )
        self.project = task.project
        self.show_preview()

    def cancel(self) -> None:
        for task in (self.task, self.stream_task, self.dams_task):
            if task is not None:
                task.cancel()

    def open_folder(self) -> None:
        spec = self.project.get_mesh(self.mesh_name()) if self.project else None
        if spec is not None:
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(self.project.mesh_dir(spec))))

    def cleanup(self) -> None:
        self.cancel()
