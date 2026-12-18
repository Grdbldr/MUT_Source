"""'Ground surface mesh...' dialog: one triangulation for both the GWF and SWF domains."""

from __future__ import annotations

from pathlib import Path

from qgis.core import (
    QgsApplication,
    QgsCoordinateReferenceSystem,
    QgsCoordinateTransform,
    QgsCoordinateTransformContext,
    QgsGeometry,
    QgsMapLayerProxyModel,
    QgsProject,
    QgsSettings,
    QgsVectorFileWriter,
)
from qgis.gui import QgsFileWidget, QgsMapLayerComboBox
from qgis.PyQt.QtCore import Qt, QUrl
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
    QListWidget,
    QMessageBox,
    QPlainTextEdit,
    QProgressBar,
    QPushButton,
    QRadioButton,
    QScrollArea,
    QSpinBox,
    QVBoxLayout,
    QWidget,
)

from ..core.flow_control import DEFAULT_CONDUCTANCE
from ..core.manual_dams import (
    Z_MODE_CONSTANT,
    Z_MODE_DEM,
    ManualDam,
    apply_crest_to_mesh,
    load_manual_dams,
    normalize_mmdd,
    save_manual_dams,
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
    show_manual_dams,
    streams_layer,
)
from ..core.settings_persist import merge_mesh_gridding
from ..core.streams import (
    SOURCE_LABELS,
    min_length_tooltip,
    project_boundary_area_km2,
    resolve_min_length_km,
)
from .focus_dialog import FocusAreaDialog
from .map_digitize import DigitizeLineTool, DigitizePointTool
from .settings_ui import remember_name, select_combo_name
from .task import DamsTask, GroundMeshTask, StreamsTask
from .wizard import SETTINGS, _spin


def _mmdd_edit() -> QLineEdit:
    box = QLineEdit()
    box.setPlaceholderText("MM-DD")
    box.setMaxLength(5)
    box.setMaximumWidth(72)
    return box


def _mmdd_pair() -> tuple[QLineEdit, QLineEdit]:
    return _mmdd_edit(), _mmdd_edit()


def _mmdd_row(start: QLineEdit, end: QLineEdit) -> QWidget:
    row = QWidget()
    layout = QHBoxLayout(row)
    layout.setContentsMargins(0, 0, 0, 0)
    layout.addWidget(start)
    layout.addWidget(QLabel("to"))
    layout.addWidget(end)
    layout.addStretch(1)
    return row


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
        self._manual_dams: list[ManualDam] = []
        self._digitize_tool = None
        self._prev_map_tool = None
        self._manual_block = False

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Builds one 2D Delaunay mesh (<tt>2_mesh/&lt;name&gt;/</tt>) used for <b>both</b> the "
            "<b>GWF</b> and <b>SWF</b> domains, so they are coincident and have the same discretization "
            "at ground surface. Set a target size for the regional boundary and interior, and separate "
            "sizes for rivers, lakes, lake edges and dams. "
            "Observation points and water wells are included as fixed nodes "
            "when this mesh is built (rebuild after you add them). "
            "Manual dam crest vertices are fixed nodes in the triangulation, "
            "the same way stream nodes are."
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
        rows = [
            ("Regional boundary", self.spacing),
            ("Boundary simplification", self.tolerance),
            ("Regional interior", self.target_size),
            ("Rivers / streams", self.stream_cell),
            ("Lakes", self.lake_cell),
            ("Lake edges", self.lake_edge),
            ("Dams", self.dam_cell),
            ("Other fixed points", self.layer),
            ("... or fixed points file", self.file),
        ]
        if self.embedded:
            rows = [row for row in rows if row[1] not in (self.stream_cell, self.lake_cell, self.lake_edge, self.dam_cell)]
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
        self.stream_source = QComboBox()
        for key in STREAM_SOURCES:
            self.stream_source.addItem(SOURCE_LABELS[key], key)
        self.stream_source.currentIndexChanged.connect(self.stream_source_changed)
        form.addRow("Source", self.stream_source)
        self.stream_levels = _int_spin(1, 6, 2)
        self.stream_levels.setToolTip("1 = the main river only; 2 = also tributaries; ...")
        form.addRow("Levels", self.stream_levels)
        self.stream_min_length = _spin(0, 1000, 5, 1, " km", 0.1)
        self.stream_min_length.setToolTip(min_length_tooltip(None))
        form.addRow("Minimum stream length", self.stream_min_length)
        self.main_river = QLineEdit()
        self.main_river.setPlaceholderText("optional, e.g. Grand River")
        form.addRow("Main river name", self.main_river)
        self.include_canals = QCheckBox("Include canals (OpenStreetMap)")
        form.addRow("", self.include_canals)
        self.dem_threshold = _spin(0.01, 100000, 10, 2, " km2", 1)
        form.addRow("DEM stream threshold", self.dem_threshold)
        if self.embedded:
            form.addRow("Target element size", self.stream_cell)
        self.find_button = QPushButton("Find streams")
        self.find_button.clicked.connect(self.find_streams)
        form.addRow(self.find_button)
        self.stream_summary = QLabel("")
        self.stream_summary.setWordWrap(True)
        form.addRow(self.stream_summary)
        self.stream_source_changed()
        return box

    def _lakes_box(self) -> QGroupBox:
        box = QGroupBox("")
        form = QFormLayout(box)
        self.lake_status = QLabel("Open a project file.")
        self.lake_status.setWordWrap(True)
        form.addRow(self.lake_status)
        if self.embedded:
            form.addRow("Inside lakes", self.lake_cell)
            form.addRow("Shoreline", self.lake_edge)
        return box

    def _dams_box(self) -> QGroupBox:
        box = QGroupBox("")
        form = QFormLayout(box)
        if self.embedded:
            flag = QLabel(
                "Dam crests and operating levels are set on Conceptual Model, "
                "Dams and control structures. Apply crest elevations here after the mesh exists."
            )
            flag.setWordWrap(True)
            form.addRow(flag)
        self.dam_status = QLabel("Open a project file.")
        self.dam_status.setWordWrap(True)
        form.addRow(self.dam_status)
        # Inventory search stays on Conceptual Model Download. The standalone dialog still offers it.
        if self.embedded:
            self.dam_refresh = None
            self.dams_button = None
        else:
            self.dam_refresh = QCheckBox("Refresh downloaded inventories")
            form.addRow("", self.dam_refresh)
            self.dams_button = QPushButton("Find dams")
            self.dams_button.clicked.connect(self.find_dams)
            form.addRow(self.dams_button)
        if self.embedded:
            form.addRow("Target element size", self.dam_cell)

        manual = QGroupBox("Manual dam")
        manual_form = QFormLayout(manual)
        self.manual_list = QListWidget()
        self.manual_list.setVerticalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAsNeeded)
        self.manual_list.setUniformItemSizes(True)
        self.manual_list.ensurePolished()
        self.manual_list.addItem(" ")
        row_h = self.manual_list.sizeHintForRow(0)
        self.manual_list.clear()
        if row_h < 1:
            row_h = self.manual_list.fontMetrics().height() + 4
        self.manual_list.setFixedHeight(row_h * 3 + 2 * self.manual_list.frameWidth())
        self.manual_list.currentRowChanged.connect(self._manual_selection_changed)
        manual_form.addRow(self.manual_list)
        row = QHBoxLayout()
        self.manual_add = QPushButton("Add")
        self.manual_add.clicked.connect(self._manual_add)
        self.manual_remove = QPushButton("Remove")
        self.manual_remove.clicked.connect(self._manual_remove)
        row.addWidget(self.manual_add)
        row.addWidget(self.manual_remove)
        manual_form.addRow(row)
        self.manual_name = QLineEdit()
        self.manual_name.setPlaceholderText("e.g. Laurel Creek Dam")
        self.manual_name.editingFinished.connect(self._manual_fields_changed)
        manual_form.addRow("Name", self.manual_name)
        self.manual_lake = QLineEdit()
        self.manual_lake.setPlaceholderText("Optional lake name")
        self.manual_lake.editingFinished.connect(self._manual_fields_changed)
        manual_form.addRow("Lake", self.manual_lake)
        self.manual_winter = _spin(-1, 10000, -1, 2, " m", 0.1)
        self.manual_winter.setSpecialValueText("(none)")
        self.manual_winter.valueChanged.connect(self._manual_fields_changed)
        manual_form.addRow("Winter level", self.manual_winter)
        self.manual_winter_from, self.manual_winter_to = _mmdd_pair()
        self.manual_winter_from.editingFinished.connect(self._manual_fields_changed)
        self.manual_winter_to.editingFinished.connect(self._manual_fields_changed)
        manual_form.addRow("Winter from / to", _mmdd_row(self.manual_winter_from, self.manual_winter_to))
        self.manual_summer = _spin(-1, 10000, -1, 2, " m", 0.1)
        self.manual_summer.setSpecialValueText("(none)")
        self.manual_summer.valueChanged.connect(self._manual_fields_changed)
        manual_form.addRow("Summer level", self.manual_summer)
        self.manual_summer_from, self.manual_summer_to = _mmdd_pair()
        self.manual_summer_from.editingFinished.connect(self._manual_fields_changed)
        self.manual_summer_to.editingFinished.connect(self._manual_fields_changed)
        manual_form.addRow("Summer from / to", _mmdd_row(self.manual_summer_from, self.manual_summer_to))
        self.manual_conductance = _spin(1, 1.0e12, DEFAULT_CONDUCTANCE, 0, " m2/d", 100000)
        self.manual_conductance.valueChanged.connect(self._manual_fields_changed)
        manual_form.addRow("Drain conductance", self.manual_conductance)
        self.manual_z_dem = QRadioButton("From DEM (focus 1 m when available)")
        self.manual_z_const = QRadioButton("Top of dam")
        self.manual_z_dem.setChecked(True)
        z_group = QButtonGroup(manual)
        z_group.addButton(self.manual_z_dem)
        z_group.addButton(self.manual_z_const)
        self.manual_z_dem.toggled.connect(self._manual_z_mode_changed)
        manual_form.addRow(self.manual_z_dem)
        manual_form.addRow(self.manual_z_const)
        self.manual_z_value = _spin(-1, 10000, -1, 2, " m", 0.1)
        self.manual_z_value.setSpecialValueText("(none)")
        self.manual_z_value.valueChanged.connect(self._manual_fields_changed)
        manual_form.addRow("Top of dam", self.manual_z_value)
        self.manual_digitize_crest = QPushButton("Digitize crest")
        self.manual_digitize_crest.clicked.connect(lambda: self._start_digitize("crest"))
        self.manual_digitize_spill = QPushButton("Digitize spill point")
        self.manual_digitize_spill.clicked.connect(lambda: self._start_digitize("spill"))
        self.manual_digitize_return = QPushButton("Digitize return point")
        self.manual_digitize_return.clicked.connect(lambda: self._start_digitize("return"))
        manual_form.addRow(self.manual_digitize_crest)
        manual_form.addRow(self.manual_digitize_spill)
        manual_form.addRow(self.manual_digitize_return)
        self.manual_apply = QPushButton("Apply crest elevations")
        self.manual_apply.clicked.connect(self._apply_crest_elevations)
        self.manual_box = manual
        form.addRow(self.manual_apply)
        self.manual_status = QLabel("")
        self.manual_status.setWordWrap(True)
        manual_form.addRow(self.manual_status)
        form.addRow(manual)
        self._manual_z_mode_changed()
        return box

    def _smooth_box(self) -> QGroupBox:
        box = QGroupBox("Smoothing")
        form = QFormLayout(box)
        if self.embedded:
            flag = QLabel(
                "Laplacian smoothing of free nodes is a mesh-quality option."
            )
            flag.setWordWrap(True)
            form.addRow(flag)
        self.smooth_tol = _spin(0.001, 10, 0.01, 3, " m", 0.01)
        self.smooth_tol.setToolTip("Stop when the largest free-node move in a pass is below this. Boundary, dam and stream nodes stay fixed. Nodes generated around lakes are not fixed.")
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
        """True when Conceptual Model Download has written a ground surface.

        That step writes ``1_data/surfaces/ground_top.tif`` and loads it as the
        Ground surface layer. Either the file or that layer is enough for
        Find streams and Find dams.
        """
        if self.project is not None and (self.project.surfaces_dir / "ground_top.tif").is_file():
            return True
        for layer in QgsProject.instance().mapLayersByName("Ground surface"):
            if not layer.isValid():
                continue
            source = layer.source().split("|", 1)[0].strip()
            if source and Path(source).is_file():
                return True
        return False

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
            self._reload_manual_dams()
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
        self._reload_manual_dams()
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
                self.main_river.setText(opts.main_river)
                self.include_canals.setChecked(opts.include_canals)
                self.dem_threshold.setValue(opts.dem_threshold_km2)
            self.file.setFilePath(spec.fixed_points_file)
        stored = spec.streams.min_length_km if spec is not None and spec.streams is not None else None
        self._apply_min_length(stored)
        self.show_preview()

    def _apply_min_length(self, stored: float | None) -> None:
        area = project_boundary_area_km2(self.project) if self.project is not None else None
        self.stream_min_length.setToolTip(min_length_tooltip(area))
        self.stream_min_length.setValue(resolve_min_length_km(stored, area))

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
            else "<b>No lakes.geojson yet</b> — download the ground surface on Conceptual Model first."
        )
        inventory = self.project.output_path / "1_data" / "dams" / "control_structures.geojson"
        if inventory.is_file():
            dam_text = f"Dam inventory: <tt>{inventory}</tt>"
        elif self.embedded:
            dam_text = "No dam inventory yet — download dams on Conceptual Model."
        else:
            dam_text = "No dam inventory yet — click Find dams when control stages are needed."
        self.dam_status.setText(dam_text)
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
        # The mesh name sits on a later step. An existing ground_top.tif is enough.
        self.find_button.setEnabled(self.project is not None and not busy and surface)
        if self.dams_button is not None:
            dams_ready = (
                self.project is not None
                and self.project.has_boundary
                and bool(self.project.boundary_file)
                and Path(self.project.boundary_file).is_file()
            )
            self.dams_button.setEnabled(dams_ready and not busy and surface)
        has_manual = self._current_manual() is not None
        crest_ready = has_manual and len(self._current_manual().crest_xy) >= 2
        mesh_built = False
        if self.project is not None:
            mesh_built = any(m.status == "built" for m in self.project.meshes)
        for widget in (
            self.manual_add,
            self.manual_remove,
            self.manual_digitize_crest,
            self.manual_digitize_spill,
            self.manual_digitize_return,
        ):
            widget.setEnabled(self.project is not None and not busy)
        self.manual_remove.setEnabled(self.project is not None and not busy and has_manual)
        self.manual_digitize_crest.setEnabled(self.project is not None and not busy and has_manual)
        self.manual_digitize_spill.setEnabled(self.project is not None and not busy and has_manual)
        self.manual_digitize_return.setEnabled(self.project is not None and not busy and has_manual)
        self.manual_apply.setEnabled(self.project is not None and not busy and crest_ready and mesh_built)
        included_dams = not self.embedded or self.project is None or self.project.options.include_dams
        if not included_dams:
            for widget in (
                self.manual_add,
                self.manual_remove,
                self.manual_digitize_crest,
                self.manual_digitize_spill,
                self.manual_digitize_return,
                self.manual_apply,
            ):
                widget.setEnabled(False)
            if self.dams_button is not None:
                self.dams_button.setEnabled(False)
        included_streams = not self.embedded or self.project is None or self.project.options.include_streams
        if not included_streams:
            self.find_button.setEnabled(False)
        if self.embedded:
            if not included_streams:
                note = (
                    "Streams are not included. Turn Include on under Conceptual Model, "
                    "Streams and stream gauges. Downloaded lines stay on disk."
                )
            else:
                note = "Ranked rivers become mesh edges."
                if not surface:
                    note += " Find streams stays off until Conceptual Model has downloaded the ground surface."
            self.surface_note.setText(note)
        elif surface:
            self.surface_note.setText("")
        else:
            self.surface_note.setText(
                "Find streams and Find dams stay off until ground_top.tif is in this project. "
                "A mesh without rivers, lakes, or dams can be built before that."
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
        if self.project is None or self.busy() or not self._surface_ready():
            return
        if not self.mesh_name():
            self.name.setEditText("Regional")
        if not self.mesh_name():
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

    def _reload_manual_dams(self) -> None:
        self._manual_dams = load_manual_dams(self.project) if self.project is not None else []
        self._refresh_manual_list()
        if self.project is not None:
            show_manual_dams(QgsProject.instance(), self.project)

    def _refresh_manual_list(self) -> None:
        self._manual_block = True
        row = self.manual_list.currentRow()
        self.manual_list.clear()
        for dam in self._manual_dams:
            self.manual_list.addItem(dam.name or "(unnamed)")
        if 0 <= row < self.manual_list.count():
            self.manual_list.setCurrentRow(row)
        elif self.manual_list.count():
            self.manual_list.setCurrentRow(0)
        self._manual_block = False
        self._manual_selection_changed()

    def _current_manual(self) -> ManualDam | None:
        row = self.manual_list.currentRow()
        if row < 0 or row >= len(self._manual_dams):
            return None
        return self._manual_dams[row]

    def _manual_selection_changed(self, _row: int = -1) -> None:
        if self._manual_block:
            return
        dam = self._current_manual()
        self._manual_block = True
        if dam is None:
            self.manual_name.clear()
            self.manual_lake.clear()
            self.manual_winter.setValue(-1)
            self.manual_winter_from.clear()
            self.manual_winter_to.clear()
            self.manual_summer.setValue(-1)
            self.manual_summer_from.clear()
            self.manual_summer_to.clear()
            self.manual_conductance.setValue(DEFAULT_CONDUCTANCE)
            self.manual_z_dem.setChecked(True)
            self.manual_z_value.setValue(-1)
            self.manual_status.setText("")
        else:
            self.manual_name.setText(dam.name)
            self.manual_lake.setText(dam.lake)
            self.manual_winter.setValue(-1 if dam.winter_level_m is None else float(dam.winter_level_m))
            self.manual_winter_from.setText(dam.winter_from)
            self.manual_winter_to.setText(dam.winter_to)
            summer = dam.summer_level_m if dam.summer_level_m is not None else dam.control_m
            self.manual_summer.setValue(-1 if summer is None else float(summer))
            self.manual_summer_from.setText(dam.summer_from)
            self.manual_summer_to.setText(dam.summer_to)
            self.manual_conductance.setValue(
                DEFAULT_CONDUCTANCE if dam.conductance is None else float(dam.conductance)
            )
            if dam.z_mode == Z_MODE_CONSTANT:
                self.manual_z_const.setChecked(True)
            else:
                self.manual_z_dem.setChecked(True)
            top = dam.top_of_dam_m if dam.top_of_dam_m is not None else dam.z_constant_m
            self.manual_z_value.setValue(-1 if top is None else float(top))
            bits = []
            if len(dam.crest_xy) >= 2:
                bits.append(f"crest {len(dam.crest_xy)} vertices")
            if dam.spill_xy is not None:
                bits.append("spill set")
            if dam.return_xy is not None:
                bits.append("return set")
            self.manual_status.setText(", ".join(bits) if bits else "Digitize a crest polyline.")
        self._manual_block = False
        self._manual_z_mode_changed()
        self.update_buttons()

    def _manual_z_mode_changed(self, _checked: bool = False) -> None:
        constant = self.manual_z_const.isChecked()
        self.manual_z_value.setEnabled(constant)
        if not self._manual_block:
            self._manual_fields_changed()

    def _read_mmdd(self, box: QLineEdit) -> str:
        raw = box.text().strip()
        norm = normalize_mmdd(raw)
        if norm != raw:
            self._manual_block = True
            box.setText(norm)
            self._manual_block = False
        return norm

    def _manual_fields_changed(self) -> None:
        if self._manual_block:
            return
        dam = self._current_manual()
        if dam is None:
            return
        dam.name = self.manual_name.text().strip() or dam.name
        dam.lake = self.manual_lake.text().strip()
        dam.winter_level_m = None if self.manual_winter.value() < 0 else float(self.manual_winter.value())
        dam.winter_from = self._read_mmdd(self.manual_winter_from)
        dam.winter_to = self._read_mmdd(self.manual_winter_to)
        dam.summer_level_m = None if self.manual_summer.value() < 0 else float(self.manual_summer.value())
        dam.summer_from = self._read_mmdd(self.manual_summer_from)
        dam.summer_to = self._read_mmdd(self.manual_summer_to)
        dam.conductance = float(self.manual_conductance.value())
        dam.control_m = dam.summer_level_m if dam.summer_level_m is not None else dam.winter_level_m
        dam.top_of_dam_m = None if self.manual_z_value.value() < 0 else float(self.manual_z_value.value())
        dam.z_mode = Z_MODE_CONSTANT if self.manual_z_const.isChecked() else Z_MODE_DEM
        dam.z_constant_m = dam.top_of_dam_m if dam.z_mode == Z_MODE_CONSTANT else None
        self._persist_manual_dams()
        self._manual_block = True
        row = self.manual_list.currentRow()
        if 0 <= row < self.manual_list.count():
            self.manual_list.item(row).setText(dam.name or "(unnamed)")
        self._manual_block = False

    def _persist_manual_dams(self) -> None:
        if self.project is None:
            return
        save_manual_dams(self.project, self._manual_dams)
        show_manual_dams(QgsProject.instance(), self.project)

    def _manual_add(self) -> None:
        if self.project is None:
            QMessageBox.warning(self, "Manual dam", "Open a project first.")
            return
        base = "Manual dam"
        names = {d.name for d in self._manual_dams}
        name = base
        n = 2
        while name in names:
            name = f"{base} {n}"
            n += 1
        self._manual_dams.append(ManualDam(name=name))
        self._persist_manual_dams()
        self._refresh_manual_list()
        self.manual_list.setCurrentRow(len(self._manual_dams) - 1)

    def _manual_remove(self) -> None:
        row = self.manual_list.currentRow()
        if row < 0 or row >= len(self._manual_dams):
            return
        del self._manual_dams[row]
        self._persist_manual_dams()
        self._refresh_manual_list()

    def _stop_digitize(self) -> None:
        canvas = self.iface.mapCanvas()
        if self._digitize_tool is not None:
            try:
                self._digitize_tool.digitized.disconnect()
            except TypeError:
                pass
            if canvas.mapTool() is self._digitize_tool:
                canvas.unsetMapTool(self._digitize_tool)
            self._digitize_tool = None
        if self._prev_map_tool is not None:
            canvas.setMapTool(self._prev_map_tool)
            self._prev_map_tool = None

    def _start_digitize(self, kind: str) -> None:
        dam = self._current_manual()
        if dam is None:
            QMessageBox.warning(self, "Manual dam", "Add or select a manual dam first.")
            return
        self._manual_fields_changed()
        self._stop_digitize()
        canvas = self.iface.mapCanvas()
        self._prev_map_tool = canvas.mapTool()
        if kind == "crest":
            tool = DigitizeLineTool(canvas)
            self.manual_status.setText("Click crest vertices; right-click or double-click to finish.")
        else:
            tool = DigitizePointTool(canvas)
            label = "spill" if kind == "spill" else "return"
            self.manual_status.setText(f"Click the {label} point on the map.")
        tool.digitized.connect(lambda geom, k=kind: self._on_digitized(k, geom))
        self._digitize_tool = tool
        canvas.setMapTool(tool)

    def _geometry_in_model_crs(self, geom: QgsGeometry) -> QgsGeometry:
        """Copy of a canvas geometry in the model CRS. Same CRS is left unchanged."""
        source = self.iface.mapCanvas().mapSettings().destinationCrs()
        dest = QgsCoordinateReferenceSystem(f"EPSG:{self.project.epsg}")
        cloned = QgsGeometry(geom)
        if source == dest:
            return cloned
        cloned.transform(QgsCoordinateTransform(source, dest, QgsProject.instance()))
        return cloned

    def _on_digitized(self, kind: str, geom: QgsGeometry) -> None:
        self._stop_digitize()
        dam = self._current_manual()
        if dam is None or geom is None or geom.isEmpty():
            return
        if self.project is not None and self.project.epsg:
            try:
                geom = self._geometry_in_model_crs(geom)
            except Exception as exc:
                QMessageBox.warning(
                    self,
                    "Manual dam",
                    f"Could not store the digitized geometry in EPSG:{self.project.epsg}.\n{exc}",
                )
                return
        if kind == "crest":
            line = geom.asPolyline()
            if len(line) < 2:
                QMessageBox.warning(self, "Manual dam", "A crest needs at least two vertices.")
                return
            dam.crest_xy = [(float(p.x()), float(p.y())) for p in line]
        else:
            pt = geom.asPoint()
            xy = (float(pt.x()), float(pt.y()))
            if kind == "spill":
                dam.spill_xy = xy
            else:
                dam.return_xy = xy
        self._persist_manual_dams()
        self._manual_selection_changed()
        self.append(f"Manual dam '{dam.name}': {kind} updated.")

    def _apply_crest_elevations(self) -> None:
        dam = self._current_manual()
        if self.project is None or dam is None:
            return
        self._manual_fields_changed()
        if len(dam.crest_xy) < 2:
            QMessageBox.warning(self, "Apply crest elevations", "Digitize a crest polyline first.")
            return
        if dam.z_mode == Z_MODE_CONSTANT and dam.z_constant_m is None:
            QMessageBox.warning(self, "Apply crest elevations", "Set the constant crest elevation.")
            return
        spec = self.project.get_mesh(self.mesh_name()) if self.mesh_name() else None
        if spec is None or getattr(spec, "status", "") != "built":
            # Fall back to any built mesh
            built = [m for m in self.project.meshes if m.status == "built"]
            if not built:
                QMessageBox.warning(
                    self,
                    "Apply crest elevations",
                    "Build the ground surface mesh before applying crest elevations.",
                )
                return
            spec = built[0]
        try:
            info = apply_crest_to_mesh(self.project, spec, dam)
        except (OSError, ValueError, RuntimeError, TypeError) as exc:
            QMessageBox.warning(self, "Apply crest elevations", str(exc))
            self.append(str(exc))
            return
        text = (
            f"{info['dam']}: raised {info['nodes']} node(s) from {info['dem']}; "
            f"Z {info['z_min']:.3f}–{info['z_max']:.3f} m (snap {info['snap_m']:g} m). "
            "Write MUT project to put these elevations into GroundElevation.list."
        )
        self.manual_status.setText(text)
        self.append(text)

    def find_dams(self) -> None:
        if self.dams_task is not None or self.project is None or self.dams_button is None:
            return
        release_dam_layers(QgsProject.instance(), self.project)
        refresh = self.dam_refresh.isChecked() if self.dam_refresh is not None else False
        self.dams_task = DamsTask(self.project, refresh=refresh)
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
        show_manual_dams(QgsProject.instance(), task.project)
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
        self._stop_digitize()
        self.cancel()
