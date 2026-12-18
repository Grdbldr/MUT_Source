"""'Add streams (CLN)...' dialog: find rivers and attach as a CLN 1-D domain on a built GWF mesh."""

from __future__ import annotations

from pathlib import Path

from qgis.core import QgsApplication, QgsProject, QgsSettings
from qgis.gui import QgsFileWidget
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
    QSpinBox,
    QVBoxLayout,
)

from ..core.project import STREAM_SOURCES, MeshSpec, Project, StreamOptions
from ..core.qgis_project import (
    release_streams_preview,
    streams_layer,
)
from ..core.settings_persist import merge_mesh_streams
from ..core.streams import (
    SOURCE_LABELS,
    min_length_tooltip,
    project_boundary_area_km2,
    resolve_min_length_km,
)
from .focus_dialog import FocusAreaDialog
from .settings_ui import remember_name, select_combo_name
from .task import ClnExportTask, StreamsTask
from .wizard import SETTINGS, _spin


def _int_spin(lo: int, hi: int, value: int, step: int = 1, suffix: str = "") -> QSpinBox:
    box = QSpinBox()
    box.setRange(lo, hi)
    box.setSingleStep(step)
    box.setValue(value)
    if suffix:
        box.setSuffix(suffix)
    return box


class StreamsDialog(QDialog):
    def __init__(self, iface, embedded: bool = False) -> None:
        super().__init__(None if embedded else iface.mainWindow())
        self.iface = iface
        self.embedded = embedded
        self.ranking_donor = None
        self.setWindowTitle("MUT Model Builder: add streams (CLN)")
        self.resize(720, 640)
        self.project: Project | None = None
        self.stream_task: StreamsTask | None = None
        self.cln_task: ClnExportTask | None = None
        self._last_network = None

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Optional 1-D <b>CLN</b> rivers on a built ground-surface mesh. The mesh itself already "
            "carries rivers, lakes and dams for both GWF and SWF "
            "(<b>Defining the Template Mesh</b>). Use this only when those rivers should also be CLN conduits. "
            "Well screens are on this same section."
        )
        intro.setWordWrap(True)
        layout.addWidget(intro)

        form = QFormLayout()
        self.file_form = form
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Project files (*.yaml *.yml)")
        self.yaml.fileChanged.connect(self.load_project)
        form.addRow("Project file", self.yaml)
        self.name = QComboBox()
        self.name.setEditable(True)
        self.name.setInsertPolicy(QComboBox.InsertPolicy.NoInsert)
        self.name.lineEdit().setPlaceholderText("Built mesh name")
        self.name.setToolTip("Select a built mesh from the project (needs 2_mesh/<slug>/ with Grid Builder files)")
        self.name.currentTextChanged.connect(self.name_changed)
        form.addRow("Mesh name", self.name)
        layout.addLayout(form)

        layout.addWidget(self._streams_box())

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)

        row = QHBoxLayout()
        self.build_button = QPushButton("Attach streams as CLN")
        self.build_button.clicked.connect(self.attach_cln)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self.cancel)
        self.folder_button = QPushButton("Open mesh folder")
        self.folder_button.clicked.connect(self.open_folder)
        for w in (self.build_button, self.cancel_button, self.folder_button):
            row.addWidget(w)
        row.addStretch()
        layout.addLayout(row)
        self.progress = QProgressBar()
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        layout.addWidget(self.progress)
        layout.addWidget(self.log, 1)
        if embedded:
            self._hide_file_row()
        else:
            self.finished.connect(self._on_finished)

        start = None if embedded else (
            FocusAreaDialog.open_project_yaml() or QgsSettings().value(f"{SETTINGS}/streams_project", "", type=str)
        )
        if not start:
            start = QgsSettings().value(f"{SETTINGS}/mesh_project", "", type=str)
        if start and Path(start).is_file():
            self.yaml.setFilePath(str(start))
        self.update_buttons()

    def _hide_file_row(self) -> None:
        self.yaml.hide()
        label = self.file_form.labelForField(self.yaml)
        if label is not None:
            label.hide()

    def _on_finished(self, _result: int = 0) -> None:
        self.persist_settings()
        self.cleanup()

    def _streams_box(self) -> QGroupBox:
        box = QGroupBox("Stream options")
        form = QFormLayout(box)
        self.stream_form = form
        if self.embedded:
            flag = QLabel(
                "River source, levels, and names come from Defining the Template Mesh. "
                "Stream node spacing here is the CLN vertex spacing."
            )
            flag.setWordWrap(True)
            form.addRow(flag)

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
            "1 = the main river only (e.g. the Grand River); 2 = also the streams flowing into it; 3 = also their "
            "tributaries; ..."
        )
        form.addRow("Levels", self.stream_levels)
        self.stream_min_length = _spin(0, 1000, 5, 1, " km", 0.1)
        self.stream_min_length.setToolTip(min_length_tooltip(None))
        form.addRow("Minimum stream length", self.stream_min_length)
        self.stream_spacing = _spin(0, 100000, 0, 0, " m", 50)
        self.stream_spacing.setSpecialValueText("same as the boundary spacing")
        self.stream_spacing.setToolTip(
            "Distance between CLN vertices along the streams (default: boundary spacing)"
        )
        form.addRow("Stream node spacing", self.stream_spacing)
        self.main_river = QLineEdit()
        self.main_river.setPlaceholderText("optional, e.g. Grand River")
        self.main_river.setToolTip(
            "Name of the main river; at confluences the branch with this name is followed for level 1. "
            "Otherwise the branch with the most stream length upstream is followed."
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
        row.addWidget(self.find_button)
        row.addStretch()
        form.addRow(row)
        self.stream_summary = QLabel("")
        self.stream_summary.setWordWrap(True)
        form.addRow(self.stream_summary)
        self.stream_source_changed()
        if self.embedded:
            for widget in (
                self.stream_source,
                self.stream_levels,
                self.stream_min_length,
                self.main_river,
                self.include_canals,
                self.dem_threshold,
            ):
                widget.hide()
                label = form.labelForField(widget)
                if label is not None:
                    label.hide()
        return box

    def stream_source_changed(self) -> None:
        source = self.stream_source.currentData()
        self.dem_threshold.setEnabled(source == "dem")
        self.include_canals.setEnabled(source in ("auto", "osm"))

    def stream_options(self) -> StreamOptions:
        donor_fn = getattr(self, "ranking_donor", None)
        donor = donor_fn() if donor_fn is not None else None
        if donor is not None:
            return StreamOptions(
                source=donor.source,
                levels=donor.levels,
                min_length_km=donor.min_length_km,
                spacing_m=self.stream_spacing.value(),
                main_river=donor.main_river,
                include_canals=donor.include_canals,
                dem_threshold_km2=donor.dem_threshold_km2,
            )
        return StreamOptions(
            source=self.stream_source.currentData(),
            levels=self.stream_levels.value(),
            min_length_km=self.stream_min_length.value(),
            spacing_m=self.stream_spacing.value(),
            main_river=self.main_river.text().strip(),
            include_canals=self.include_canals.isChecked(),
            dem_threshold_km2=self.dem_threshold.value(),
        )

    def _apply_min_length(self, stored: float | None) -> None:
        area = project_boundary_area_km2(self.project) if self.project is not None else None
        self.stream_min_length.setToolTip(min_length_tooltip(area))
        self.stream_min_length.setValue(resolve_min_length_km(stored, area))

    def set_stream_options(self, opts: StreamOptions | None) -> None:
        self._apply_min_length(None if opts is None else opts.min_length_km)
        if opts is None:
            return
        self.stream_source.setCurrentIndex(max(0, self.stream_source.findData(opts.source)))
        self.stream_levels.setValue(opts.levels)
        self.stream_spacing.setValue(opts.spacing_m)
        self.main_river.setText(opts.main_river)
        self.include_canals.setChecked(opts.include_canals)
        self.dem_threshold.setValue(opts.dem_threshold_km2)

    def has_ranked_streams(self) -> bool:
        if self._last_network is not None:
            return True
        if self.project is None or not self.mesh_name():
            return False
        from ..core.cln_export import has_stream_geometry

        return has_stream_geometry(self.project, self.trial_spec())

    def find_streams(self) -> None:
        if self.project is None or self.busy():
            return
        if not self.mesh_name():
            QMessageBox.warning(self, "Streams", "Choose a built mesh name first.")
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

    def busy(self) -> bool:
        return any(t is not None for t in (self.stream_task, self.cln_task))

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)
        QgsApplication.processEvents()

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
        QgsSettings().setValue(f"{SETTINGS}/streams_project", path)
        self.project = project
        built = self._built_meshes(project)
        names = [m.name for m in built]
        self.name.blockSignals(True)
        self.name.clear()
        self.name.addItems(names)
        self.name.blockSignals(False)
        chosen = select_combo_name(self.name, names, "streams_last")
        if chosen:
            self.name_changed(chosen)
        else:
            self.refresh_summary()

    def name_changed(self, name: str) -> None:
        self._last_network = None
        name = name.strip()
        if name:
            remember_name("streams_last", name)
        spec = self.project.get_mesh(name) if self.project and name else None
        if spec is not None:
            self.set_stream_options(spec.streams)
        else:
            self._apply_min_length(None)
        self.refresh_summary()

    def persist_settings(self) -> None:
        """Write current stream options into project.yaml for the selected built mesh."""
        if self.project is None or not self.mesh_name():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None:
            return
        try:
            spec = merge_mesh_streams(existing, self.stream_options(), "cln")
            self.project.set_mesh(spec)
            self.project.save()
            remember_name("streams_last", spec.name)
        except (OSError, ValueError, TypeError):
            pass

    def trial_spec(self) -> MeshSpec:
        existing = self.project.get_mesh(self.mesh_name()) if self.project and self.mesh_name() else None
        if existing is None:
            return MeshSpec(
                name=self.mesh_name() or "mesh",
                streams=self.stream_options(),
                stream_mode="cln",
            )
        return MeshSpec(
            name=existing.name,
            boundary_spacing_m=existing.boundary_spacing_m,
            boundary_tolerance_m=existing.boundary_tolerance_m,
            target_element_size_m=existing.target_element_size_m,
            interior_points=existing.interior_points,
            smoothing_iterations=existing.smoothing_iterations,
            smoothing_tolerance_m=existing.smoothing_tolerance_m,
            fixed_points_file=existing.fixed_points_file,
            streams=self.stream_options(),
            stream_mode="cln",
            cln_xyz_file=existing.cln_xyz_file,
            swf_dam_cell_m=existing.swf_dam_cell_m,
            swf_lake_cell_m=existing.swf_lake_cell_m,
            swf_stream_cell_m=existing.swf_stream_cell_m,
            status=existing.status,
            created=existing.created,
        )

    def refresh_summary(self) -> None:
        self.update_buttons()
        if self.project is None:
            return
        built = self._built_meshes(self.project)
        existing = self.project.get_mesh(self.mesh_name()) if self.mesh_name() else None
        names = ", ".join(m.name for m in built) or "none"
        bits = [
            f"<b>{self.project.name}</b>",
            f"Built meshes: {names}",
        ]
        if existing is None and self.mesh_name():
            bits.append("<b>Mesh name is not a built mesh in this project.</b>")
        elif not built:
            bits.append("<b>No built meshes yet — build one under Defining the Template Mesh.</b>")
        elif existing is not None:
            bits.append(
                f"Selected: {existing.name} (stream_mode={existing.stream_mode or 'none'}); "
                f"folder {self.project.mesh_dir(existing)}"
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
        self.build_button.setEnabled(
            self.project is not None
            and not busy
            and bool(self.mesh_name())
            and mesh_built
            and self.has_ranked_streams()
        )
        self.find_button.setEnabled(self.project is not None and not busy and mesh_built)
        self.cancel_button.setEnabled(busy)
        self.folder_button.setEnabled(
            existing is not None and self.project is not None and self.project.mesh_dir(existing).exists()
        )

    def attach_cln(self) -> None:
        if self.project is None or not self.mesh_name() or self.busy():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None or existing.status != "built":
            QMessageBox.warning(
                self,
                "CLN",
                "Build the regional mesh first (New GWF mesh...), then attach streams as CLN.",
            )
            return
        spec = self.trial_spec()
        spec.stream_mode = "cln"
        if not self.has_ranked_streams():
            QMessageBox.warning(self, "CLN", "Find streams first, then attach as CLN.")
            return
        self.cln_task = ClnExportTask(self.project, spec, network=self._last_network)
        self.cln_task.message.connect(self.append)
        self.cln_task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.cln_task.completed.connect(self.on_cln)
        self.progress.setValue(0)
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.cln_task)

    def on_cln(self, ok: bool) -> None:
        task, self.cln_task = self.cln_task, None
        self.update_buttons()
        if task is None:
            return
        if not ok or task.result is None:
            self.append(task.error or "CLN export failed.")
            return
        self.project = task.project
        remember_name("streams_last", task.spec.name)
        snippet = task.result.outputs.get("snippet")
        if snippet is not None and snippet.exists():
            self.append(f"CLN MUT instructions: {snippet}")
            self.append(snippet.read_text(encoding="utf-8"))
        self.refresh_summary()

    def cancel(self) -> None:
        tasks = [t for t in (self.stream_task, self.cln_task) if t is not None]
        if not tasks:
            return
        if not getattr(self, "_cancel_logged", False):
            self.append("Cancel requested — stopping after the current step…")
            self._cancel_logged = True
        for task in tasks:
            task.cancel()

    def open_folder(self) -> None:
        spec = self.project.get_mesh(self.mesh_name()) if self.project else None
        if spec is not None:
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(self.project.mesh_dir(spec))))

    def cleanup(self) -> None:
        self.cancel()
