"""'New GWF mesh...' dialog: fixed boundary points, free interior lattice and a Delaunay triangle mesh for MUT."""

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
    QComboBox,
    QDialog,
    QFormLayout,
    QHBoxLayout,
    QLabel,
    QMessageBox,
    QPlainTextEdit,
    QProgressBar,
    QPushButton,
    QSpinBox,
    QVBoxLayout,
)

from ..core.mesh import mesh_outputs, preview
from ..core.project import MeshSpec, Project
from ..core.qgis_project import bind_open_qgz, populate_mesh, refresh_qgz, release_mesh_layers
from ..core.settings_persist import merge_mesh_gridding
from .focus_dialog import FocusAreaDialog
from .settings_ui import remember_name, select_combo_name
from .task import MeshTask
from .wizard import SETTINGS, _spin


def _int_spin(lo: int, hi: int, value: int, step: int = 1, suffix: str = "") -> QSpinBox:
    box = QSpinBox()
    box.setRange(lo, hi)
    box.setSingleStep(step)
    box.setValue(value)
    if suffix:
        box.setSuffix(suffix)
    return box


class MeshDialog(QDialog):
    def __init__(self, iface) -> None:
        super().__init__(iface.mainWindow())
        self.iface = iface
        self.setWindowTitle("MUT Model Builder: new GWF mesh")
        self.resize(720, 560)
        self.project: Project | None = None
        self.task: MeshTask | None = None

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Builds a 2D Delaunay triangle mesh of the regional model area (<tt>2_mesh/&lt;name&gt;/</tt>) for "
            "<b>GWF</b>. Points on the model boundary and optional user points are <b>fixed</b>; interior points "
            "(and later stream nodes that are not on the boundary) are <b>free</b> to move during smoothing. "
            "Pick an existing mesh name from the list to reuse its settings, or type a new name. "
            "For surface-water refinement (streams, lakes, dams) use <b>New SWF mesh...</b> after this mesh is built. "
            "For a 1-D CLN network use <b>Add streams (CLN)...</b>. MUT reads the mesh with <tt>2d mesh from gb</tt>; "
            "with <tt>nodal control volumes</tt> each point becomes a MODFLOW cell."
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
        self.name.lineEdit().setPlaceholderText("Existing name or new, e.g. Regional")
        self.name.setToolTip(
            "Select a mesh already listed in the project, or type a new name to create 2_mesh/<slug>/"
        )
        self.name.currentTextChanged.connect(self.name_changed)
        form.addRow("Mesh name", self.name)
        self.spacing = _spin(1, 100000, 300, 1, " m", 50)
        self.spacing.setToolTip("Distance between fixed points along the model boundary (and around any holes)")
        form.addRow("Boundary point spacing", self.spacing)
        self.tolerance = _spin(0, 10000, 0, 1, " m", 10)
        self.tolerance.setSpecialValueText("0 (follow the boundary exactly)")
        self.tolerance.setToolTip(
            "0 keeps every model-boundary vertex, so mesh edges lie on the boundary. A positive value removes "
            "boundary detail smaller than this (the mesh outline then stays within this distance of the boundary)."
        )
        form.addRow("Boundary simplification", self.tolerance)
        self.target_size = _spin(1, 100000, 500, 1, " m", 50)
        self.target_size.setToolTip(
            "Target spacing of free points on a hexagonal lattice inside the boundary (default 500 m)"
        )
        form.addRow("Target element size", self.target_size)
        self.layer = QgsMapLayerComboBox()
        self.layer.setFilters(QgsMapLayerProxyModel.Filter.PointLayer)
        self.layer.setAllowEmptyLayer(True, "(none)")
        self.layer.setLayer(None)
        self.layer.setToolTip("Point layer of fixed nodes, e.g. wells, shafts or observation points")
        form.addRow("Fixed points (map layer)", self.layer)
        self.file = QgsFileWidget()
        self.file.setFilter("Vector files (*.shp *.gpkg *.geojson *.json *.csv *.kml *.gml);;All files (*)")
        self.file.setToolTip("Used when no map layer is chosen")
        form.addRow("... or fixed points file", self.file)
        self.smooth_tol = _spin(0.001, 10, 0.01, 3, " m", 0.01)
        self.smooth_tol.setToolTip(
            "Stop Laplacian smoothing when the largest free-node move in a pass is below this "
            "(default 1 cm). Fixed nodes never move; the mesh is re-triangulated each pass."
        )
        form.addRow("Smoothing tolerance", self.smooth_tol)
        self.smooth_max = _int_spin(1, 100, 10)
        self.smooth_max.setToolTip(
            "Maximum smoothing passes (1–100). Stops earlier if the tolerance is met."
        )
        form.addRow("Max smoothing passes", self.smooth_max)
        layout.addLayout(form)
        for box in (self.spacing, self.target_size, self.tolerance):
            box.valueChanged.connect(self.show_preview)

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)

        row = QHBoxLayout()
        self.build_button = QPushButton("Build mesh")
        self.build_button.clicked.connect(self.build)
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
        self.finished.connect(self._on_finished)

        start = FocusAreaDialog.open_project_yaml() or QgsSettings().value(f"{SETTINGS}/mesh_project", "", type=str)
        if start and Path(start).is_file():
            self.yaml.setFilePath(str(start))
        self.update_buttons()

    def _on_finished(self, _result: int = 0) -> None:
        self.persist_settings()
        self.cleanup()

    def busy(self) -> bool:
        return self.task is not None

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)
        # Worker-thread log signals are queued; flush so the user sees the line while work continues.
        QgsApplication.processEvents()

    def mesh_name(self) -> str:
        return self.name.currentText().strip()

    def load_project(self, path: str) -> None:
        self.project = None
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
            size = spec.target_element_size_m
            if size <= 0.0:
                try:
                    size = preview(self.project, spec)["interior_spacing_m"]
                except (RuntimeError, ValueError):
                    size = 500.0
            for box, value in (
                (self.spacing, spec.boundary_spacing_m),
                (self.tolerance, spec.boundary_tolerance_m),
                (self.target_size, size),
                (self.smooth_tol, spec.smoothing_tolerance_m),
                (self.smooth_max, spec.smoothing_iterations),
            ):
                box.blockSignals(True)
                box.setValue(value)
                box.blockSignals(False)
            self.file.setFilePath(spec.fixed_points_file)
        self.show_preview()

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
        )

    def persist_settings(self) -> None:
        """Write current gridding controls into project.yaml for the selected mesh name."""
        if self.project is None or not self.mesh_name():
            return
        existing = self.project.get_mesh(self.mesh_name())
        if existing is None:
            return
        try:
            spec = merge_mesh_gridding(
                existing,
                name=existing.name,
                boundary_spacing_m=self.spacing.value(),
                boundary_tolerance_m=self.tolerance.value(),
                target_element_size_m=self.target_size.value(),
                smoothing_iterations=self.smooth_max.value(),
                smoothing_tolerance_m=self.smooth_tol.value(),
                fixed_points_file=self.file.filePath().strip() or existing.fixed_points_file,
            )
            self.project.set_mesh(spec)
            self.project.save()
            remember_name("mesh_last", spec.name)
        except (OSError, ValueError, TypeError):
            pass

    def show_preview(self) -> None:
        self.update_buttons()
        if self.project is None:
            return
        try:
            p = preview(self.project, self.trial_spec())
        except (RuntimeError, ValueError) as exc:
            self.summary.setText(f"Boundary problem: {exc}")
            return
        existing = ", ".join(f"{m.name} ({m.status})" for m in self.project.meshes) or "none yet"
        boundary = self.project.boundary_name or ("model boundary" if self.project.has_boundary else "regional square")
        self.summary.setText(
            f"<b>{self.project.name}</b>: {boundary}, {p['area_km2']:,.2f} km2.<br>"
            f"About {p['boundary_points']:,} fixed boundary points and ~{p['interior_points']:,} free interior "
            f"points at target spacing {p['interior_spacing_m']:,.0f} m, {p['total_points']:,} nodes in total; "
            f"shortest boundary side {p['shortest_boundary_side_m']:,.0f} m.<br>"
            f"Meshes: {existing}."
            + (
                ""
                if self.mesh_name()
                else "<br><b>Pick an existing mesh name or type a new one to enable Build mesh.</b>"
            )
        )

    def update_buttons(self) -> None:
        if not hasattr(self, "build_button"):
            return
        busy = self.busy()
        existing = self.project.get_mesh(self.mesh_name()) if self.project and self.mesh_name() else None
        self.build_button.setEnabled(self.project is not None and not busy and bool(self.mesh_name()))
        self.cancel_button.setEnabled(busy)
        self.folder_button.setEnabled(existing is not None and self.project.mesh_dir(existing).exists())

    def fixed_points_file(self, spec: MeshSpec) -> str:
        """The chosen point layer copied to the mesh folder (so memory layers work), else the chosen file."""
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
            answer = QMessageBox.question(self, "Mesh", f"'{existing.name}' is already built. Replace it?")
            if answer != QMessageBox.StandardButton.Yes:
                return
        spec = self.trial_spec()
        try:
            spec.fixed_points_file = self.fixed_points_file(spec)
        except RuntimeError as exc:
            QMessageBox.warning(self, "Mesh", str(exc))
            return
        self._cancel_logged = False
        release_mesh_layers(QgsProject.instance(), self.project, spec)
        self.task = MeshTask(self.project, spec)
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
            self.append(task.error or "Mesh build failed.")
            return
        self.append("Updating QGIS map layers…")
        populate_mesh(QgsProject.instance(), task.project, task.spec)
        try:
            self.append(refresh_qgz(task.project))
        except (RuntimeError, OSError, ValueError) as exc:
            self.append(str(exc))
        self.append("Updating QGIS project file…")
        bind_open_qgz(task.project)
        self.project = task.project
        remember_name("mesh_last", task.spec.name)
        if self.name.findText(task.spec.name) < 0:
            self.name.blockSignals(True)
            self.name.addItem(task.spec.name)
            self.name.setEditText(task.spec.name)
            self.name.blockSignals(False)
        snippet = mesh_outputs(task.project, task.spec)["snippet"]
        self.append(f"MUT instructions: {snippet}")
        if snippet.exists():
            self.append(snippet.read_text(encoding="utf-8"))
        self.show_preview()

    def cancel(self) -> None:
        if self.task is None:
            return
        if not getattr(self, "_cancel_logged", False):
            self.append("Cancel requested — stopping after the current step…")
            self._cancel_logged = True
        self.task.cancel()

    def open_folder(self) -> None:
        spec = self.project.get_mesh(self.mesh_name()) if self.project else None
        if spec is not None:
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(self.project.mesh_dir(spec))))

    def cleanup(self) -> None:
        self.cancel()
