"""'Find dams and control structures...' dialog."""

from __future__ import annotations

from pathlib import Path

from qgis.core import QgsApplication, QgsProject, QgsSettings
from qgis.gui import QgsFileWidget
from qgis.PyQt.QtCore import QUrl
from qgis.PyQt.QtGui import QDesktopServices
from qgis.PyQt.QtWidgets import (
    QCheckBox,
    QDialog,
    QFormLayout,
    QHBoxLayout,
    QLabel,
    QPlainTextEdit,
    QProgressBar,
    QPushButton,
    QVBoxLayout,
)

from ..core.project import Project
from ..core.qgis_project import bind_open_qgz, populate_dams, refresh_qgz, release_dam_layers
from .focus_dialog import FocusAreaDialog
from .task import DamsTask
from .wizard import SETTINGS


class DamsDialog(QDialog):
    def __init__(self, iface) -> None:
        super().__init__(iface.mainWindow())
        self.iface = iface
        self.setWindowTitle("MUT Model Builder: dams and control structures")
        self.resize(680, 520)
        self.project: Project | None = None
        self.task: DamsTask | None = None

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Searches the model boundary for dams, weirs and lock gates "
            "(Ontario Dam Inventory, OpenStreetMap, and Ontario Hydro Network). "
            "The control stage is the elevation that holds the upstream water body. "
            "The invert is the bed beside the structure from the lake bathymetry already on the project, "
            "or a published invert when <tt>reservoir_targets.json</tt> has one. "
            "Build MUT uses the control stage for SWF drain-return; it does not drain the lake to the invert."
        )
        intro.setWordWrap(True)
        layout.addWidget(intro)

        form = QFormLayout()
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Project files (*.yaml *.yml)")
        self.yaml.fileChanged.connect(self.load_project)
        form.addRow("Project file", self.yaml)
        self.refresh = QCheckBox("Refresh downloaded inventories")
        self.refresh.setToolTip("Ignore cached Ontario Dam Inventory, OpenStreetMap, Hydro Network and GRCA level files")
        form.addRow("", self.refresh)
        layout.addLayout(form)

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)

        row = QHBoxLayout()
        self.run_button = QPushButton("Find dams")
        self.run_button.clicked.connect(self.run)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self.cancel)
        self.folder_button = QPushButton("Open dams folder")
        self.folder_button.clicked.connect(self.open_folder)
        for widget in (self.run_button, self.cancel_button, self.folder_button):
            row.addWidget(widget)
        row.addStretch()
        layout.addLayout(row)
        self.progress = QProgressBar()
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        layout.addWidget(self.progress)
        layout.addWidget(self.log, 1)
        self.finished.connect(self.cleanup)

        start = FocusAreaDialog.open_project_yaml() or QgsSettings().value(f"{SETTINGS}/dams_project", "", type=str)
        if start and Path(start).is_file():
            self.yaml.setFilePath(str(start))
        self.update_buttons()

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)

    def load_project(self, path: str) -> None:
        self.project = None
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
        self.project = project
        if not project.has_boundary:
            self.summary.setText(
                f"{project.name} uses a square model area. Find dams needs a watershed, rectangle, or vector boundary."
            )
        elif not project.boundary_file or not Path(project.boundary_file).is_file():
            self.summary.setText(f"Boundary file not found: {project.boundary_file}")
        else:
            lakes = project.surfaces_dir / "lakes.geojson"
            depth = project.surfaces_dir / "lake_depth.tif"
            bathy = "Lake bathymetry is available." if lakes.is_file() and depth.is_file() else (
                "No lake bathymetry yet: locations and published levels only until a regional run corrects lakes."
            )
            self.summary.setText(f"{project.name}<br>{project.boundary_name or project.boundary_mode}<br>{bathy}")
        self.update_buttons()

    def update_buttons(self, _path: str = "") -> None:
        busy = self.task is not None
        ready = (
            self.project is not None
            and self.project.has_boundary
            and bool(self.project.boundary_file)
            and Path(self.project.boundary_file).is_file()
        )
        self.run_button.setEnabled(ready and not busy)
        self.cancel_button.setEnabled(busy)
        self.yaml.setEnabled(not busy)
        self.refresh.setEnabled(not busy)
        folder = self._folder()
        self.folder_button.setEnabled(folder is not None and folder.is_dir())

    def _folder(self) -> Path | None:
        if self.project is None:
            return None
        return self.project.output_path / "1_data" / "dams"

    def run(self) -> None:
        if self.task is not None or self.project is None:
            return
        settings = QgsSettings()
        settings.setValue(f"{SETTINGS}/dams_project", self.yaml.filePath())
        release_dam_layers(QgsProject.instance(), self.project)
        self.task = DamsTask(self.project, refresh=self.refresh.isChecked())
        self.task.message.connect(self.append)
        self.task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.task.completed.connect(self.on_finished)
        self.progress.setValue(0)
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.task)

    def on_finished(self, ok: bool) -> None:
        task, self.task = self.task, None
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
        self.update_buttons()

    def cancel(self) -> None:
        if self.task is not None:
            self.task.cancel()

    def open_folder(self) -> None:
        folder = self._folder()
        if folder is not None and folder.is_dir():
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(folder)))

    def cleanup(self, _result: int = 0) -> None:
        self.cancel()
