"""Six-page wizard: project, location, model boundary, existing data, sources and options, run."""

from __future__ import annotations

import json
import os
import re
import traceback
from pathlib import Path

from qgis.core import (
    Qgis,
    QgsApplication,
    QgsCoordinateReferenceSystem,
    QgsCoordinateTransform,
    QgsGeometry,
    QgsMessageLog,
    QgsProject,
    QgsRasterLayer,
    QgsRectangle,
    QgsSettings,
    QgsTask,
)
from qgis.gui import (
    QgsFileWidget,
    QgsMapToolEmitPoint,
    QgsMapToolExtent,
    QgsProjectionSelectionWidget,
    QgsRubberBand,
)
from qgis.PyQt.QtCore import QSize, Qt, QUrl
from qgis.PyQt.QtGui import QColor, QDesktopServices
from qgis.PyQt.QtWidgets import (
    QButtonGroup,
    QCheckBox,
    QComboBox,
    QDoubleSpinBox,
    QFileDialog,
    QFormLayout,
    QGroupBox,
    QHBoxLayout,
    QHeaderView,
    QLabel,
    QLineEdit,
    QListWidget,
    QMessageBox,
    QPlainTextEdit,
    QProgressBar,
    QPushButton,
    QRadioButton,
    QStackedWidget,
    QTableWidget,
    QTableWidgetItem,
    QVBoxLayout,
    QWidget,
    QWizard,
    QWizardPage,
)

from ..core import boundary as bnd
from ..core.flows import AREA_DISCHARGE_CONFIRM
from ..core.geo import LARGE_GRID_CELLS, MAX_REGIONAL_RES_M, grid_advice, utm_epsg
from ..core.inventory import scan_folder
from ..core.project import LENGTH_UNITS, ROLES, TIME_UNITS, DataFile, Options, Project
from ..core.providers import KINDS, PROVIDERS
from ..core.qgis_project import (
    OSM_URI,
    add_rough_area_layers,
    bind_open_qgz,
    populate,
    refresh_qgz,
    release_download_files,
    release_model_boundary,
    release_surfaces_layers,
    show_control_structures,
    show_model_boundary,
    show_raw_streams,
)
from .task import AreaGaugeListTask, PipelineTask

SETTINGS = "mut_model_builder"
KIND_TITLES = {
    "coarse": "Regional ground surface (~30 m)",
    "fine": "Focus-area ground surface (~1 m lidar, Groundwater Flow domain)",
    "bedrock": "Bedrock surface",
}


def _spin(lo: float, hi: float, value: float, decimals: int = 1, suffix: str = "", step: float = 1.0) -> QDoubleSpinBox:
    box = QDoubleSpinBox()
    box.setRange(lo, hi)
    box.setDecimals(decimals)
    box.setSingleStep(step)
    box.setValue(value)
    if suffix:
        box.setSuffix(suffix)
    return box


def _select_unit(combo: QComboBox, value: str, default: str) -> None:
    index = combo.findData(value)
    combo.setCurrentIndex(index if index >= 0 else combo.findData(default))


def regional_size(project: Project) -> tuple[str, str]:
    """``grid_advice`` level and message for the project's regional grid."""
    return grid_advice(project.regional_grid(), LARGE_GRID_CELLS, 1.0, MAX_REGIONAL_RES_M, "regional")


_ILLEGAL_TITLE = re.compile(r'[<>:"/\\|?*\x00-\x1f]')
_RESERVED_TITLE = {
    "CON", "PRN", "AUX", "NUL",
    "COM1", "COM2", "COM3", "COM4", "COM5", "COM6", "COM7", "COM8", "COM9",
    "LPT1", "LPT2", "LPT3", "LPT4", "LPT5", "LPT6", "LPT7", "LPT8", "LPT9",
}
_last_suggested_title = ""


def _nearest_existing_dir(folder: str) -> str:
    path = Path(folder)
    if path.is_file():
        path = path.parent
    while not path.exists():
        parent = path.parent
        if parent == path:
            return ""
        path = parent
    return path.as_posix() if path.is_dir() else ""


def _save_dir(folder: str, *, create: bool) -> str:
    """Existing directory QGIS can open. Forward slashes, as UI/lastProjectDir stores them."""
    text = (folder or "").strip().strip('"')
    if not text:
        return ""
    path = Path(text)
    if not path.is_absolute():
        return ""
    if path.is_dir():
        return path.as_posix()
    if path.is_file():
        return path.parent.as_posix() if path.parent.is_dir() else ""
    if create and path.parent.is_dir() and path.name not in ("", ".", ".."):
        try:
            path.mkdir(parents=False, exist_ok=True)
        except OSError:
            return _nearest_existing_dir(str(path.parent))
        if path.is_dir():
            return path.as_posix()
    return _nearest_existing_dir(text)


def _safe_qgis_project_title(name: str) -> str:
    title = " ".join((name or "").split())
    for suffix in (".qgz", ".qgs"):
        if title.lower().endswith(suffix):
            title = title[: -len(suffix)].strip()
    if not title or title.endswith((".", " ")) or _ILLEGAL_TITLE.search(title):
        return ""
    if title.split(".", 1)[0].upper() in _RESERVED_TITLE:
        return ""
    return title


def suggest_unsaved_project_save(folder: str, project_name: str, *, create: bool = False) -> None:
    """Point Project → Save at folder when the open QGIS project has no file yet.

    QGIS 3.44 reads UI/lastProjectDir and appends the project title. A directory
    that does not exist is ignored, so the dialog stays on the previous project.
    """
    global _last_suggested_title
    qproject = QgsProject.instance()
    if qproject.fileName():
        return
    target = _save_dir(folder, create=create)
    if not target:
        return
    settings = QgsSettings()
    settings.setValue("UI/lastProjectDir", target)
    settings.sync()
    name = _safe_qgis_project_title(project_name)
    current = (qproject.title() or "").strip()
    if name and (not current or current == _last_suggested_title):
        dirty = qproject.isDirty()
        qproject.setTitle(name)
        qproject.setDirty(dirty)
        _last_suggested_title = name


def confirm_grid_size(parent, title: str, level: str, text: str) -> bool:
    """Refuse (with a message) above the hard cell limit; above the soft limit ask the user to confirm."""
    if level == "too_large":
        wiz = getattr(parent, "wiz", None)
        if title == "Regional grid" and getattr(wiz, "embedded", False):
            for marker in (
                " A regional cell size",
                " The largest regional cell size",
                " Even the largest regional cell size",
            ):
                cut = text.find(marker)
                if cut >= 0:
                    text = text[:cut]
                    break
            advice = "Choose a smaller region; nothing was downloaded."
        else:
            advice = "Choose a coarser cell size or a smaller area; nothing was downloaded."
        QMessageBox.warning(parent, title, f"{text}\n\n{advice}")
        return False
    if level == "large":
        answer = QMessageBox.question(parent, title, f"{text}\n\nContinue with this grid?")
        return answer == QMessageBox.StandardButton.Yes
    return True


class ProjectPage(QWizardPage):
    def __init__(self, wizard: "ModelBuilderWizard") -> None:
        super().__init__()
        self.wiz = wizard
        self.setTitle("Project")
        self.setSubTitle("Name the model, describe the hydrogeological system, and choose where outputs are written.")
        self.name = QLineEdit()
        self.description = QPlainTextEdit()
        self.description.setPlaceholderText(
            "e.g. Unconfined sand and gravel aquifer over fractured granite; assess drawdown from a proposed well field."
        )
        if getattr(wizard, "embedded", False):
            self.description.setMaximumHeight(72)
        self.output = QgsFileWidget()
        self.output.setStorageMode(QgsFileWidget.StorageMode.GetDirectory)

        embedded = getattr(wizard, "embedded", False)
        root = QVBoxLayout(self)
        intro = QLabel("Start a new hydrogeological model, or open a model that was saved earlier.")
        intro.setWordWrap(True)
        root.addWidget(intro)
        choices = QHBoxLayout()
        self.new_project = QPushButton("New project")
        self.new_project.clicked.connect(self._new_project)
        self.open_project = QPushButton("Open an existing project...")
        self.open_project.clicked.connect(self.wiz.load_yaml)
        choices.addWidget(self.new_project)
        choices.addWidget(self.open_project)
        choices.addStretch()
        root.addLayout(choices)
        if not embedded:
            follow = QLabel(
                "A new model needs a name, a short description of the system, and a folder for the files. "
                "Draw a rough rectangle, then gather the online data for that area. "
                "Next sets the location and the model boundary. Opening a project fills these fields from its project.yaml."
            )
            follow.setWordWrap(True)
            root.addWidget(follow)

        form = QFormLayout()
        form.setContentsMargins(0, 0, 0, 0)
        form.addRow("Project name", self.name)
        form.addRow("Description", self.description)
        form.addRow("Output folder", self.output)
        root.addLayout(form)

        self.draw_area = QPushButton("Draw rough area")
        self.draw_area.clicked.connect(lambda: self.wiz.begin_extent("area"))
        self.basemap_button = QPushButton("Add OpenStreetMap basemap")
        self.basemap_button.clicked.connect(self._add_basemap)
        self.gather_button = QPushButton("Download" if embedded else "Gather online data")
        self.gather_button.clicked.connect(self.gather)
        self.component = QComboBox()
        for key, label in (
            ("everything", "Everything"),
            ("gauges", "Stream gauges"),
            ("climate", "Climate"),
            ("streams", "Streams"),
            ("streams_gauges", "Streams and stream gauges"),
            ("lakes", "Lakes"),
            ("dams", "Dams"),
            ("surfaces", "Ground surface and bedrock"),
        ):
            self.component.addItem(label, key)
        self.component.setToolTip(
            "Everything downloads the ground surface, bedrock, lakes, climate, streams, dams, and gauges. "
            "Any other choice downloads only that piece."
        )
        self.gather_cancel = QPushButton("Cancel")
        self.gather_cancel.setEnabled(False)
        self.gather_cancel.clicked.connect(self.cancel_gather)
        self.rough_status = QLabel("No region of interest yet.")
        self.rough_status.setWordWrap(True)
        self.gather_progress = QProgressBar()
        self.gather_progress.setMaximumHeight(14)
        self.gather_log = QPlainTextEdit()
        self.gather_log.setReadOnly(True)
        self.gather_log.setMaximumHeight(48 if embedded else 90)
        self.rough_geometry = None
        self.rough_area_file = ""
        self.list_task = None
        self.pipe_task = None
        self._gather_stop = False
        self._gather_token = 0
        self.gather_outcome = ""
        self.gather_outcome_folder = ""
        self._gather_component = "everything"

        self.download_box = QWidget()
        if embedded:
            download = QVBoxLayout(self.download_box)
            download.setContentsMargins(0, 0, 0, 0)
            download_row = QHBoxLayout()
            self.component.hide()
            for button in (self.gather_button, self.gather_cancel):
                button.setAutoDefault(False)
                download_row.addWidget(button)
            download_row.addStretch()
            download.addLayout(download_row)
            download.addWidget(self.gather_progress)
            download.addWidget(self.gather_log)
        else:
            note = QLabel(
                "The rough rectangle is the area searched for online data. "
                "It is not the model boundary."
            )
            note.setWordWrap(True)
            note.setStyleSheet("QLabel { background: #fff4d6; border: 1px solid #e0c36a; padding: 4px; }")
            root.addWidget(note)
            area_row = QHBoxLayout()
            area_row.addWidget(self.component)
            for button in (self.draw_area, self.basemap_button, self.gather_button, self.gather_cancel):
                button.setAutoDefault(False)
                area_row.addWidget(button)
            area_row.addStretch()
            root.addLayout(area_row)
            root.addWidget(self.rough_status)
            root.addWidget(self.gather_progress)
            root.addWidget(self.gather_log)

        self.length_units = QComboBox()
        for unit in LENGTH_UNITS:
            self.length_units.addItem(unit, unit)
        self.time_units = QComboBox()
        for unit in TIME_UNITS:
            self.time_units.addItem(unit, unit)
        self.time_units.setCurrentIndex(self.time_units.findData("days"))
        self.units_note = QLabel(
            "Other numbers stay in meters and days."
            if embedded
            else (
                "Other values this plugin writes stay in meters and days. "
                "Choosing another unit writes units of length and units of time, and does not convert those numbers."
            )
        )
        self.units_note.setWordWrap(True)
        units = QFormLayout()
        units.setContentsMargins(0, 0, 0, 0)
        units.addRow("Length", self.length_units)
        units.addRow("Time", self.time_units)
        units.addRow(self.units_note)
        root.addLayout(units)
        self.registerField("name*", self.name)
        self.output.fileChanged.connect(self._on_output_changed)

    def _new_project(self) -> None:
        """Clear the model and put the cursor in the project name."""
        host = getattr(self.wiz, "host", None)
        if host is not None:
            host.start_fresh(focus_name=True)
            return
        self.clear_rough()
        self.name.clear()
        self.description.clear()
        self.output.setFilePath("")
        _select_unit(self.length_units, "meters", "meters")
        _select_unit(self.time_units, "days", "days")
        self.name.setFocus()

    def _suggest_qgis_save(self, _path: str = "") -> None:
        suggest_unsaved_project_save(self.output.filePath(), self.name.text(), create=False)

    def _on_output_changed(self, path: str = "") -> None:
        self._suggest_qgis_save(path)
        if self.rough_geometry is None:
            return
        self._write_rough_area()
        self._refresh_rough_status()
        if self.rough_area_file:
            self.wiz.update_rubber_bands()

    def clear_rough(self) -> None:
        """Drop the drawn rectangle and stop a gather that is still running."""
        self._gather_stop = True
        self.cancel_gather()
        self.rough_geometry = None
        self.rough_area_file = ""
        self.rough_status.setText("No region of interest yet.")
        self.gather_log.clear()
        self.gather_progress.setValue(0)
        self.note_gather_outcome("")
        self._set_gather_busy(False)

    def use_rough_rectangle(self, rect: QgsRectangle, crs: QgsCoordinateReferenceSystem) -> None:
        geom = QgsGeometry.fromRect(rect).densifyByCount(20)
        geom.transform(QgsCoordinateTransform(crs, QgsCoordinateReferenceSystem("EPSG:4326"), QgsProject.instance()))
        self.rough_geometry = json.loads(geom.asJson(7))
        point = geom.centroid().asPoint()
        self.wiz.site_page.lat.setValue(point.y())
        self.wiz.site_page.lon.setValue(point.x())
        if not self.output.filePath().strip():
            self.rough_area_file = ""
        self._write_rough_area()
        self._refresh_rough_status()
        if self.rough_area_file:
            self.wiz.update_rubber_bands()
            self.wiz.zoom_to_region()

    def _write_rough_area(self) -> None:
        folder = self.output.filePath().strip()
        if not folder or self.rough_geometry is None:
            return
        path = Path(folder) / "1_data" / "area" / "rough_area.geojson"
        bnd.write_boundary(
            self.rough_geometry,
            path,
            {"name": "Rough project area", "source": "QGIS map", "mode": "rough_area"},
        )
        self.rough_area_file = str(path)
        lat, lon = bnd.boundary_centroid(path)
        self.wiz.site_page.lat.setValue(lat)
        self.wiz.site_page.lon.setValue(lon)
        self._show_rough_layer()

    def save_rough(self, geometry: dict, name: str, source: str) -> None:
        """Store a region of interest that is not the model boundary."""
        self.rough_geometry = geometry
        folder = self.output.filePath().strip()
        if not folder:
            self.rough_status.setText("Area chosen. Set the output folder on Project to save it.")
            return
        path = Path(folder) / "1_data" / "area" / "rough_area.geojson"
        bnd.write_boundary(geometry, path, {"name": name, "source": source, "mode": "rough_area"})
        self.rough_area_file = str(path)
        lat, lon = bnd.boundary_centroid(path)
        self.wiz.site_page.lat.setValue(lat)
        self.wiz.site_page.lon.setValue(lon)
        self._refresh_rough_status()
        self.wiz.update_rubber_bands()
        self.wiz.zoom_to_region()
        self._show_rough_layer()

    def _show_rough_layer(self) -> None:
        if not self.rough_area_file:
            return
        try:
            add_rough_area_layers(QgsProject.instance(), self.wiz.build_project(include_data=False))
        except (RuntimeError, ValueError, TypeError):
            return

    def _refresh_rough_status(self) -> None:
        path = Path(self.rough_area_file) if self.rough_area_file else None
        if path is None or not path.is_file():
            if self.rough_geometry is not None:
                self.rough_status.setText("Area chosen. Set the output folder on Project to save it.")
            else:
                self.rough_status.setText("No region of interest yet.")
            return
        try:
            area = bnd.boundary_area_km2(path, self.wiz.site_page.epsg())
            area_text = f"{area:,.1f} km2"
        except (RuntimeError, ValueError):
            area_text = "area unknown"
        self.rough_status.setText(f"Region of interest saved ({area_text}). It is not the model boundary.")

    def _append(self, text: str) -> None:
        self.gather_log.appendPlainText(text)

    def _add_basemap(self) -> None:
        self.wiz.site_page.add_basemap()

    def _set_gather_busy(self, busy: bool) -> None:
        self.draw_area.setEnabled(not busy)
        self.basemap_button.setEnabled(not busy)
        self.gather_button.setEnabled(not busy and self._download_allowed())
        self.component.setEnabled(not busy)
        refresh = getattr(self.wiz.sources_page, "refresh", None)
        if refresh is not None:
            refresh.setEnabled(not busy and self._download_allowed())
        lake_area = getattr(self.wiz.sources_page, "lake_area", None)
        include_lakes = getattr(self.wiz.sources_page, "include_lakes", None)
        if lake_area is not None and include_lakes is not None and getattr(self.wiz, "embedded", False):
            lake_area.setEnabled(not busy and include_lakes.isChecked())
        self.gather_cancel.setEnabled(busy)

    def _folder_key(self, folder: str = "") -> str:
        text = (folder or self.output.filePath()).strip()
        if not text:
            return ""
        try:
            return str(Path(text).resolve())
        except OSError:
            return text

    def note_gather_outcome(self, outcome: str) -> None:
        """Remember whether this folder's download succeeded. Another folder is judged from disk."""
        self.gather_outcome = outcome
        self.gather_outcome_folder = self._folder_key()

    def download_outcome(self) -> str:
        if self.gather_outcome not in ("ok", "failed"):
            return ""
        if self._folder_key() != self.gather_outcome_folder:
            return ""
        return self.gather_outcome

    def gather_busy(self) -> bool:
        return self.list_task is not None or self.pipe_task is not None

    def cancel_gather(self) -> None:
        """Stop the gauge list and the download, and leave Download clickable again.

        A download that already died (the tasks are gone, the button is still busy)
        has nothing left to cancel. Clearing that busy state is what makes Cancel work.
        """
        was_busy = self.gather_busy() or not self.gather_button.isEnabled()
        self._gather_stop = True
        self._gather_token += 1
        tasks = [task for task in (self.list_task, self.pipe_task) if task is not None]
        self.list_task = None
        self.pipe_task = None
        for task in tasks:
            task.cancel()
        if was_busy:
            self._append("Download canceled.")
            self._set_gather_busy(False)

    def _fail_download(self, text: str, blocks_next: bool = True) -> None:
        """Show a download failure in the log and a dialog, and re-enable Download.

        A single piece that fails does not clear a ground surface already on disk.
        """
        self._gather_stop = True
        self._gather_token += 1
        tasks = [task for task in (self.list_task, self.pipe_task) if task is not None]
        self.list_task = None
        self.pipe_task = None
        for task in tasks:
            task.cancel()
        detail = (text or "").strip() or "Download failed."
        self.note_gather_outcome("failed" if blocks_next else "")
        self._set_gather_busy(False)
        self._append(detail)
        lines = [line.strip() for line in detail.splitlines() if line.strip()]
        QMessageBox.warning(self, "Download", lines[-1] if lines else detail)

    def _step_id(self) -> str:
        host = getattr(self.wiz, "host", None)
        session = getattr(host, "session", None)
        raw = getattr(session, "raw_window", None)
        if raw is not None:
            host = raw
        steps = getattr(host, "steps", None)
        if not steps:
            return ""
        index = getattr(host, "_index", 0)
        if not 0 <= index < len(steps):
            return ""
        return steps[index][0]

    def _download_allowed(self) -> bool:
        """Include switches gate every conceptual download except the ground surface."""
        if not getattr(self.wiz, "embedded", False):
            return True
        src = getattr(self.wiz, "sources_page", None)
        if src is None:
            return True
        flags = {
            "streams": src.include_streams.isChecked(),
            "lakes": src.include_lakes.isChecked(),
            "dams": src.include_dams.isChecked(),
            "climate": src.include_climate.isChecked(),
        }
        step = self._step_id()
        if step not in flags:
            return True
        return flags[step]

    def _component(self) -> str:
        if not getattr(self.wiz, "embedded", False):
            return str(self.component.currentData() or "everything")
        return {
            "ground": "surfaces",
            "streams": "streams_gauges",
            "lakes": "lakes",
            "dams": "dams",
            "climate": "climate",
        }.get(self._step_id(), "surfaces")

    def gather(self) -> None:
        missing = []
        if not self.name.text().strip():
            missing.append("project name")
        if not self.output.filePath().strip():
            missing.append("output folder")
        has_rect = self.rough_geometry is not None or (
            bool(self.rough_area_file) and Path(self.rough_area_file).is_file()
        )
        if not has_rect:
            missing.append("region of interest")
        if missing:
            if len(missing) == 1:
                text = f"Set the {missing[0]} before downloading."
            else:
                text = "Set the " + ", ".join(missing[:-1]) + f" and the {missing[-1]} before downloading."
            QMessageBox.warning(self, "Download", text)
            return
        folder = self.output.filePath().strip()
        Path(folder).mkdir(parents=True, exist_ok=True)
        self._write_rough_area()
        if not self.rough_area_file or not Path(self.rough_area_file).is_file():
            QMessageBox.warning(self, "Download", "Choose a region of interest before downloading.")
            return
        try:
            project = self.wiz.build_project()
        except ValueError as exc:
            QMessageBox.warning(self, "Download", str(exc))
            return
        if not confirm_grid_size(self, "Regional grid", *regional_size(project)):
            return
        try:
            saved = project.save()
        except (OSError, ValueError, TypeError) as exc:
            QMessageBox.warning(self, "Download", f"Could not write the project file:\n{exc}")
            return
        host = getattr(self.wiz, "host", None)
        if host is not None:
            host.set_project_path(str(saved), source="gate", force=True)
        else:
            self.wiz.apply_project(project)
        project = self.wiz.loaded or project
        self._gather_stop = False
        self._gather_component = self._component()
        self.note_gather_outcome("")
        self.gather_log.clear()
        self._append(f"Saved {saved}")
        if self._gather_component == "lakes":
            ground = Path(folder) / "1_data" / "surfaces" / "ground_top.tif"
            if not ground.is_file():
                QMessageBox.warning(
                    self,
                    "Lakes",
                    "Download the ground surface before lakes.",
                )
                return
        if self._gather_component not in ("everything", "gauges", "streams_gauges"):
            self._start_pipeline(project, False, self._gather_component)
            return
        token = self._gather_token
        self.list_task = AreaGaugeListTask(project, self.wiz.sources_page.refresh.isChecked())
        self.list_task.message.connect(self._append)
        self.list_task.completed.connect(lambda ok, token=token: self._on_listed(ok, token))
        self.gather_progress.setValue(0)
        self._set_gather_busy(True)
        QgsApplication.taskManager().addTask(self.list_task)

    def _on_listed(self, ok: bool, token: int | None = None) -> None:
        if token is not None and token != self._gather_token:
            return
        task, self.list_task = self.list_task, None
        if self._gather_stop or task is None:
            self._set_gather_busy(False)
            if task is not None and task.error and not self._gather_stop:
                self._append(task.error)
            return
        try:
            project = task.project
            component = self._gather_component
            if not ok:
                self._append(task.error or "Station list failed.")
                if component == "gauges":
                    self._fail_download(task.error or "Station list failed.", blocks_next=False)
                    return
                self._start_pipeline(project, False, component if component == "streams_gauges" else "everything")
                return
            self._append(f"{task.count} station(s) inside the rough area.")
            add_rough_area_layers(QgsProject.instance(), project)
            download = False
            if task.count > AREA_DISCHARGE_CONFIRM:
                answer = QMessageBox.question(
                    self,
                    "Gauging stations",
                    f"{task.count} stations are inside the rectangle.\n\n"
                    "Download the daily discharge for each? The station locations are saved either way.",
                )
                download = answer == QMessageBox.StandardButton.Yes
            elif task.count > 0:
                download = True
            if self._gather_stop:
                self._set_gather_busy(False)
                return
            self._start_pipeline(project, download, component)
        except Exception:
            self._fail_download(traceback.format_exc())

    def _start_pipeline(self, project: Project, download: bool, component: str = "everything") -> None:
        token = self._gather_token
        self._gather_component = component
        self.pipe_task = PipelineTask(
            project,
            self.wiz.sources_page.api_keys(),
            self.wiz.sources_page.refresh.isChecked(),
            area_discharge=download,
            component=component,
        )
        self.pipe_task.message.connect(self._append)
        self.pipe_task.progressChanged.connect(lambda pct: self.gather_progress.setValue(int(pct)))
        self.pipe_task.completed.connect(lambda ok, token=token: self._on_pipeline(ok, token))
        self.gather_progress.setValue(0)
        self._set_gather_busy(True)
        release_download_files(QgsProject.instance(), project, component)
        QgsApplication.taskManager().addTask(self.pipe_task)

    def _show_component_layer(self, project: Project, component: str) -> None:
        qproject = QgsProject.instance()
        if component == "gauges":
            add_rough_area_layers(qproject, project)
        elif component == "streams":
            show_raw_streams(qproject, project)
        elif component == "dams":
            show_control_structures(qproject, project)
        elif component == "streams_gauges":
            show_raw_streams(qproject, project)
            add_rough_area_layers(qproject, project)

    def _on_pipeline(self, ok: bool, token: int | None = None) -> None:
        if token is not None and token != self._gather_token:
            return
        task, self.pipe_task = self.pipe_task, None
        if self._gather_stop or task is None:
            self._set_gather_busy(False)
            if task is not None and task.error and not self._gather_stop:
                self._append(task.error)
            return
        try:
            component = getattr(task, "component", self._gather_component)
            project = task.project
            full = component in ("everything", "surfaces")
            if not ok or task.result is None:
                if full:
                    add_rough_area_layers(QgsProject.instance(), project)
                else:
                    self._show_component_layer(project, component)
                self._fail_download(task.error or "Gather failed.", blocks_next=full)
                return
            result = task.result
            if not full:
                self.note_gather_outcome("")
                self._set_gather_busy(False)
                if component == "lakes":
                    populate(QgsProject.instance(), project, result, add_basemap=False)
                else:
                    self._show_component_layer(project, component)
                bind_open_qgz(project)
                self.wiz.zoom_to_region()
                self._append("Done.")
                host = getattr(self.wiz, "host", None)
                if host is not None:
                    host.set_project_path(str(project.yaml_path), source="wizard", force=True)
                return
            ground = result.outputs.get("ground_top")
            self.note_gather_outcome("ok" if ground is not None and Path(ground).is_file() else "")
            self._set_gather_busy(False)
            qproject = QgsProject.instance()
            if not qproject.mapLayers():
                qproject.setCrs(QgsCoordinateReferenceSystem(f"EPSG:{project.epsg}"))
            populate(qproject, project, result, add_basemap=False)
            add_rough_area_layers(qproject, project)
            try:
                self._append(refresh_qgz(project, result))
            except RuntimeError as exc:
                self._append(str(exc))
            bind_open_qgz(project)
            self.wiz.zoom_to_region()
            self._append(f"Report: {result.report_path}")
            host = getattr(self.wiz, "host", None)
            if host is not None:
                host.set_project_path(str(project.yaml_path), source="wizard", force=True)
        except Exception:
            self._fail_download(traceback.format_exc())

    def validatePage(self) -> bool:
        folder = self.output.filePath().strip()
        if not folder:
            QMessageBox.warning(self, "Output folder", "Choose an output folder.")
            return False
        Path(folder).mkdir(parents=True, exist_ok=True)
        suggest_unsaved_project_save(folder, self.name.text(), create=False)
        return True


class RegionPage(QWidget):
    """Region of interest: watershed name, rectangle, digitized outline, or a polygon file."""

    METHODS = (
        ("watershed", "River or watershed name"),
        ("rectangle", "Rectangle on the map"),
        ("digitized", "Digitized outline"),
        ("file", "Polygon file"),
    )

    def __init__(self, wizard: "ModelBuilderWizard") -> None:
        super().__init__()
        self.wiz = wizard
        self.candidates: list[bnd.BoundaryCandidate] = []
        self.task: QgsTask | None = None
        self.messages: list[str] = []
        self.digitize_tool = None
        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        note = QLabel("This is the search area. It is not the model boundary.")
        note.setWordWrap(True)
        layout.addWidget(note)
        self.group = QButtonGroup(self)
        for index, (method, text) in enumerate(self.METHODS):
            radio = QRadioButton(text)
            radio.setProperty("method", method)
            self.group.addButton(radio, index)
            layout.addWidget(radio)
        self.group.button(0).setChecked(True)
        self.stack = _CurrentPageStack()
        self.stack.addWidget(self._watershed_panel())
        self.stack.addWidget(self._tool_panel("Draw rectangle", "Click and drag on the map.", lambda: self.wiz.begin_extent("area")))
        self.stack.addWidget(
            self._tool_panel(
                "Digitize outline",
                "Left-click vertices. Backspace undoes. Right-click closes.",
                self.start_digitize,
            )
        )
        file_panel = QWidget()
        file_row = QHBoxLayout(file_panel)
        file_row.setContentsMargins(0, 0, 0, 0)
        self.file = QgsFileWidget()
        self.file.setFilter("Vector files (*.shp *.gpkg *.geojson *.json *.kml *.gml);;All files (*)")
        self.file.fileChanged.connect(self.use_file)
        file_row.addWidget(self.file)
        self.stack.addWidget(file_panel)
        self.group.idToggled.connect(lambda index, checked: checked and self.stack.setCurrentIndex(index))
        layout.addWidget(self.stack)
        self.status = QLabel("")
        self.status.setWordWrap(True)
        layout.addWidget(self.status)

    def _tool_panel(self, label: str, hint: str, slot) -> QWidget:
        panel = QWidget()
        row = QHBoxLayout(panel)
        row.setContentsMargins(0, 0, 0, 0)
        button = QPushButton(label)
        button.setAutoDefault(False)
        button.clicked.connect(slot)
        row.addWidget(button)
        text = QLabel(hint)
        text.setWordWrap(True)
        row.addWidget(text, 1)
        return panel

    def _watershed_panel(self) -> QWidget:
        panel = QWidget()
        layout = QVBoxLayout(panel)
        layout.setContentsMargins(0, 0, 0, 0)
        row = QHBoxLayout()
        self.ws_name = QLineEdit()
        self.ws_name.setPlaceholderText("River or watershed, e.g. Boulder Creek")
        self.ws_name.returnPressed.connect(self.search)
        self.search_button = QPushButton("Search")
        self.search_button.setAutoDefault(False)
        self.search_button.clicked.connect(self.search)
        self.at_site_button = QPushButton("At the location")
        self.at_site_button.setAutoDefault(False)
        self.at_site_button.clicked.connect(self.at_site)
        row.addWidget(self.ws_name, 1)
        row.addWidget(self.search_button)
        layout.addLayout(row)
        layout.addWidget(self.at_site_button)
        self.results = QListWidget()
        self.results.setMaximumHeight(96)
        self.results.itemDoubleClicked.connect(lambda _item: self.use_selected())
        layout.addWidget(self.results)
        row = QHBoxLayout()
        self.use_button = QPushButton("Use selected")
        self.use_button.setAutoDefault(False)
        self.use_button.clicked.connect(self.use_selected)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.setAutoDefault(False)
        self.cancel_button.clicked.connect(self.cancel_task)
        self.busy = QProgressBar()
        self.busy.setRange(0, 0)
        self.busy.setVisible(False)
        self.busy.setMaximumHeight(14)
        row.addWidget(self.use_button)
        row.addWidget(self.cancel_button)
        row.addWidget(self.busy, 1)
        layout.addLayout(row)
        self.set_busy(False)
        return panel

    def method(self) -> str:
        return self.group.checkedButton().property("method")

    def near(self) -> tuple[float, float] | None:
        lat, lon = self.wiz.site_page.lat.value(), self.wiz.site_page.lon.value()
        return None if lat == 0.0 and lon == 0.0 else (lat, lon)

    def set_busy(self, busy: bool) -> None:
        for widget in (self.search_button, self.at_site_button, self.use_button, self.ws_name):
            widget.setEnabled(not busy)
        self.cancel_button.setEnabled(busy)
        self.busy.setVisible(busy)

    def run_task(self, title: str, function, done) -> None:
        self.messages = []

        def finished(exception, result=None) -> None:
            self.task = None
            self.set_busy(False)
            if exception is not None:
                self.status.setText(f"{title} failed: {exception}")
                return
            if result is not None:
                done(result)

        self.task = QgsTask.fromFunction(title, function, on_finished=finished, flags=QgsTask.Flag.CanCancel)
        self.set_busy(True)
        self.status.setText(f"{title} ...")
        QgsApplication.taskManager().addTask(self.task)

    def cancel_task(self) -> None:
        if self.task is not None:
            self.task.cancel()

    def list_candidates(self, candidates: list[bnd.BoundaryCandidate], note: str) -> None:
        self.candidates = candidates
        self.results.clear()
        for candidate in candidates:
            self.results.addItem(("[river] " if candidate.kind == "river" else "") + candidate.display)
        if candidates:
            self.results.setCurrentRow(0)
        self.status.setText(note)

    def search(self) -> None:
        name = self.ws_name.text().strip()
        if not name or self.task is not None:
            return
        near = self.near()
        self.run_task(
            f"Searching for '{name}'",
            lambda _task: bnd.search_watersheds(name, near, log=self.messages.append),
            lambda found: self.list_candidates(found, f"{len(found)} candidate(s). Select one and click Use selected."),
        )

    def at_site(self) -> None:
        near = self.near()
        if near is None or self.task is not None:
            self.status.setText("Pick a location on the map first, or search by name.")
            return
        self.run_task(
            "Delineating the watershed at the location",
            lambda _task: [bnd.delineate(*near)],
            lambda found: self.list_candidates(found, "Watershed at the location. Click Use selected."),
        )

    def use_selected(self) -> None:
        row = self.results.currentRow()
        if row < 0 or row >= len(self.candidates) or self.task is not None:
            return
        candidate = self.candidates[row]
        if candidate.kind == "river":
            near = self.near()
            self.run_task(
                f"Delineating outlets along {candidate.ref.get('name', candidate.label)}",
                lambda task: bnd.river_outlets(candidate, near, log=self.messages.append, is_canceled=task.isCanceled),
                lambda found: self.list_candidates(found, f"{len(found)} outline(s), largest first. Select one."),
            )
            return
        self.run_task(
            f"Fetching {candidate.label}",
            lambda _task: bnd.resolve_geometry(candidate),
            lambda geometry: self.wiz.project_page.save_rough(geometry, candidate.label, candidate.source),
        )

    def use_file(self, path: str) -> None:
        if not path or not Path(path).is_file():
            return
        try:
            geometry = bnd.file_geometry(Path(path))
        except RuntimeError as exc:
            QMessageBox.warning(self, "Region of interest", str(exc))
            return
        self.wiz.project_page.save_rough(geometry, Path(path).stem, path)

    def start_digitize(self) -> None:
        from .focus_dialog import DigitizeTool

        if self.digitize_tool is None:
            self.digitize_tool = DigitizeTool(self.wiz.canvas)
            self.digitize_tool.digitized.connect(self._digitized)
        self.wiz.previous_tool = self.wiz.canvas.mapTool()
        self.wiz.canvas.setMapTool(self.digitize_tool)
        self.wiz.iface.messageBar().pushInfo(
            "MUT Model Builder",
            "Click the outline vertices. Backspace undoes. Right-click or double-click closes the outline.",
        )

    def _digitized(self, geom: QgsGeometry) -> None:
        self.wiz._restore_tool()
        cloned = QgsGeometry(geom)
        cloned.transform(
            QgsCoordinateTransform(
                self.wiz.canvas.mapSettings().destinationCrs(),
                QgsCoordinateReferenceSystem("EPSG:4326"),
                QgsProject.instance(),
            )
        )
        self.wiz.project_page.save_rough(json.loads(cloned.asJson(7)), "Digitized outline", "QGIS map")
        host = getattr(self.wiz, "host", None)
        if host is not None:
            host.raise_()
            host.activateWindow()


class SitePage(QWizardPage):
    def __init__(self, wizard: "ModelBuilderWizard") -> None:
        super().__init__()
        self.wiz = wizard
        self.setTitle("Location")
        self.setSubTitle(
            "Click 'Pick on map' and then the project location on the QGIS map, or type the coordinates. "
            "Blue outline: regional model area (~30 m DEM). Detailed ~1 m surfaces are added later "
            "under Groundwater Flow (GWF) Domain."
        )
        self.lat = _spin(-90, 90, 0.0, 6, " deg", 0.01)
        self.lon = _spin(-180, 180, 0.0, 6, " deg", 0.01)
        pick = QPushButton("Pick on map")
        pick.clicked.connect(self.wiz.start_pick)
        osm = QPushButton("Add OpenStreetMap basemap")
        osm.clicked.connect(self.add_basemap)
        zoom = QPushButton("Zoom to regional area")
        zoom.clicked.connect(self.wiz.zoom_to_region)
        self.regional = _spin(1, 500, 20.0, 1, " km")
        self.auto_crs = QCheckBox("Use the UTM zone of the project location")
        self.auto_crs.setChecked(True)
        self.crs = QgsProjectionSelectionWidget()
        self.crs.setCrs(QgsCoordinateReferenceSystem("EPSG:32631"))

        buttons = QHBoxLayout()
        for button in (pick, osm, zoom):
            buttons.addWidget(button)
        form = QFormLayout(self)
        form.addRow("Latitude", self.lat)
        form.addRow("Longitude", self.lon)
        form.addRow("", buttons)
        form.addRow("Regional half-width", self.regional)
        form.addRow("", self.auto_crs)
        form.addRow("Model projection", self.crs)

        for box in (self.lat, self.lon, self.regional):
            box.valueChanged.connect(self.changed)
        self.auto_crs.toggled.connect(self.changed)
        self.crs.crsChanged.connect(self.wiz.update_rubber_bands)

    def changed(self) -> None:
        self.crs.setEnabled(not self.auto_crs.isChecked())
        if self.auto_crs.isChecked():
            self.crs.setCrs(QgsCoordinateReferenceSystem(f"EPSG:{utm_epsg(self.lat.value(), self.lon.value())}"))
        self.wiz.update_rubber_bands()

    def epsg(self) -> int:
        authid = self.crs.crs().authid()
        if not authid.upper().startswith("EPSG:"):
            raise ValueError(f"Choose an EPSG projected CRS (got '{authid}')")
        return int(authid.split(":", 1)[1])

    def add_basemap(self) -> None:
        layer = QgsRasterLayer(OSM_URI, "OpenStreetMap", "wms")
        if layer.isValid():
            QgsProject.instance().addMapLayer(layer)

    def initializePage(self) -> None:
        self.changed()

    def validatePage(self) -> bool:
        if self.lat.value() == 0.0 and self.lon.value() == 0.0:
            QMessageBox.warning(self, "Location", "Pick the project location on the map or enter its latitude and longitude.")
            return False
        crs = self.crs.crs()
        if crs.isGeographic() or crs.mapUnits() != Qgis.DistanceUnit.Meters:
            QMessageBox.warning(self, "Projection", "Choose a projected CRS in metres (e.g. a UTM zone).")
            return False
        try:
            self.epsg()
        except ValueError as exc:
            QMessageBox.warning(self, "Projection", str(exc))
            return False
        return True


class _CurrentPageStack(QStackedWidget):
    """Size to the page on screen so a hidden boundary tool does not stretch the task."""

    def __init__(self) -> None:
        super().__init__()
        self.currentChanged.connect(self._refit)

    def _refit(self, _index: int) -> None:
        self.updateGeometry()
        parent = self.parentWidget()
        if parent is not None and parent.layout() is not None:
            parent.layout().invalidate()
            parent.updateGeometry()

    def sizeHint(self):  # noqa: N802
        current = self.currentWidget()
        if current is None:
            return super().sizeHint()
        hint = current.sizeHint()
        if hint.height() < 0:
            return QSize(0, 0)
        return hint

    def minimumSizeHint(self):  # noqa: N802
        current = self.currentWidget()
        if current is None:
            return super().minimumSizeHint()
        hint = current.minimumSizeHint()
        if hint.height() < 0:
            return QSize(0, 0)
        return hint


class BoundaryPage(QWizardPage):
    MODE_LABELS = {
        "square": "Square around the project location (regional half-width on the Location page)",
        "rectangle": "Rectangle drawn on the QGIS map",
        "watershed": "Watershed found online by name",
        "drains": "Watershed draining to the project location",
        "file": "Polygon(s) from a vector file",
    }

    def __init__(self, wizard: "ModelBuilderWizard") -> None:
        super().__init__()
        self.wiz = wizard
        if getattr(wizard, "embedded", False):
            self.MODE_LABELS = {
                "square": "Square around the location",
                "rectangle": "Rectangle on the map",
                "watershed": "River or watershed name",
                "drains": "Watershed draining to the location",
                "file": "Polygon file",
            }
        self.setTitle("Model boundary")
        self.setSubTitle(
            "The regional grid covers the boundary extent plus the margin; rasters stay rectangular and the boundary "
            "is saved as 1_data/boundary/model_boundary.geojson. Green outline: model boundary."
        )
        self.group = QButtonGroup(self)
        layout = QVBoxLayout(self)
        for i, (mode, text) in enumerate(self.MODE_LABELS.items()):
            radio = QRadioButton(text)
            radio.setProperty("mode", mode)
            self.group.addButton(radio, i)
            layout.addWidget(radio)
        self.group.button(0).setChecked(True)

        embedded = getattr(wizard, "embedded", False)
        self.stack = _CurrentPageStack() if embedded else QStackedWidget()
        self.stack.addWidget(QWidget())

        rect_panel = QWidget()
        rect_row = QHBoxLayout(rect_panel)
        draw = QPushButton("Draw rectangle on map")
        draw.clicked.connect(lambda: self.wiz.begin_extent("boundary"))
        rect_row.addWidget(draw)
        rect_row.addWidget(QLabel("Click and drag on the QGIS map."))
        rect_row.addStretch()
        self.stack.addWidget(rect_panel)

        ws_panel = QWidget()
        ws = QVBoxLayout(ws_panel)
        row = QHBoxLayout()
        self.ws_name = QLineEdit()
        self.ws_name.setPlaceholderText("Watershed, basin or river name, e.g. Boulder Creek")
        self.ws_name.returnPressed.connect(self.search)
        self.search_button = QPushButton("Search")
        self.search_button.clicked.connect(self.search)
        self.search_button.setAutoDefault(False)
        row.addWidget(self.ws_name, 1)
        row.addWidget(self.search_button)
        ws.addLayout(row)
        self.results = QListWidget()
        self.results.itemDoubleClicked.connect(lambda _item: self.use_selected())
        if embedded:
            self.results.setMaximumHeight(96)
        ws.addWidget(self.results)
        row = QHBoxLayout()
        self.use_button = QPushButton("Use selected")
        self.use_button.clicked.connect(self.use_selected)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self.cancel_task)
        self.busy = QProgressBar()
        self.busy.setRange(0, 0)
        self.busy.setVisible(False)
        for w in (self.use_button, self.cancel_button, self.busy):
            row.addWidget(w)
        ws.addLayout(row)
        if not embedded:
            ws.addWidget(
                QLabel(
                    "Sources: USGS Watershed Boundary Dataset (US), OpenStreetMap rivers and basins, and Global Watersheds "
                    "(MERIT-Hydro) delineation. A river is delineated at several outlets; pick the outline that fits."
                )
            )
        self.stack.addWidget(ws_panel)

        drain_panel = QWidget()
        drain_layout = QVBoxLayout(drain_panel)
        drain_layout.setContentsMargins(0, 0, 0, 0)
        drain_note = QLabel(
            "The area upstream of the latitude and longitude, from Global Watersheds (MERIT-Hydro)."
        )
        drain_note.setWordWrap(True)
        self.at_site_button = QPushButton("Delineate")
        self.at_site_button.setAutoDefault(False)
        self.at_site_button.clicked.connect(self.at_site)
        drain_layout.addWidget(drain_note)
        drain_layout.addWidget(self.at_site_button)
        self.stack.addWidget(drain_panel)

        file_panel = QWidget()
        file_row = QHBoxLayout(file_panel)
        self.file = QgsFileWidget()
        self.file.setFilter("Vector files (*.shp *.gpkg *.geojson *.json *.kml *.gml);;All files (*)")
        self.file.fileChanged.connect(self.use_file)
        file_row.addWidget(self.file)
        self.stack.addWidget(file_panel)
        layout.addWidget(self.stack)

        self.margin = _spin(0, 100, 1.0, 2, " km", 0.5)
        self.margin.valueChanged.connect(self.wiz.update_rubber_bands)
        form = QFormLayout()
        form.addRow("Margin around boundary", self.margin)
        layout.addLayout(form)
        self.status = QLabel("")
        self.status.setWordWrap(True)
        layout.addWidget(self.status)

        self.group.idToggled.connect(self.mode_changed)
        self.candidates: list[bnd.BoundaryCandidate] = []
        self.task: QgsTask | None = None
        self.messages: list[str] = []
        self.applied_mode = ""
        self.boundary_file = ""
        self.boundary_name = ""
        self.boundary_source = ""
        self.set_busy(False)
        if isinstance(self.stack, _CurrentPageStack):
            self.stack.updateGeometry()

    def mode(self) -> str:
        return self.group.checkedButton().property("mode")

    def set_mode(self, mode: str) -> None:
        self.group.button(list(self.MODE_LABELS).index(mode)).setChecked(True)

    def mode_changed(self, _id: int, checked: bool) -> None:
        if not checked:
            return
        self.stack.setCurrentIndex(self.group.checkedId())
        self.margin.setEnabled(self.mode() != "square")
        self.show_status()
        self.wiz.update_rubber_bands()

    def boundary_fields(self) -> dict:
        mode = self.mode()
        if mode == "square" or mode != self.applied_mode:
            return {"boundary_mode": mode, "boundary_margin_km": self.margin.value()}
        return {
            "boundary_mode": mode,
            "boundary_file": self.boundary_file,
            "boundary_name": self.boundary_name,
            "boundary_source": self.boundary_source,
            "boundary_margin_km": self.margin.value(),
        }

    def has_geometry(self) -> bool:
        return self.mode() == self.applied_mode and bool(self.boundary_file) and Path(self.boundary_file).exists()

    def show_status(self) -> None:
        if self.mode() == "square":
            self.status.setText("")
        elif not self.has_geometry():
            self.status.setText("No boundary chosen yet.")
        else:
            try:
                area = bnd.boundary_area_km2(Path(self.boundary_file), self.wiz.site_page.epsg())
                area_text = f"{area:,.1f} km2"
            except (RuntimeError, ValueError):
                area_text = "area unknown"
            self.status.setText(f"<b>Boundary:</b> {self.boundary_name} ({area_text})<br>Source: {self.boundary_source}")

    def apply(self, geometry: dict, mode: str, name: str, source: str, citation: str = "") -> None:
        self._release_boundary_layer()
        project = self.wiz.build_project(include_data=False, boundary=False)
        bnd.apply_geometry(project, geometry, mode, name, source, citation)
        self.record(project)

    def apply_candidate(self, candidate: bnd.BoundaryCandidate) -> None:
        self._release_boundary_layer()
        project = self.wiz.build_project(include_data=False, boundary=False)
        bnd.apply_candidate(project, candidate)
        self.record(project)

    def record(self, project: Project) -> None:
        self.applied_mode = project.boundary_mode
        self.boundary_file = project.boundary_file
        self.boundary_name = project.boundary_name
        self.boundary_source = project.boundary_source
        self._persist_boundary(project)
        self.show_status()
        self._show_boundary_layer(project)
        self.wiz.update_rubber_bands()
        self.wiz.zoom_to_region()
        self._log(f"Model boundary: {self.boundary_name} ({self.boundary_source})")

    def _log(self, text: str, level: Qgis.MessageLevel = Qgis.MessageLevel.Info) -> None:
        QgsMessageLog.logMessage(text, "MUT Model Builder", level)

    def _release_boundary_layer(self) -> None:
        release_model_boundary(QgsProject.instance())

    def _show_boundary_layer(self, project: Project) -> None:
        if not project.boundary_file or not Path(project.boundary_file).is_file():
            return
        added = show_model_boundary(QgsProject.instance(), project)
        if added:
            self.wiz.canvas.refresh()
            return
        text = f"The boundary was saved but could not be added to the map:\n{project.boundary_file}"
        self.status.setText(text)
        self._log(text, Qgis.MessageLevel.Warning)
        QMessageBox.warning(self, "Model boundary", text)

    def _open_projects(self) -> list[Project]:
        found: list[Project] = []
        if isinstance(self.wiz.loaded, Project):
            found.append(self.wiz.loaded)
        host = getattr(self.wiz, "host", None)
        session = getattr(host, "session", None)
        if session is None:
            return found
        for name in ("mesh", "focus", "wells", "obs", "streams", "build"):
            dialog = getattr(session, name, None)
            current = getattr(dialog, "project", None)
            if isinstance(current, Project) and all(current is not item for item in found):
                found.append(current)
        return found

    def _persist_boundary(self, project: Project) -> None:
        """Write the outline onto project.yaml and any project already open in this session.

        Only the boundary fields change. Meshes saved by a later step stay as they are.
        """
        mode = project.boundary_mode
        boundary_file = project.boundary_file
        name = project.boundary_name
        source = project.boundary_source
        margin = float(self.margin.value())
        for current in self._open_projects():
            current.boundary_mode = mode
            current.boundary_file = boundary_file
            current.boundary_name = name
            current.boundary_source = source
            current.boundary_margin_km = margin
        folder = self.wiz.project_page.output.filePath().strip() or project.output_folder
        if not folder:
            return
        yaml_path = Path(folder) / "project.yaml"
        try:
            if yaml_path.is_file():
                stored = Project.load(yaml_path)
                stored.boundary_mode = mode
                stored.boundary_file = boundary_file
                stored.boundary_name = name
                stored.boundary_source = source
                stored.boundary_margin_km = margin
                stored.save(yaml_path)
            else:
                stored = self.wiz.build_project(include_data=False)
                stored.save(yaml_path)
        except (OSError, RuntimeError, ValueError, TypeError) as exc:
            text = f"The outline was saved, but the project file was not updated:\n{exc}"
            self._log(text, Qgis.MessageLevel.Warning)
            QMessageBox.warning(self, "Model boundary", text)
            return
        self.wiz.loaded = stored
        host = getattr(self.wiz, "host", None)
        session = getattr(host, "session", None)
        mesh = getattr(session, "mesh", None)
        if mesh is not None and getattr(mesh, "project", None) is not None:
            try:
                mesh.show_preview()
            except Exception:  # noqa: BLE001 (a preview error must not hide the outline)
                update = getattr(mesh, "update_buttons", None)
                if update is not None:
                    update()

    def use_rectangle(self, rect: QgsRectangle, crs: QgsCoordinateReferenceSystem) -> None:
        geom = QgsGeometry.fromRect(rect).densifyByCount(20)
        geom.transform(QgsCoordinateTransform(crs, QgsCoordinateReferenceSystem("EPSG:4326"), QgsProject.instance()))
        self.apply(json.loads(geom.asJson(7)), "rectangle", "Rectangle drawn on map", "QGIS map")

    def use_file(self, path: str) -> None:
        if not path or not Path(path).is_file():
            return
        try:
            geometry = bnd.file_geometry(Path(path))
        except RuntimeError as exc:
            QMessageBox.warning(self, "Boundary file", str(exc))
            return
        self.apply(geometry, "file", Path(path).stem, path)

    def set_busy(self, busy: bool) -> None:
        for w in (self.search_button, self.at_site_button, self.use_button, self.ws_name):
            w.setEnabled(not busy)
        self.cancel_button.setEnabled(busy)
        self.busy.setVisible(busy)

    def run_task(self, title: str, function, done) -> None:
        """Run ``function(task)`` in the background; ``done(result)`` runs on the main thread."""
        self.messages = []

        def finished(exception, result=None) -> None:
            self.task = None
            self.set_busy(False)
            if exception is not None:
                detail = "<br>".join(self.messages)
                self.status.setText(f"{title} failed: {exception}" + (f"<br><small>{detail}</small>" if detail else ""))
                text = f"{title} failed:\n{exception}"
                if self.messages:
                    text += "\n" + "\n".join(self.messages)
                self._log(text, Qgis.MessageLevel.Warning)
                QMessageBox.warning(self, "Model boundary", text)
                return
            if result is not None:
                done(result)

        self.task = QgsTask.fromFunction(title, function, on_finished=finished, flags=QgsTask.Flag.CanCancel)
        self.set_busy(True)
        self.status.setText(f"{title} ...")
        QgsApplication.taskManager().addTask(self.task)

    def cancel_task(self) -> None:
        if self.task is not None:
            self.task.cancel()

    def near(self) -> tuple[float, float] | None:
        lat, lon = self.wiz.site_page.lat.value(), self.wiz.site_page.lon.value()
        return None if lat == 0.0 and lon == 0.0 else (lat, lon)

    def list_candidates(self, candidates: list[bnd.BoundaryCandidate], note: str) -> None:
        self.candidates = candidates
        self.results.clear()
        for c in candidates:
            self.results.addItem(("[river] " if c.kind == "river" else "") + c.display)
        if candidates:
            self.results.setCurrentRow(0)
        log = "<br>".join(self.messages)
        self.status.setText(note + (f"<br><small>{log}</small>" if log else ""))

    def search(self) -> None:
        name = self.ws_name.text().strip()
        if not name or self.task is not None:
            return
        near = self.near()
        self.run_task(
            f"Searching for '{name}'",
            lambda _task: bnd.search_watersheds(name, near, log=self.messages.append),
            lambda found: self.list_candidates(
                found, f"{len(found)} candidate(s). Select one and click 'Use selected'; rivers are delineated at several outlets."
            ),
        )

    def at_site(self) -> None:
        near = self.near()
        if near is None or self.task is not None:
            self.status.setText("Enter the latitude and longitude first.")
            return

        def apply_one(found: list[bnd.BoundaryCandidate]) -> None:
            if not found:
                text = "No watershed was delineated for this location."
                self.status.setText(text)
                self._log(text, Qgis.MessageLevel.Warning)
                QMessageBox.warning(self, "Model boundary", text)
                return
            candidate = found[0]
            try:
                self._release_boundary_layer()
                project = self.wiz.build_project(include_data=False, boundary=False)
                bnd.apply_geometry(
                    project,
                    bnd.resolve_geometry(candidate),
                    "drains",
                    candidate.label,
                    candidate.source,
                    candidate.citation,
                )
            except (OSError, RuntimeError, ValueError, TypeError) as exc:
                self.status.setText(str(exc))
                self._log(str(exc), Qgis.MessageLevel.Warning)
                QMessageBox.warning(self, "Model boundary", str(exc))
                return
            self.record(project)

        self.run_task(
            "Delineating the watershed draining to the location",
            lambda _task: [bnd.delineate(*near)],
            apply_one,
        )

    def use_selected(self) -> None:
        row = self.results.currentRow()
        if row < 0 or row >= len(self.candidates) or self.task is not None:
            return
        candidate = self.candidates[row]
        if candidate.kind == "river":
            near = self.near()
            self.run_task(
                f"Delineating outlets along {candidate.ref.get('name', candidate.label)}",
                lambda task: bnd.river_outlets(candidate, near, log=self.messages.append, is_canceled=task.isCanceled),
                lambda found: self.list_candidates(
                    found, f"{len(found)} watershed(s) along the river, largest first. Select one and click 'Use selected'."
                ),
            )
            return
        self.run_task(
            f"Fetching {candidate.label}",
            lambda _task: bnd.resolve_geometry(candidate),
            lambda _geometry: self.apply_candidate(candidate),
        )

    def validatePage(self) -> bool:
        if self.task is not None:
            QMessageBox.warning(self, "Model boundary", "Wait for the search to finish or cancel it.")
            return False
        if self.mode() == "square":
            return True
        if not self.has_geometry():
            QMessageBox.warning(self, "Model boundary", "Choose a boundary for the selected option, or use the square.")
            return False
        lat, lon = self.wiz.site_page.lat.value(), self.wiz.site_page.lon.value()
        if not bnd.contains_point(Path(self.boundary_file), lat, lon):
            answer = QMessageBox.question(
                self, "Model boundary", "The project location lies outside the model boundary. Continue anyway?"
            )
            return answer == QMessageBox.StandardButton.Yes
        return True


class DataPage(QWizardPage):
    def __init__(self, wizard: "ModelBuilderWizard") -> None:
        super().__init__()
        self.wiz = wizard
        self.setTitle("Existing data")
        self.setSubTitle(
            "Optional. Choose the folder holding existing project data. Rasters and vector files are listed with a "
            "suggested role; local files take priority over downloads. Set unwanted files to 'ignore'."
        )
        self.folder = QgsFileWidget()
        self.folder.setStorageMode(QgsFileWidget.StorageMode.GetDirectory)
        scan = QPushButton("Scan folder")
        scan.clicked.connect(self.scan)
        self.table = QTableWidget(0, 3)
        self.table.setHorizontalHeaderLabels(["Role", "File", "Details"])
        if getattr(wizard, "embedded", False):
            self.table.setMaximumHeight(8 * 18 + 24)
            self.table.verticalHeader().setDefaultSectionSize(18)
        header = self.table.horizontalHeader()
        header.setSectionResizeMode(0, QHeaderView.ResizeMode.ResizeToContents)
        header.setSectionResizeMode(1, QHeaderView.ResizeMode.Interactive)
        header.setSectionResizeMode(2, QHeaderView.ResizeMode.Stretch)
        self.status = QLabel("")
        self.scanned_folder = ""

        row = QHBoxLayout()
        row.addWidget(self.folder)
        row.addWidget(scan)
        layout = QVBoxLayout(self)
        layout.addLayout(row)
        layout.addWidget(self.table)
        layout.addWidget(self.status)

    def initializePage(self) -> None:
        folder = self.folder.filePath().strip()
        if folder and folder != self.scanned_folder and self.table.rowCount() == 0:
            self.scan()

    def scan(self) -> None:
        folder = self.folder.filePath().strip()
        if not folder or not Path(folder).is_dir():
            self.status.setText("Choose an existing folder first.")
            return
        QgsApplication.setOverrideCursor(Qt.CursorShape.WaitCursor)
        try:
            project = self.wiz.build_project(include_data=False)
            items = scan_folder(Path(folder), centre_lat=project.lat, region=project.regional_grid().geo_bbox())
        finally:
            QgsApplication.restoreOverrideCursor()
        self.set_rows([(str(i.path), i.suggested_role, i.summary) for i in items])
        self.scanned_folder = folder
        used = sum(1 for i in items if i.suggested_role != "ignore")
        self.status.setText(f"{len(items)} file(s) found; {used} assigned a role.")

    def set_rows(self, rows: list[tuple[str, str, str]]) -> None:
        self.table.setRowCount(0)
        for path, role, details in rows:
            r = self.table.rowCount()
            self.table.insertRow(r)
            combo = QComboBox()
            combo.addItems(ROLES)
            combo.setCurrentText(role)
            self.table.setCellWidget(r, 0, combo)
            item = QTableWidgetItem(path)
            item.setFlags(item.flags() & ~Qt.ItemFlag.ItemIsEditable)
            self.table.setItem(r, 1, item)
            info = QTableWidgetItem(details)
            info.setFlags(info.flags() & ~Qt.ItemFlag.ItemIsEditable)
            self.table.setItem(r, 2, info)
        self.table.resizeColumnToContents(1)

    def data_files(self) -> list[DataFile]:
        files = []
        for r in range(self.table.rowCount()):
            role = self.table.cellWidget(r, 0).currentText()
            files.append(DataFile(self.table.item(r, 1).text(), role))
        return files


class SourcesPage(QWizardPage):
    def __init__(self, wizard: "ModelBuilderWizard") -> None:
        super().__init__()
        self.wiz = wizard
        self.setTitle("Sources and options")
        self.setSubTitle(
            "Download sources are tried in the order listed, only where local files leave gaps. "
            "Sources that do not cover the regional area are disabled."
        )
        self.checks: dict[str, QCheckBox] = {}
        self.embedded = getattr(wizard, "embedded", False)
        layout = QVBoxLayout(self)
        if self.embedded:
            layout.setContentsMargins(0, 0, 0, 0)
        for kind in KINDS:
            group = QGroupBox(KIND_TITLES[kind])
            box = QVBoxLayout(group)
            for provider in [p for p in PROVIDERS if p.kind == kind]:
                check = QCheckBox(provider.name)
                tip = [f"Vertical accuracy: {provider.vertical_accuracy or 'n/a'}", f"Datum: {provider.vertical_datum or 'n/a'}"]
                if provider.licence:
                    tip.append(f"Licence: {provider.licence}")
                check.setToolTip("\n".join(tip))
                self.checks[provider.id] = check
                if self.embedded:
                    layout.addWidget(check)
                else:
                    box.addWidget(check)
            if not self.embedded:
                layout.addWidget(group)
            else:
                group.hide()
                group.setParent(self)

        self.api_key = QLineEdit(QgsSettings().value(f"{SETTINGS}/opentopography_api_key", "", type=str))
        self.api_key.setEchoMode(QLineEdit.EchoMode.Password)
        self.api_key.setPlaceholderText("free key from portal.opentopography.org (optional)")
        self.api_key.textChanged.connect(self.initializePage)

        opts = Options()
        self.coarse_res = _spin(5, MAX_REGIONAL_RES_M, opts.coarse_resolution_m, 1, " m")
        self.fine_res = _spin(0.25, 30, opts.fine_resolution_m, 2, " m", 0.5)
        self.min_thick = _spin(0, 100, opts.min_thickness_m, 2, " m", 0.5)
        self.lakes = QCheckBox(
            "Measured bathymetry if available, otherwise estimated"
            if self.embedded
            else "Correct lakes with bathymetry (measured surveys where available, otherwise estimated)"
        )
        self.lakes.setChecked(opts.lake_bathymetry)
        self.lakes.setToolTip(
            "Lidar DEMs show lakes as a flat water surface. When checked, lakes, ponds and reservoirs from OpenStreetMap "
            "are lowered to a lake bottom: local bathymetry files first, then measured surveys (Ontario MNRF), then an "
            "estimate from lake shape and surrounding slope. The report lists every lake and how its depth was found."
        )
        self.lake_area = _spin(0.1, 10000, opts.lake_min_area_ha, 1, " ha", 1.0)
        if not self.embedded:
            self.lakes.toggled.connect(self.lake_area.setEnabled)
        self.climate = QCheckBox(
            "Download climate and outlet flows" if self.embedded else "Retrieve precipitation, temperature and outlet river flows from the internet"
        )
        self.climate.setChecked(opts.climate_retrieval)
        self.climate.setToolTip(
            "Downloads domain-mean daily precipitation and temperature "
            "(Daymet in North America, otherwise Open-Meteo ERA5) and PET, plus discharge near level-1 outlets "
            "(ECCC, then USGS, then K-water in South Korea). Writes 1_data/climate and 1_data/flows."
        )
        self.refresh = QCheckBox("Ignore cached downloads (fetch again)")
        self.dem_30 = QRadioButton("30 m default", self)
        self.dem_1 = QRadioButton("1 m lidar", self)
        self.dem_30.setChecked(True)
        dem_group = QButtonGroup(self)
        dem_group.addButton(self.dem_30)
        dem_group.addButton(self.dem_1)
        self.dem_30.toggled.connect(self._dem_product_changed)
        self.include_streams = QCheckBox("Include", self)
        self.include_lakes = QCheckBox("Include", self)
        self.include_dams = QCheckBox("Include", self)
        self.include_climate = QCheckBox("Include", self)
        for box in (self.include_streams, self.include_lakes, self.include_dams, self.include_climate):
            box.setChecked(False)

        form = QFormLayout()
        self.options_form = form
        form.addRow("OpenTopography API key", self.api_key)
        if self.embedded:
            # The ground-surface page chooses 30 m or 1 m. Smallest lake is on the Lakes page.
            for hidden in (self.coarse_res, self.fine_res, self.min_thick, self.lakes):
                hidden.setParent(self)
                hidden.hide()
        else:
            form.addRow("Regional cell size", self.coarse_res)
            form.addRow("Focus-area cell size (default)", self.fine_res)
            form.addRow("Minimum surficial thickness", self.min_thick)
            form.addRow("", self.lakes)
        form.addRow("Smallest lake", self.lake_area)
        form.addRow("", self.climate)
        form.addRow("", self.refresh)
        layout.addLayout(form)
        self._selected: set[str] | None = None
        if self.embedded:
            self._dem_product_changed()

    def _dem_product_changed(self, _checked: bool = False) -> None:
        """Show the providers for the selected ground-surface product. Bedrock stays visible."""
        if not self.embedded:
            return
        fine = self.dem_1.isChecked()
        self.coarse_res.setValue(1.0 if fine else 30.0)
        for provider in PROVIDERS:
            check = self.checks.get(provider.id)
            if check is None:
                continue
            if provider.kind == "bedrock":
                visible = True
            elif provider.kind == "fine":
                visible = fine
            else:
                visible = not fine
            check.setVisible(visible)
            if not visible:
                check.setChecked(False)

    def initializePage(self) -> None:
        try:
            project = self.wiz.build_project(include_data=False)
        except ValueError:
            return
        bbox = project.regional_grid().geo_bbox()
        keys = self.api_keys()
        for provider in PROVIDERS:
            check = self.checks[provider.id]
            covers = provider.covers(bbox)
            needs_key = provider.missing_key(keys)
            check.setEnabled(covers and not needs_key)
            label = provider.name
            if not covers:
                label += "  (does not cover this area)"
            elif needs_key:
                label += "  (needs an API key)"
            check.setText(label)
            wanted = self._selected is None or provider.id in self._selected
            check.setChecked(covers and not needs_key and wanted)
        if self.embedded:
            self._dem_product_changed()

    def set_selected(self, ids: list[str]) -> None:
        self._selected = set(ids) if ids else None

    def api_keys(self) -> dict:
        return {"opentopography": self.api_key.text().strip()}

    def selected(self) -> list[str]:
        chosen = []
        for pid, check in self.checks.items():
            if not check.isChecked() or not check.isEnabled():
                continue
            if self.embedded and not check.isVisible():
                continue
            chosen.append(pid)
        return chosen

    def options(self) -> Options:
        fixed = Options()
        if self.embedded:
            coarse = 1.0 if self.dem_1.isChecked() else fixed.coarse_resolution_m
            lakes = True
            climate = self.include_climate.isChecked()
            include_streams = self.include_streams.isChecked()
            include_lakes = self.include_lakes.isChecked()
            include_dams = self.include_dams.isChecked()
            include_climate = climate
        else:
            coarse = self.coarse_res.value()
            lakes = self.lakes.isChecked()
            climate = self.climate.isChecked()
            include_streams = True
            include_lakes = True
            include_dams = True
            include_climate = climate
        return Options(
            coarse_resolution_m=coarse,
            fine_resolution_m=self.fine_res.value(),
            min_thickness_m=self.min_thick.value(),
            lake_bathymetry=lakes,
            lake_min_area_ha=self.lake_area.value(),
            climate_retrieval=climate,
            include_streams=include_streams,
            include_lakes=include_lakes,
            include_dams=include_dams,
            include_climate=include_climate,
        )

    def validatePage(self) -> bool:
        QgsSettings().setValue(f"{SETTINGS}/opentopography_api_key", self.api_key.text().strip())
        self._selected = set(self.selected())
        try:
            level, text = regional_size(self.wiz.build_project(include_data=False))
        except ValueError:
            return True
        return level != "too_large" or confirm_grid_size(self, "Regional grid", level, text)


class RunPage(QWizardPage):
    def __init__(self, wizard: "ModelBuilderWizard") -> None:
        super().__init__()
        self.wiz = wizard
        self.setTitle("Run")
        self.setSubTitle("Save the project file and build the surfaces. Downloads run in the background.")
        self.summary = QLabel()
        self.summary.setWordWrap(True)
        self.run_button = QPushButton("Run")
        self.cancel_button = QPushButton("Cancel run")
        self.report_button = QPushButton("Open report")
        self.cancel_button.setEnabled(False)
        self.report_button.setEnabled(False)
        self.run_button.clicked.connect(self.start)
        self.cancel_button.clicked.connect(self.cancel)
        self.report_button.clicked.connect(self.open_report)
        self.progress = QProgressBar()
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        self.task: PipelineTask | None = None
        self.done_ok = False

        row = QHBoxLayout()
        for button in (self.run_button, self.cancel_button, self.report_button):
            row.addWidget(button)
        layout = QVBoxLayout(self)
        layout.addWidget(self.summary)
        layout.addLayout(row)
        layout.addWidget(self.progress)
        layout.addWidget(self.log)

    def initializePage(self) -> None:
        project = self.wiz.build_project()
        reg = project.regional_grid()
        used = [f for f in project.data_files if f.role != "ignore"]
        if project.has_boundary:
            boundary = f"Boundary: {project.boundary_name} ({project.boundary_mode}, {project.boundary_margin_km:g} km margin).<br>"
        elif project.rough_area_file and Path(project.rough_area_file).is_file():
            boundary = (
                "Boundary: not set. Regional grid follows the rough area plus "
                f"{project.boundary_margin_km:g} km margin.<br>"
            )
        else:
            boundary = f"Boundary: square, {project.regional_buffer_km:g} km half-width.<br>"
        level, size_text = regional_size(project)
        if level == "too_large":
            size_text = f"<span style='color:#b00'><b>Too large to run:</b> {size_text}</span><br>"
        elif level:
            size_text = f"<span style='color:#b00'>{size_text} You will be asked to confirm.</span><br>"
        self.summary.setText(
            f"<b>{project.name}</b> at {project.lat:.5f}, {project.lon:.5f} in EPSG:{project.epsg}.<br>"
            + boundary
            + f"Regional grid {reg.width} x {reg.height} at {reg.res:g} m ({reg.cells / 1e6:,.1f} million cells). "
            "Add ~1 m focus areas afterwards under Groundwater Flow (GWF) Domain.<br>"
            + size_text
            + f"{len(used)} local file(s) in use; {len(project.providers)} download source(s) enabled.<br>"
            + (
                f"Lake bathymetry: on (lakes of {project.options.lake_min_area_ha:g} ha or more).<br>"
                if project.options.lake_bathymetry
                else "Lake bathymetry: off (lakes keep the DEM water surface).<br>"
            )
            + (
                "Climate and outlet flows: retrieve from the internet.<br>"
                if project.options.climate_retrieval
                else "Climate and outlet flows: off.<br>"
            )
            + f"Outputs: {project.surfaces_dir}"
        )

    def isComplete(self) -> bool:
        return self.done_ok

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)

    def start(self) -> None:
        if not self.wiz.project_page.validatePage():
            return
        try:
            project = self.wiz.build_project()
        except ValueError as exc:
            QMessageBox.warning(self, "Project", str(exc))
            return
        if not confirm_grid_size(self, "Regional grid", *regional_size(project)):
            return
        path = project.save()
        self.log.clear()
        self.append(f"Saved {path}")
        self._cancel_logged = False
        release_surfaces_layers(QgsProject.instance(), project)
        self.task = PipelineTask(project, self.wiz.sources_page.api_keys(), self.wiz.sources_page.refresh.isChecked())
        self.task.message.connect(self.append)
        self.task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.task.completed.connect(self.on_completed)
        self.run_button.setEnabled(False)
        self.cancel_button.setEnabled(True)
        self.report_button.setEnabled(False)
        QgsApplication.taskManager().addTask(self.task)

    def cancel(self) -> None:
        if self.task is None:
            return
        if not getattr(self, "_cancel_logged", False):
            self.append("Cancel requested — stopping after the current GDAL/download step…")
            self._cancel_logged = True
        self.task.cancel()

    def on_completed(self, ok: bool) -> None:
        task, self.task = self.task, None
        self.run_button.setEnabled(True)
        self.cancel_button.setEnabled(False)
        if task is None:
            return
        if not ok or task.result is None:
            self.append(task.error or "Run failed.")
            return
        result = task.result
        project = task.project
        qproject = QgsProject.instance()
        if not qproject.mapLayers():
            qproject.setCrs(QgsCoordinateReferenceSystem(f"EPSG:{project.epsg}"))
        populate(qproject, project, result, add_basemap=False)
        add_rough_area_layers(qproject, project)
        try:
            self.append(refresh_qgz(project, result))
        except RuntimeError as exc:
            self.append(str(exc))
        bind_open_qgz(project)
        self.wiz.zoom_to_region()
        self.report_path = result.report_path
        self.report_button.setEnabled(result.report_path is not None)
        self.append(f"Report: {result.report_path}")
        self.done_ok = True
        self.completeChanged.emit()
        host = getattr(self.wiz, "host", None)
        if host is not None:
            host.set_project_path(str(project.yaml_path), source="wizard", force=True)

    def open_report(self) -> None:
        if getattr(self, "report_path", None):
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(self.report_path)))


class ModelBuilderWizard(QWizard):
    def __init__(self, iface, embedded: bool = False) -> None:
        super().__init__(None if embedded else iface.mainWindow())
        self.iface = iface
        self.canvas = iface.mapCanvas()
        self.embedded = embedded
        self.host = None
        if not embedded:
            self.setWindowTitle("MUT Model Builder")
            self.setWizardStyle(QWizard.WizardStyle.ModernStyle)
            self.setOption(QWizard.WizardOption.NoCancelButtonOnLastPage, False)
            self.resize(820, 640)

        self.project_page = ProjectPage(self)
        self.region_page = RegionPage(self)
        self.region_page.setParent(self)
        self.region_page.hide()
        self.site_page = SitePage(self)
        self.boundary_page = BoundaryPage(self)
        self.data_page = DataPage(self)
        self.sources_page = SourcesPage(self)
        self.run_page = RunPage(self)
        if not embedded:
            pages = (
                self.project_page,
                self.site_page,
                self.boundary_page,
                self.data_page,
                self.sources_page,
                self.run_page,
            )
            for page in pages:
                self.addPage(page)
            self.finished.connect(lambda _result: self.cleanup())
        else:
            self.setWindowFlags(Qt.WindowType.Widget)
            self.hide()

        self.region_band = self._band(QColor(30, 90, 200))
        self.boundary_band = self._band(QColor(26, 150, 65))
        self.boundary_band.setWidth(3)
        self.pick_tool: QgsMapToolEmitPoint | None = None
        self.extent_tool: QgsMapToolExtent | None = None
        self.previous_tool = None
        self.extent_target = "boundary"
        self.loaded: Project | None = None

    def _band(self, colour: QColor) -> QgsRubberBand:
        band = QgsRubberBand(self.canvas, Qgis.GeometryType.Polygon)
        band.setStrokeColor(colour)
        band.setFillColor(QColor(0, 0, 0, 0))
        band.setWidth(2)
        return band

    def build_project(self, include_data: bool = True, boundary: bool = True) -> Project:
        site = self.site_page
        out = self.project_page.output.filePath().strip()
        # Keep meshes/models/focus from a loaded project.yaml so re-Run does not wipe them.
        extra = (
            {
                "created": self.loaded.created,
                "focus_areas": list(self.loaded.focus_areas),
                "meshes": list(self.loaded.meshes),
                "models": list(self.loaded.models),
            }
            if self.loaded
            else {}
        )
        if boundary:
            extra.update(self.boundary_page.boundary_fields())
        return Project(
            **extra,
            name=self.project_page.name.text().strip() or "project",
            description=self.project_page.description.toPlainText().strip(),
            length_units=self.project_page.length_units.currentData() or "meters",
            time_units=self.project_page.time_units.currentData() or "days",
            lat=site.lat.value(),
            lon=site.lon.value(),
            output_folder=out or os.getcwd(),
            data_folder=self.data_page.folder.filePath().strip(),
            regional_buffer_km=site.regional.value(),
            epsg=site.epsg(),
            providers=self.sources_page.selected() if include_data else [],
            data_files=self.data_page.data_files() if include_data else [],
            options=self.sources_page.options(),
            rough_area_file=self.project_page.rough_area_file,
        )

    def show(self) -> None:
        host = getattr(self, "host", None)
        if host is not None:
            host.show()
            return
        super().show()

    def raise_(self) -> None:  # noqa: A003
        host = getattr(self, "host", None)
        if host is not None:
            host.raise_()
            return
        super().raise_()

    def activateWindow(self) -> None:
        host = getattr(self, "host", None)
        if host is not None:
            host.activateWindow()
            return
        super().activateWindow()

    def load_yaml(self) -> None:
        path, _ = QFileDialog.getOpenFileName(self, "Open project.yaml", "", "Project files (*.yaml *.yml)")
        if path:
            self.load_yaml_path(path, notify_host=True)

    def load_yaml_path(self, path: str, *, notify_host: bool = False) -> bool:
        try:
            project = Project.load(Path(path))
        except (OSError, ValueError, TypeError) as exc:
            QMessageBox.warning(self, "Open project", f"Could not read {path}:\n{exc}")
            return False
        self.apply_project(project)
        if notify_host:
            host = getattr(self, "host", None)
            if host is not None:
                host.set_project_path(path, source="wizard")
        return True

    def apply_project(self, project: Project) -> None:
        if self.project_page.gather_busy():
            self.project_page.cancel_gather()
        self.project_page.note_gather_outcome("")
        self.loaded = project
        self.project_page.rough_geometry = None
        self.project_page.rough_area_file = project.rough_area_file
        self.project_page.name.setText(project.name)
        self.project_page.description.setPlainText(project.description)
        self.project_page.output.setFilePath(project.output_folder)
        _select_unit(self.project_page.length_units, project.length_units, "meters")
        _select_unit(self.project_page.time_units, project.time_units, "days")
        site = self.site_page
        auto = project.epsg == utm_epsg(project.lat, project.lon)
        site.auto_crs.setChecked(auto)
        site.lat.setValue(project.lat)
        site.lon.setValue(project.lon)
        site.regional.setValue(project.regional_buffer_km)
        site.crs.setCrs(QgsCoordinateReferenceSystem(f"EPSG:{project.epsg}"))
        self.project_page._refresh_rough_status()
        page = self.boundary_page
        page.margin.setValue(project.boundary_margin_km)
        page.applied_mode = project.boundary_mode
        page.boundary_file = project.boundary_file
        page.boundary_name = project.boundary_name
        page.boundary_source = project.boundary_source
        if project.boundary_mode == "file":
            page.file.blockSignals(True)
            page.file.setFilePath(project.boundary_source)
            page.file.blockSignals(False)
        page.set_mode(project.boundary_mode)
        page.show_status()
        self.data_page.folder.setFilePath(project.data_folder)
        self.data_page.set_rows([(f.path, f.role, "") for f in project.data_files])
        self.data_page.scanned_folder = project.data_folder
        src = self.sources_page
        src.coarse_res.setValue(project.options.coarse_resolution_m)
        src.fine_res.setValue(project.options.fine_resolution_m)
        src.min_thick.setValue(project.options.min_thickness_m)
        src.lakes.setChecked(project.options.lake_bathymetry)
        src.lake_area.setValue(project.options.lake_min_area_ha)
        src.climate.setChecked(project.options.climate_retrieval)
        if src.embedded:
            for widget in (
                src.dem_30,
                src.dem_1,
                src.include_streams,
                src.include_lakes,
                src.include_dams,
                src.include_climate,
            ):
                widget.blockSignals(True)
            if project.options.coarse_resolution_m <= project.options.fine_threshold_m:
                src.dem_1.setChecked(True)
            else:
                src.dem_30.setChecked(True)
            src.include_streams.setChecked(project.options.include_streams)
            src.include_lakes.setChecked(project.options.include_lakes)
            src.include_dams.setChecked(project.options.include_dams)
            src.include_climate.setChecked(project.options.include_climate)
            for widget in (
                src.dem_30,
                src.dem_1,
                src.include_streams,
                src.include_lakes,
                src.include_dams,
                src.include_climate,
            ):
                widget.blockSignals(False)
            src._dem_product_changed()
        src.set_selected(project.providers)
        self.update_rubber_bands()
        if self.boundary_page.has_geometry():
            self.boundary_page._show_boundary_layer(project)

    def _rects(self) -> tuple[QgsRectangle, QgsCoordinateReferenceSystem] | None:
        try:
            project = self.build_project(include_data=False)
            region = project.regional_grid().bounds
        except ValueError:
            return None
        return QgsRectangle(*region), QgsCoordinateReferenceSystem(f"EPSG:{project.epsg}")

    def update_rubber_bands(self) -> None:
        self._draw_boundary_band()
        rects = self._rects()
        if rects is None or (self.site_page.lat.value() == 0.0 and self.site_page.lon.value() == 0.0):
            self.region_band.reset(Qgis.GeometryType.Polygon)
            return
        region, crs = rects
        self.region_band.setToGeometry(QgsGeometry.fromRect(region), crs)

    def _draw_boundary_band(self) -> None:
        """Green overlay of the chosen outline. Drawn even when the regional rectangle cannot be built."""
        page = self.boundary_page
        self.boundary_band.reset(Qgis.GeometryType.Polygon)
        if page.mode() == "square" or not page.has_geometry():
            return
        try:
            wkt = bnd.boundary_wkt(Path(page.boundary_file), 4326)
        except (OSError, RuntimeError, ValueError):
            return
        self.boundary_band.setToGeometry(QgsGeometry.fromWkt(wkt), QgsCoordinateReferenceSystem("EPSG:4326"))

    def zoom_to_region(self) -> None:
        rects = self._rects()
        if rects is None:
            return
        region, crs = rects
        transform = QgsCoordinateTransform(crs, self.canvas.mapSettings().destinationCrs(), QgsProject.instance())
        extent = transform.transformBoundingBox(region)
        extent.scale(1.1)
        self.canvas.setExtent(extent)
        self.canvas.refresh()

    def start_pick(self) -> None:
        if self.pick_tool is None:
            self.pick_tool = QgsMapToolEmitPoint(self.canvas)
            self.pick_tool.canvasClicked.connect(self.picked)
        self.previous_tool = self.canvas.mapTool()
        self.canvas.setMapTool(self.pick_tool)
        self.iface.messageBar().pushInfo("MUT Model Builder", "Click the project location on the map.")

    def begin_extent(self, target: str) -> None:
        self.extent_target = target
        self.start_extent()

    def start_extent(self) -> None:
        if self.extent_tool is None:
            self.extent_tool = QgsMapToolExtent(self.canvas)
            self.extent_tool.extentChanged.connect(self.extent_drawn)
        self.previous_tool = self.canvas.mapTool()
        self.canvas.setMapTool(self.extent_tool)
        self.iface.messageBar().pushInfo("MUT Model Builder", "Click and drag a rectangle on the map.")

    def extent_drawn(self, rect: QgsRectangle) -> None:
        if rect.isEmpty():
            return
        self._restore_tool()
        crs = self.canvas.mapSettings().destinationCrs()
        if self.extent_target == "area":
            self.project_page.use_rough_rectangle(rect, crs)
        else:
            self.boundary_page.use_rectangle(rect, crs)
        self.extent_tool.clearRubberBand()
        self.raise_()
        self.activateWindow()

    def picked(self, point, _button) -> None:
        transform = QgsCoordinateTransform(
            self.canvas.mapSettings().destinationCrs(), QgsCoordinateReferenceSystem("EPSG:4326"), QgsProject.instance()
        )
        geo = transform.transform(point)
        self.site_page.lat.setValue(geo.y())
        self.site_page.lon.setValue(geo.x())
        self._restore_tool()
        self.raise_()
        self.activateWindow()

    def _restore_tool(self) -> None:
        current = self.canvas.mapTool()
        if current is None or current not in (self.pick_tool, self.extent_tool):
            return
        if self.previous_tool is not None and self.previous_tool not in (self.pick_tool, self.extent_tool):
            self.canvas.setMapTool(self.previous_tool)
        else:
            self.canvas.unsetMapTool(current)

    def cleanup(self) -> None:
        self._restore_tool()
        for band in (self.region_band, self.boundary_band):
            band.reset(Qgis.GeometryType.Polygon)
        if self.extent_tool is not None:
            self.extent_tool.clearRubberBand()
        self.boundary_page.cancel_task()
        if getattr(self, "region_page", None) is not None:
            self.region_page.cancel_task()
        if self.run_page.task is not None:
            self.run_page.task.cancel()
