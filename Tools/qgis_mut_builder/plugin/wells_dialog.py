"""'Water wells (CLN)...' dialog: vertical well screens written as CLN segments."""

from __future__ import annotations

from pathlib import Path

from qgis.core import (
    QgsCoordinateReferenceSystem,
    QgsCoordinateTransform,
    QgsMapLayerProxyModel,
    QgsProject,
    QgsSettings,
    QgsVectorLayer,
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
    QPushButton,
    QVBoxLayout,
)

from ..core.cln_export import sample_raster
from ..core.project import Project
from ..core.wells import Well, load_wells, save_wells, wells_points_path
from .focus_dialog import FocusAreaDialog
from .observations_dialog import _point_xy
from .wizard import SETTINGS, _spin

import numpy as np


class WellsDialog(QDialog):
    def __init__(self, iface, embedded: bool = False) -> None:
        super().__init__(None if embedded else iface.mainWindow())
        self.iface = iface
        self.embedded = embedded
        self.setWindowTitle("MUT Model Builder: water wells (CLN)")
        self.resize(700, 620)
        self.project: Project | None = None

        layout = QVBoxLayout(self)
        if embedded:
            intro_text = (
                "Define water wells as vertical <b>CLN</b> segments from the screen top to the screen bottom. "
                "Build MUT intersects each well with the mesh and assigns <tt>cln well</tt> at the pumping rate "
                "(negative removes water). The pumping rate is entered under Boundary Conditions, "
                "Specified Flux, CLN. Rebuild the ground-surface mesh so each well head is a mesh node."
            )
        else:
            intro_text = (
                "Define water wells as vertical <b>CLN</b> segments from the screen top to the screen bottom. "
                "Build MUT intersects each well with the mesh and assigns <tt>cln well</tt> at the pumping rate "
                "(negative removes water). Rebuild <b>Ground surface mesh</b> so each well head is a mesh node."
            )
        intro = QLabel(intro_text)
        intro.setWordWrap(True)
        self.intro = intro
        layout.addWidget(intro)
        if embedded:
            intro.hide()

        form = QFormLayout()
        self.file_form = form
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Project files (*.yaml *.yml)")
        self.yaml.fileChanged.connect(self.load_project)
        form.addRow("Project file", self.yaml)
        self.layer = QgsMapLayerComboBox()
        self.layer.setFilters(QgsMapLayerProxyModel.Filter.PointLayer)
        self.layer.setAllowEmptyLayer(True, "(none — use the file below)")
        self.layer.setLayer(None)
        self.layer.layerChanged.connect(self.fill_fields)
        form.addRow("Well layer", self.layer)
        self.file = QgsFileWidget()
        self.file.setFilter("Vector files (*.shp *.gpkg *.geojson *.json *.csv);;All files (*)")
        self.file.fileChanged.connect(self.fill_fields)
        form.addRow("... or well file", self.file)
        self.name_field = QComboBox()
        form.addRow("Name field", self.name_field)
        self.top_mode = QComboBox()
        self.top_mode.addItem("Ground surface", "ground")
        self.top_mode.addItem("Top elevation attribute", "attribute")
        form.addRow("Screen top", self.top_mode)
        self.top_field = QComboBox()
        form.addRow("Top elevation field", self.top_field)
        self.length = _spin(0.1, 5000, 20, 1, " m", 1)
        self.length.setToolTip("Screen length below the top. Ignored when a bottom elevation field is set.")
        form.addRow("Screen length", self.length)
        self.bottom_field = QComboBox()
        form.addRow("Bottom elevation field", self.bottom_field)
        self.rate = _spin(-1.0e7, 1.0e7, 0, 3, " m3/d", 10)
        self.rate.setToolTip("Used when no rate field is chosen. Negative pumping removes water.")
        form.addRow("Pumping rate", self.rate)
        self.rate_field = QComboBox()
        form.addRow("Rate field", self.rate_field)
        layout.addLayout(form)

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)
        buttons = QHBoxLayout()
        self.save_button = QPushButton("Save water wells")
        self.save_button.clicked.connect(self.save)
        self.folder_button = QPushButton("Open folder")
        self.folder_button.clicked.connect(self.open_folder)
        buttons.addWidget(self.save_button)
        buttons.addWidget(self.folder_button)
        buttons.addStretch()
        layout.addLayout(buttons)
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        if embedded:
            self.log.setMaximumHeight(48)
        layout.addWidget(self.log, 0 if embedded else 1)
        self.top_mode.currentIndexChanged.connect(self.update_fields)
        if embedded:
            self._hide_file_row()

        start = None if embedded else (
            FocusAreaDialog.open_project_yaml() or QgsSettings().value(f"{SETTINGS}/mesh_project", "", type=str)
        )
        if start and Path(start).is_file():
            self.yaml.setFilePath(str(start))

    def _hide_file_row(self) -> None:
        self.yaml.hide()
        label = self.file_form.labelForField(self.yaml)
        if label is not None:
            label.hide()

    def load_project(self, path: str) -> None:
        self.project = None
        if not path or not Path(path).is_file():
            self.summary.setText("Open a project file.")
            return
        try:
            self.project = Project.load(Path(path))
        except (OSError, ValueError, TypeError) as exc:
            self.summary.setText(f"Could not read {path}: {exc}")
            return
        QgsSettings().setValue(f"{SETTINGS}/mesh_project", path)
        wells = load_wells(self.project)
        self.summary.setText(
            f"<b>{self.project.name}</b>: {len(wells)} water well(s) saved."
            if wells
            else f"<b>{self.project.name}</b>: no water wells saved yet."
        )
        self.fill_fields()

    def _source_layer(self) -> QgsVectorLayer | None:
        layer = self.layer.currentLayer()
        if layer is not None:
            return layer
        path = self.file.filePath().strip()
        if not path or not Path(path).is_file():
            return None
        loaded = QgsVectorLayer(path, "water wells", "ogr")
        return loaded if loaded.isValid() else None

    def fill_fields(self, *_args) -> None:
        for combo, blank in (
            (self.name_field, "(feature id)"),
            (self.top_field, "(none)"),
            (self.bottom_field, "(use screen length)"),
            (self.rate_field, "(use the rate above)"),
        ):
            combo.clear()
            combo.addItem(blank, "")
        layer = self._source_layer()
        if layer is None:
            return
        for field in layer.fields():
            for combo in (self.name_field, self.top_field, self.bottom_field, self.rate_field):
                combo.addItem(field.name(), field.name())
        self.update_fields()

    def update_fields(self) -> None:
        self.top_field.setEnabled(self.top_mode.currentData() == "attribute")

    def _float_field(self, feat, field: str) -> float | None:
        if not field:
            return None
        try:
            value = float(feat[field])
        except (TypeError, ValueError):
            return None
        if not np.isfinite(value):
            return None
        return value

    def save(self) -> None:
        if self.project is None:
            QMessageBox.warning(self, "Water wells", "Open a project file first.")
            return
        layer = self._source_layer()
        if layer is None:
            QMessageBox.warning(self, "Water wells", "Choose a well layer or file.")
            return
        dest = QgsCoordinateReferenceSystem(f"EPSG:{self.project.epsg}")
        transform = QgsCoordinateTransform(layer.crs(), dest, QgsProject.instance())
        name_field = self.name_field.currentData() or ""
        pending = []
        for feat in layer.getFeatures():
            xy = _point_xy(feat.geometry(), transform)
            if xy is None:
                continue
            name = str(feat[name_field]) if name_field else str(feat.id())
            pending.append(
                {
                    "name": name,
                    "x": xy[0],
                    "y": xy[1],
                    "top": self._float_field(feat, self.top_field.currentData() or ""),
                    "bottom": self._float_field(feat, self.bottom_field.currentData() or ""),
                    "rate": self._float_field(feat, self.rate_field.currentData() or ""),
                }
            )
        if not pending:
            QMessageBox.warning(self, "Water wells", "The layer has no points.")
            return
        z_ground = None
        if self.top_mode.currentData() == "ground":
            ground = self.project.surfaces_dir / "ground_top.tif"
            if not ground.is_file():
                QMessageBox.warning(self, "Water wells", f"Ground surface not found: {ground}")
                return
            xy = np.asarray([[row["x"], row["y"]] for row in pending], dtype=float)
            z_ground = sample_raster(ground, xy)
        wells: list[Well] = []
        for i, row in enumerate(pending):
            if self.top_mode.currentData() == "attribute":
                if row["top"] is None:
                    continue
                z_top = row["top"]
            else:
                if z_ground is None or not np.isfinite(z_ground[i]):
                    continue
                z_top = float(z_ground[i])
            if row["bottom"] is not None:
                z_bot = row["bottom"]
            else:
                z_bot = z_top - float(self.length.value())
            rate = row["rate"] if row["rate"] is not None else float(self.rate.value())
            wells.append(Well(name=row["name"], x=row["x"], y=row["y"], z_top=z_top, z_bottom=z_bot, rate_m3d=rate))
        if not wells:
            QMessageBox.warning(self, "Water wells", "No wells had a usable screen elevation.")
            return
        try:
            path = save_wells(self.project, wells)
        except (OSError, ValueError) as exc:
            QMessageBox.warning(self, "Water wells", str(exc))
            return
        self.log.appendPlainText(f"Wrote {len(wells)} well(s) to {path}")
        self.log.appendPlainText("Rebuild the ground surface mesh so each well head is a node.")
        self.summary.setText(f"<b>{self.project.name}</b>: {len(wells)} water well(s) saved.")
        layer = QgsVectorLayer(str(wells_points_path(self.project)), "Water wells", "ogr")
        if layer.isValid():
            QgsProject.instance().addMapLayer(layer)

    def open_folder(self) -> None:
        if self.project is None:
            return
        folder = self.project.output_path / "1_data" / "wells"
        folder.mkdir(parents=True, exist_ok=True)
        QDesktopServices.openUrl(QUrl.fromLocalFile(str(folder)))

    def cleanup(self) -> None:
        return None
