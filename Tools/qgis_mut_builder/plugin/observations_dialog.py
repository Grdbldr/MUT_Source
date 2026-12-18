"""'Observation points...' dialog: named XYZ points for GWF, SWF and optional CLN."""

from __future__ import annotations

from pathlib import Path

from qgis.core import (
    QgsCoordinateReferenceSystem,
    QgsCoordinateTransform,
    QgsMapLayerProxyModel,
    QgsProject,
    QgsSettings,
    QgsVectorLayer,
    QgsWkbTypes,
)
from qgis.gui import QgsFileWidget, QgsMapLayerComboBox
from qgis.PyQt.QtCore import QUrl
from qgis.PyQt.QtGui import QDesktopServices
from qgis.PyQt.QtWidgets import (
    QCheckBox,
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
from ..core.observations import load_observations, observation_points_path, save_observations
from ..core.project import Project
from .focus_dialog import FocusAreaDialog
from .wizard import SETTINGS

import numpy as np


def _point_xy(geom, transform: QgsCoordinateTransform) -> tuple[float, float] | None:
    if geom is None or geom.isEmpty():
        return None
    kind = QgsWkbTypes.geometryType(geom.wkbType())
    point = geom.asPoint() if kind == QgsWkbTypes.PointGeometry else geom.centroid().asPoint()
    point = transform.transform(point)
    return float(point.x()), float(point.y())


class ObservationsDialog(QDialog):
    def __init__(self, iface, embedded: bool = False) -> None:
        super().__init__(None if embedded else iface.mainWindow())
        self.iface = iface
        self.embedded = embedded
        self.setWindowTitle("MUT Model Builder: observation points")
        self.resize(680, 560)
        self.project: Project | None = None

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Define named observation points. Build MUT writes "
            "<tt>observation points from csv file</tt> for each domain you check. "
            "Rebuild <b>Ground surface mesh</b> afterwards so each point is a mesh node; "
            "otherwise MUT assigns the nearest cell."
        )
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
        form.addRow("Point layer", self.layer)
        self.file = QgsFileWidget()
        self.file.setFilter("Vector files (*.shp *.gpkg *.geojson *.json *.csv);;All files (*)")
        self.file.fileChanged.connect(self.fill_fields)
        form.addRow("... or point file", self.file)
        self.name_field = QComboBox()
        form.addRow("Name field", self.name_field)
        self.z_mode = QComboBox()
        self.z_mode.addItem("Ground surface", "ground")
        self.z_mode.addItem("Elevation attribute", "attribute")
        self.z_mode.addItem("Ground minus a depth attribute", "depth")
        self.z_mode.currentIndexChanged.connect(self.update_z_fields)
        form.addRow("Elevation", self.z_mode)
        self.z_field = QComboBox()
        form.addRow("Elevation or depth field", self.z_field)
        self.gwf = QCheckBox("GWF")
        self.swf = QCheckBox("SWF")
        self.cln = QCheckBox("CLN")
        self.gwf.setChecked(True)
        self.swf.setChecked(True)
        row = QHBoxLayout()
        for box in (self.gwf, self.swf, self.cln):
            row.addWidget(box)
        row.addStretch()
        form.addRow("Domains", row)
        layout.addLayout(form)

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)
        buttons = QHBoxLayout()
        self.save_button = QPushButton("Save observation points")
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
        saved = load_observations(self.project)
        if saved is None:
            self.summary.setText(f"<b>{self.project.name}</b>: no observation points saved yet.")
        else:
            self.gwf.setChecked("gwf" in saved.domains)
            self.swf.setChecked("swf" in saved.domains)
            self.cln.setChecked("cln" in saved.domains)
            self.summary.setText(f"<b>{self.project.name}</b>: {saved.csv}")
        self.fill_fields()

    def _source_layer(self) -> QgsVectorLayer | None:
        layer = self.layer.currentLayer()
        if layer is not None:
            return layer
        path = self.file.filePath().strip()
        if not path or not Path(path).is_file():
            return None
        loaded = QgsVectorLayer(path, "observation points", "ogr")
        return loaded if loaded.isValid() else None

    def fill_fields(self, *_args) -> None:
        self.name_field.clear()
        self.z_field.clear()
        self.name_field.addItem("(feature id)", "")
        self.z_field.addItem("(none)", "")
        layer = self._source_layer()
        if layer is None:
            return
        for field in layer.fields():
            self.name_field.addItem(field.name(), field.name())
            self.z_field.addItem(field.name(), field.name())
        self.update_z_fields()

    def update_z_fields(self) -> None:
        self.z_field.setEnabled(self.z_mode.currentData() != "ground")

    def _domains(self) -> list[str]:
        domains = []
        if self.gwf.isChecked():
            domains.append("gwf")
        if self.swf.isChecked():
            domains.append("swf")
        if self.cln.isChecked():
            domains.append("cln")
        return domains

    def save(self) -> None:
        if self.project is None:
            QMessageBox.warning(self, "Observation points", "Open a project file first.")
            return
        layer = self._source_layer()
        if layer is None:
            QMessageBox.warning(self, "Observation points", "Choose a point layer or file.")
            return
        domains = self._domains()
        if not domains:
            QMessageBox.warning(self, "Observation points", "Choose at least one domain.")
            return
        dest = QgsCoordinateReferenceSystem(f"EPSG:{self.project.epsg}")
        transform = QgsCoordinateTransform(layer.crs(), dest, QgsProject.instance())
        name_field = self.name_field.currentData() or ""
        z_field = self.z_field.currentData() or ""
        mode = self.z_mode.currentData()
        pending = []
        for feat in layer.getFeatures():
            xy = _point_xy(feat.geometry(), transform)
            if xy is None:
                continue
            name = str(feat[name_field]) if name_field else str(feat.id())
            z_attr = None
            if z_field:
                try:
                    z_attr = float(feat[z_field])
                except (TypeError, ValueError):
                    z_attr = None
            pending.append({"name": name, "x": xy[0], "y": xy[1], "z_attr": z_attr})
        if not pending:
            QMessageBox.warning(self, "Observation points", "The layer has no points.")
            return
        xy = np.asarray([[row["x"], row["y"]] for row in pending], dtype=float)
        ground = self.project.surfaces_dir / "ground_top.tif"
        z_ground = None
        if mode != "attribute":
            if not ground.is_file():
                QMessageBox.warning(self, "Observation points", f"Ground surface not found: {ground}")
                return
            z_ground = sample_raster(ground, xy)
        rows = []
        for i, row in enumerate(pending):
            if mode == "attribute":
                if row["z_attr"] is None:
                    continue
                z = row["z_attr"]
            elif mode == "depth":
                if z_ground is None or not np.isfinite(z_ground[i]) or row["z_attr"] is None:
                    continue
                z = float(z_ground[i]) - float(row["z_attr"])
            else:
                if z_ground is None or not np.isfinite(z_ground[i]):
                    continue
                z = float(z_ground[i])
            rows.append({"name": row["name"], "x": row["x"], "y": row["y"], "z": z})
        if not rows:
            QMessageBox.warning(self, "Observation points", "No points had a usable elevation.")
            return
        try:
            saved = save_observations(self.project, rows, domains)
        except (OSError, ValueError) as exc:
            QMessageBox.warning(self, "Observation points", str(exc))
            return
        self.log.appendPlainText(f"Wrote {len(rows)} point(s) to {saved.csv}")
        self.log.appendPlainText("Rebuild the ground surface mesh so these points are nodes.")
        self.summary.setText(f"<b>{self.project.name}</b>: {saved.csv}")
        layer = QgsVectorLayer(str(observation_points_path(self.project)), "Observation points", "ogr")
        if layer.isValid():
            QgsProject.instance().addMapLayer(layer)

    def open_folder(self) -> None:
        if self.project is None:
            return
        folder = self.project.output_path / "1_data" / "observations"
        folder.mkdir(parents=True, exist_ok=True)
        QDesktopServices.openUrl(QUrl.fromLocalFile(str(folder)))

    def cleanup(self) -> None:
        return None
