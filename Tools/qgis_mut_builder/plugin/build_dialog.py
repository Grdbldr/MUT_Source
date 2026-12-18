"""'Build MUT project...' dialog: write ``3_models/<name>/_build.mut`` and ``_post.mut`` from a built mesh and surfaces."""

from __future__ import annotations

from pathlib import Path

from qgis.core import QgsApplication, QgsSettings
from qgis.gui import QgsFileWidget
from qgis.PyQt.QtCore import QUrl
from qgis.PyQt.QtGui import QDesktopServices
from qgis.PyQt.QtWidgets import (
    QCheckBox,
    QComboBox,
    QDialog,
    QDoubleSpinBox,
    QFormLayout,
    QGroupBox,
    QHBoxLayout,
    QLabel,
    QMessageBox,
    QPlainTextEdit,
    QProgressBar,
    QPushButton,
    QVBoxLayout,
)

from ..core.cln_export import cln_files, has_stream_geometry, stream_preview_candidates
from ..core.flow_control import load_matched_dams
from ..core.mut_build import gauge_uniform_recharge, nchos_paths
from ..core.project import CLIMATE_MODES, Project, adopt_built_meshes, slugify
from ..core.settings_persist import merge_model_settings
from .focus_dialog import FocusAreaDialog
from .settings_ui import remember_name, select_combo_name
from .task import BuildMutTask
from .wizard import SETTINGS


class BuildMutDialog(QDialog):
    def __init__(self, iface, embedded: bool = False) -> None:
        super().__init__(None if embedded else iface.mainWindow())
        self.iface = iface
        self.embedded = embedded
        self.setWindowTitle("MUT Model Builder: build MUT project")
        self.resize(640, 560)
        self.project: Project | None = None
        self.task: BuildMutTask | None = None
        self._applying_model = False

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Creates a starter MODFLOW-USG model folder under <tt>3_models/&lt;name&gt;/</tt> with "
            "<tt>_build.mut</tt>, <tt>_post.mut</tt>, and elevation list files sampled from the regional surfaces onto the mesh nodes. "
            "Streams: <b>CLN</b> only if attached as a 1-D domain; <b>SWF</b> "
            "<tt>choose cells from gb nodes</tt> when streams were mapped onto the mesh or rebuilt with embedded stream edges. "
            "Does not run <tt>mut.exe</tt>."
        )
        intro.setWordWrap(True)
        layout.addWidget(intro)

        form = QFormLayout()
        self.file_form = form
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Project files (*.yaml *.yml)")
        self.yaml.fileChanged.connect(self.load_project)
        form.addRow("Project file", self.yaml)
        self.mesh = QComboBox()
        self.mesh.currentTextChanged.connect(self.mesh_changed)
        form.addRow("Mesh", self.mesh)
        self.model_name = QComboBox()
        self.model_name.setEditable(True)
        self.model_name.setInsertPolicy(QComboBox.InsertPolicy.NoInsert)
        self.model_name.lineEdit().setPlaceholderText("Model name, e.g. Regional")
        self.model_name.currentTextChanged.connect(self.model_name_changed)
        form.addRow("Model name", self.model_name)
        self.include_swf = QCheckBox("Include SWF domain")
        self.include_swf.setChecked(True)
        form.addRow("", self.include_swf)
        self.include_cln = QCheckBox("Include CLN from stream XYZ (when present)")
        self.include_cln.setChecked(True)
        form.addRow("", self.include_cln)
        self.include_nchos = QCheckBox("Include stream node selections (.nchos) under SWF")
        self.include_nchos.setChecked(True)
        form.addRow("", self.include_nchos)
        self.climate = QComboBox()
        self.climate.addItem("Downstream gauge (mean Q / domain area)", "gauge")
        self.climate.addItem("Long-term average P−ET (TR spin-up)", "average")
        self.climate.addItem("Transient monthly (P → SWF RCH, PET → GWF EVT)", "transient")
        self.climate.addItem("Specified recharge rate", "specified")
        self.climate.addItem("None (steady SS, no climate BCs)", "none")
        self.climate.setToolTip(
            "Default: downstream-gauge mean flow divided by the model area, applied as one "
            "recharge rate on every cell. If no gauge is available, choose another condition."
        )
        form.addRow("Climate Condition", self.climate)
        self.recharge_label = QLabel("Recharge")
        self.recharge = QDoubleSpinBox()
        self.recharge.setRange(0.0, 10000.0)
        self.recharge.setDecimals(2)
        self.recharge.setSingleStep(10.0)
        self.recharge.setSuffix(" mm/yr")
        self.recharge.setToolTip(
            "Constant recharge applied to every cell (mm/yr). The model file stores the rate in m/d."
        )
        form.addRow(self.recharge_label, self.recharge)
        self.gauge_note = QLabel("")
        self.gauge_note.setWordWrap(True)
        form.addRow(self.gauge_note)
        self.initial_heads = QComboBox()
        self.initial_heads.addItem("Hydro (drain-anchored WT + lake/stream SWF)", "hydro")
        self.initial_heads.addItem("Surface (legacy: land surface + thin film)", "surface")
        self.initial_heads.addItem("Starting heads from another run", "restart")
        self._select_default_initial_heads()
        self.initial_heads.setToolTip(
            "Surface (default): gwf initial head equals surface elevation and SWF depth 1e-4 m. "
            "Hydro: GWF water table from stream/lake drains and climate-scaled "
            "upland depth-to-water; SWF depths from lake spill, stream channel, or thin film. "
            "Writes GWF_InitialHeads.csv / SWF_InitialHeads.csv. "
            "Starting heads from another run: copy or 3D-krige final heads from the source "
            "folder onto this model's grid (mut.exe must already have written the cell centres) "
            "and load them with initial head from csv file."
        )
        self.initial_heads.currentIndexChanged.connect(self._on_initial_heads_changed)
        form.addRow("Initial heads", self.initial_heads)
        self.restart_source_label = QLabel("Source run")
        self.restart_source = QgsFileWidget()
        self.restart_source.setStorageMode(QgsFileWidget.StorageMode.GetDirectory)
        self.restart_source.setToolTip(
            "Completed model folder. It needs each included domain's grid and "
            "*_FinalHeads.csv. This model's folder must already contain cell centres from mut.exe."
        )
        self.restart_source.fileChanged.connect(self._on_restart_source_changed)
        form.addRow(self.restart_source_label, self.restart_source)
        layout.addLayout(form)

        lake_box = QGroupBox("Lake Levels")
        lake_form = QFormLayout(lake_box)
        self.lake_form = lake_form
        self.lake_level_obs = QCheckBox("Observation Points")
        self.lake_level_obs.setChecked(True)
        self.lake_level_obs.setToolTip(
            "SWF observation points at the deepest bathymetry cell of up to 50 named corrected "
            "lakes inside the model outer boundary, largest by area first "
            "(unnamed lakes and lakes outside the boundary are skipped). Writes "
            "SWF_LakeLevelObservationPoints.instructions."
        )
        lake_form.addRow("", self.lake_level_obs)
        layout.addWidget(lake_box)

        fcs_box = QGroupBox("Flow control structures")
        fcs_form = QFormLayout(fcs_box)
        self.fcs_form = fcs_form
        self.flow_control = QCheckBox("Apply to recognized dams")
        self.flow_control.setChecked(False)
        self.flow_control.setToolTip(
            "SWF drain-return (MUT swf drain return / MODFLOW-USG DRT) at inventory or manual dams: "
            "upstream is the digitized spill point when set, else the deepest lake cell; "
            "downstream is the digitized return point when set, else the first ranked-stream vertex "
            "outside the lake. Crest is the control stage (manual entry, Find dams inventory, "
            "published target, or DEM lake level). The invert is comment-only. Writes "
            "SWF_FlowControlStructures.instructions. Requires SWF; auto spill/return need ranked streams."
        )
        fcs_form.addRow("", self.flow_control)
        layout.addWidget(fcs_box)
        self.include_swf.toggled.connect(self._sync_lake_obs)
        self.include_swf.toggled.connect(self._sync_flow_control)

        self.summary = QLabel("Open a project file.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)

        row = QHBoxLayout()
        self.build_button = QPushButton("Build MUT project")
        self.build_button.clicked.connect(self.build)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self.cancel)
        self.folder_button = QPushButton("Open model folder")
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
        if not embedded:
            self.finished.connect(self._on_finished)

        start = None if embedded else (
            FocusAreaDialog.open_project_yaml() or QgsSettings().value(f"{SETTINGS}/build_project", "", type=str)
        )
        if start and Path(start).is_file():
            self.yaml.setFilePath(str(start))
        self.climate.currentIndexChanged.connect(self._on_climate_changed)
        self.recharge.valueChanged[float].connect(self._on_climate_changed)
        self._sync_climate_fields()
        self._sync_restart_source()
        self.update_buttons()

    def _on_finished(self, _result: int = 0) -> None:
        self.persist_settings()
        self.cleanup()

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)

    def model_name_text(self) -> str:
        return self.model_name.currentText().strip()

    def load_project(self, path: str) -> None:
        self.project = None
        self.mesh.blockSignals(True)
        self.mesh.clear()
        self.mesh.blockSignals(False)
        self.model_name.blockSignals(True)
        self.model_name.clear()
        self.model_name.blockSignals(False)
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
        QgsSettings().setValue(f"{SETTINGS}/build_project", path)
        self.project = project
        built = [m for m in project.meshes if m.status == "built" and (project.mesh_dir(m) / f"{m.slug}.grd").exists()]
        mesh_names = [m.name for m in built]
        self.mesh.blockSignals(True)
        self.mesh.addItems(mesh_names)
        self.mesh.blockSignals(False)

        model_names = [m.name for m in project.models]
        self.model_name.blockSignals(True)
        self.model_name.addItems(model_names)
        self.model_name.blockSignals(False)

        chosen_model = select_combo_name(self.model_name, model_names, "build_last_model")
        if not chosen_model:
            # Prefer last mesh, else first built mesh; seed model name from project.
            chosen_mesh = select_combo_name(self.mesh, mesh_names, "build_last_mesh")
            if not chosen_mesh and mesh_names:
                self.mesh.blockSignals(True)
                self.mesh.setCurrentIndex(0)
                self.mesh.blockSignals(False)
                chosen_mesh = mesh_names[0]
            default_name = project.name_model(project.name).name if project.get_model(project.name) else project.name
            self.model_name.blockSignals(True)
            self.model_name.setEditText(default_name)
            self.model_name.blockSignals(False)
            self.refresh_summary_and_defaults(use_saved_model=False)
        else:
            self.apply_saved_model(chosen_model)
        self.update_buttons()

    def current_mesh(self):
        if self.project is None or not self.mesh.currentText():
            return None
        return self.project.get_mesh(self.mesh.currentText())

    def sync_built_meshes(self) -> None:
        """See a mesh that was built after this dialog loaded ``project.yaml``.

        The gauge recharge row is disabled while ``current_mesh()`` is empty, because
        the rate needs the mesh area. A built mesh can be missing from the yaml the
        dialog loaded (a later page saved an older Project). ``mesh.json`` is enough
        to put that mesh back on the combo.
        """
        if self.project is None:
            return
        before = {spec.slug for spec in self.project.meshes}
        adopt_built_meshes(self.project)
        combo_changed = False
        self.mesh.blockSignals(True)
        try:
            for spec in self.project.meshes:
                if spec.status != "built":
                    continue
                if not (self.project.mesh_dir(spec) / f"{spec.slug}.grd").is_file():
                    continue
                if self.mesh.findText(spec.name) < 0:
                    self.mesh.addItem(spec.name)
                    combo_changed = True
            if not self.mesh.currentText() and self.mesh.count():
                self.mesh.setCurrentIndex(0)
                combo_changed = True
        finally:
            self.mesh.blockSignals(False)
        added = any(spec.slug not in before for spec in self.project.meshes)
        if added or combo_changed:
            name = self.model_name_text()
            saved = self.project.get_model(name) if name else None
            self.refresh_summary_and_defaults(use_saved_model=saved is not None)
            return
        # Mesh was already on the combo, but the gauge row was turned off before the
        # mesh area could be read. Enable it without replacing a climate the user picked.
        if self.current_mesh() is None or self._gauge_item_is_enabled():
            return
        self._update_capability_flags(apply_heuristics=False)
        if self._gauge_item_is_enabled() and self.climate.currentIndex() < 0:
            idx = self.climate.findData("gauge")
            if idx >= 0:
                self.climate.setCurrentIndex(idx)

    def _gauge_item_is_enabled(self) -> bool:
        idx = self.climate.findData("gauge")
        if idx < 0:
            return False
        item = self.climate.model().item(idx)
        return item is None or item.isEnabled()

    def model_name_changed(self, name: str) -> None:
        if self._applying_model:
            return
        name = name.strip()
        if name:
            remember_name("build_last_model", name)
        if self.project is None:
            self.update_buttons()
            return
        saved = self.project.get_model(name) if name else None
        if saved is not None:
            self.apply_saved_model(name)
        else:
            self.refresh_summary_and_defaults(use_saved_model=False)
        self.update_buttons()

    def mesh_changed(self, _name: str = "") -> None:
        if self._applying_model:
            return
        mesh_name = self.mesh.currentText().strip()
        if mesh_name:
            remember_name("build_last_mesh", mesh_name)
        # Selecting a mesh alone: restore saved model if the current model name matches one for this mesh,
        # otherwise apply filesystem heuristics for a new model.
        name = self.model_name_text()
        saved = self.project.get_model(name) if self.project and name else None
        if saved is not None and (not mesh_name or saved.mesh == mesh_name or self.project.get_mesh(saved.mesh) is None):
            self.apply_saved_model(name)
        else:
            self.refresh_summary_and_defaults(use_saved_model=False)
        self.update_buttons()

    def apply_saved_model(self, name: str) -> None:
        """Fill widgets from a saved ModelSpec; keep unavailable options disabled without flipping saved False."""
        if self.project is None:
            return
        model = self.project.get_model(name)
        if model is None:
            return
        self._applying_model = True
        try:
            remember_name("build_last_model", model.name)
            # Mesh combo
            idx = self.mesh.findText(model.mesh)
            if idx >= 0:
                self.mesh.setCurrentIndex(idx)
                remember_name("build_last_mesh", model.mesh)
            # Model name combo / edit
            if self.model_name.findText(model.name) < 0:
                self.model_name.addItem(model.name)
            self.model_name.setEditText(model.name)

            self.include_swf.setChecked(model.include_swf)
            idx = self.initial_heads.findData(model.initial_heads)
            if idx >= 0:
                self.initial_heads.setCurrentIndex(idx)
            self._restore_restart_source(model.restart_source)

            self._update_capability_flags()
            self._restore_climate(model)
            # Restore saved flags after enabling/disabling (disabled widgets force False).
            if self.include_cln.isEnabled():
                self.include_cln.setChecked(model.include_cln)
            else:
                self.include_cln.setChecked(False)
            if self.include_nchos.isEnabled():
                self.include_nchos.setChecked(model.include_stream_nchos)
            else:
                self.include_nchos.setChecked(False)
            if self.lake_level_obs.isEnabled():
                self.lake_level_obs.setChecked(model.lake_level_obs)
            else:
                self.lake_level_obs.setChecked(False)
            if self.flow_control.isEnabled():
                self.flow_control.setChecked(model.flow_control_structures)
            else:
                self.flow_control.setChecked(False)
            self._write_summary()
        finally:
            self._applying_model = False

    def _select_default_initial_heads(self) -> None:
        """New models start on legacy land surface + thin film until the user picks another mode."""
        idx = self.initial_heads.findData("surface")
        if idx >= 0:
            self.initial_heads.setCurrentIndex(idx)

    def refresh_summary_and_defaults(self, *, use_saved_model: bool) -> None:
        """Update summary and, for new models, apply filesystem heuristics for checkboxes."""
        if use_saved_model:
            name = self.model_name_text()
            if name and self.project and self.project.get_model(name):
                self.apply_saved_model(name)
                return
        self._select_default_initial_heads()
        self._update_capability_flags(apply_heuristics=True)
        self._write_summary()

    def _have_lakes(self) -> bool:
        if self.project is None:
            return False
        return (self.project.surfaces_dir / "lakes.geojson").exists() and (
            self.project.surfaces_dir / "lake_depth.tif"
        ).exists()

    def _have_dams(self) -> bool:
        if self.project is None:
            return False
        from ..core.manual_dams import manual_dams_for_flow_control

        try:
            if manual_dams_for_flow_control(self.project):
                return True
        except (OSError, ValueError, TypeError, KeyError):
            pass
        sources = self.project.surfaces_dir / "sources.json"
        try:
            return bool(load_matched_dams(sources))
        except (OSError, ValueError, TypeError, KeyError):
            return False

    def _update_capability_flags(self, *, apply_heuristics: bool = False) -> None:
        """Enable/disable options from mesh/files; optionally set heuristic defaults for a new model."""
        spec = self.current_mesh()
        if self.project is None or spec is None:
            self._set_gauge_item_enabled(False)
            if self.climate.currentData() == "gauge":
                self.climate.setCurrentIndex(-1)
                self._sync_climate_fields()
            return
        nchos = nchos_paths(self.project, spec)
        cln = cln_files(self.project, spec)
        can_export_cln = has_stream_geometry(self.project, spec)
        swf_streams = spec.stream_mode in ("embedded", "mapped")

        self.include_cln.setEnabled(bool(cln) or spec.stream_mode == "cln" or (can_export_cln and not swf_streams))
        self.include_nchos.setEnabled(bool(nchos))
        have_lakes = self._have_lakes()
        self.lake_level_obs.setEnabled(self.include_swf.isChecked() and have_lakes)
        self.flow_control.setEnabled(self.include_swf.isChecked() and self._have_dams())
        gauge = self._gauge_info()
        self._set_gauge_item_enabled(gauge is not None)

        if not apply_heuristics:
            if not self.include_cln.isEnabled():
                self.include_cln.setChecked(False)
            if not self.include_nchos.isEnabled():
                self.include_nchos.setChecked(False)
            if not self.lake_level_obs.isEnabled():
                self.lake_level_obs.setChecked(False)
            if not self.flow_control.isEnabled():
                self.flow_control.setChecked(False)
            return

        if not self.include_cln.isEnabled():
            self.include_cln.setChecked(False)
        elif swf_streams:
            self.include_cln.setChecked(False)
        elif cln or spec.stream_mode == "cln" or can_export_cln:
            self.include_cln.setChecked(True)
        if not self.include_nchos.isEnabled():
            self.include_nchos.setChecked(False)
        elif nchos:
            self.include_nchos.setChecked(True)
        if self.lake_level_obs.isEnabled():
            self.lake_level_obs.setChecked(True)
        else:
            self.lake_level_obs.setChecked(False)
        if not self.flow_control.isEnabled():
            self.flow_control.setChecked(False)
        if gauge is not None:
            idx = self.climate.findData("gauge")
            if idx >= 0:
                self.climate.setCurrentIndex(idx)
        else:
            self.climate.setCurrentIndex(-1)
        self._sync_climate_fields()

    def _gauge_info(self) -> dict | None:
        spec = self.current_mesh()
        if self.project is None or spec is None:
            return None
        try:
            return gauge_uniform_recharge(self.project, spec)
        except (OSError, ValueError, TypeError, KeyError):
            return None

    def _set_gauge_item_enabled(self, enabled: bool) -> None:
        idx = self.climate.findData("gauge")
        if idx < 0:
            return
        item = self.climate.model().item(idx)
        if item is not None:
            item.setEnabled(enabled)

    def _restore_climate(self, model) -> None:
        self.recharge.setValue(float(model.recharge_mm_per_yr))
        idx = self.climate.findData(model.climate)
        item = self.climate.model().item(idx) if idx >= 0 else None
        if item is not None and item.isEnabled():
            self.climate.setCurrentIndex(idx)
        elif model.climate == "gauge":
            self.climate.setCurrentIndex(-1)
        self._sync_climate_fields()

    def _on_climate_changed(self, *_args) -> None:
        self._sync_climate_fields()
        if not self._applying_model:
            self._write_summary()

    def _sync_climate_fields(self, *_args) -> None:
        mode = self.climate.currentData()
        show_rate = mode == "specified"
        self.recharge_label.setVisible(show_rate)
        self.recharge.setVisible(show_rate)
        show_gauge = mode == "gauge"
        self.gauge_note.setVisible(show_gauge)
        if show_gauge:
            info = self._gauge_info()
            if info is None:
                self.gauge_note.setText("No downstream gauge with a positive mean discharge.")
            else:
                g = info["gauge"]
                agency = str(g.get("agency") or "").upper()
                sid = str(g.get("station_id") or "")
                name = str(g.get("station_name") or "")
                label = f"{agency} {sid}".strip()
                if name:
                    label += f" ({name})"
                self.gauge_note.setText(
                    f"{label}: mean Q = {info['q_m3s']:.3f} m³/s, "
                    f"area = {info['area_m2'] / 1.0e6:.3f} km², "
                    f"recharge = {info['rate_mm_per_yr']:.1f} mm/yr "
                    f"({info['rate_m_per_d']:.6g} m/d)"
                )
        else:
            self.gauge_note.clear()
        if not self._applying_model:
            self.update_buttons()

    def _write_summary(self) -> None:
        spec = self.current_mesh()
        if self.project is None or spec is None:
            self.summary.setText("Choose a built mesh." if self.project else "Open a project file.")
            return
        ground = self.project.surfaces_dir / "ground_top.tif"
        bedrock = self.project.surfaces_dir / "bedrock_bottom.tif"
        nchos = nchos_paths(self.project, spec)
        cln = cln_files(self.project, spec)
        can_export_cln = has_stream_geometry(self.project, spec)
        previews = stream_preview_candidates(self.project, spec)
        ground_label = "yes" if ground.exists() else "<b>missing</b>"
        bedrock_label = "yes" if bedrock.exists() else "no (offset base)"
        bits = [
            f"<b>{self.project.name}</b> / mesh <b>{spec.name}</b> (stream_mode={spec.stream_mode})",
            f"Ground: {ground_label}; bedrock: {bedrock_label}",
        ]
        swf_streams = spec.stream_mode in ("embedded", "mapped")
        if spec.stream_mode == "mapped":
            bits.append("Streams mapped onto mesh for <b>SWF</b> (.nchos; no remesh, no CLN by default)")
        elif spec.stream_mode == "embedded":
            bits.append("Streams embedded in mesh for <b>SWF</b> (.nchos; no CLN by default)")
        elif spec.stream_mode == "cln":
            bits.append("Streams attached as <b>CLN</b> (1-D domain)")
        if cln:
            bits.append(f"CLN XYZ: {len(cln)} file(s)")
        elif can_export_cln and not swf_streams:
            src = previews[0].name if previews else "mesh streams layer"
            bits.append(
                f"Ranked streams available ({src}) but not yet attached as CLN to this mesh. "
                "Check <b>Include CLN</b> to export Streams_CLN.xyzList during this build."
            )
        if nchos:
            bits.append(f"Stream .nchos: {len(nchos)} file(s)")
        if not cln and not nchos and not can_export_cln and spec.stream_mode == "none":
            bits.append(
                "No stream attachments on this mesh. On <b>Connected Linear Network (CLN) Domain</b>, "
                "find streams, then map onto mesh for SWF, rebuild with embedded stream edges, or attach as CLN."
            )
        models = ", ".join(f"{m.name} ({m.status})" for m in self.project.models) or "none yet"
        bits.append(f"Models: {models}")
        climate = self.project.output_path / "1_data" / "climate" / "climate.json"
        flows = self.project.output_path / "1_data" / "flows" / "flows.json"
        climate_label = "yes" if climate.exists() else "<b>missing</b> (run regional model)"
        flows_label = "yes" if flows.exists() else "none"
        bits.append(f"Climate data: {climate_label}; outlet flows: {flows_label}")
        mode = self.climate.currentData()
        if self._gauge_info() is None and mode in (None, "gauge"):
            bits.append(
                "<b>Climate condition:</b> no downstream gauge is available. "
                "Choose long-term average P−ET, transient monthly, a specified recharge rate, or none."
            )
        if self._have_lakes():
            bits.append("Lake bathymetry: yes (observation points available)")
        else:
            bits.append("Lake bathymetry: <b>missing</b> (no lakes.geojson / lake_depth.tif)")
        if self.initial_heads.currentData() == "restart":
            source = self._restart_dir()
            if source is None:
                bits.append("<b>Initial heads:</b> choose the completed run folder.")
            else:
                bits.append(
                    f"Initial heads from <b>{source.name}</b>. "
                    "This model folder must already contain grid files from mut.exe."
                )
        self.summary.setText("<br>".join(bits))

    def _sync_lake_obs(self, _checked: bool = False) -> None:
        if self._applying_model:
            return
        enabled = self.include_swf.isChecked() and self._have_lakes()
        was_enabled = self.lake_level_obs.isEnabled()
        self.lake_level_obs.setEnabled(enabled)
        if not enabled:
            self.lake_level_obs.setChecked(False)
        elif not was_enabled:
            # Newly enabled for a new model: default on. Saved models use apply_saved_model.
            name = self.model_name_text()
            saved = self.project.get_model(name) if self.project and name else None
            if saved is None:
                self.lake_level_obs.setChecked(True)
            else:
                self.lake_level_obs.setChecked(saved.lake_level_obs)

    def _sync_flow_control(self, _checked: bool = False) -> None:
        if self._applying_model:
            return
        enabled = self.include_swf.isChecked() and self._have_dams()
        self.flow_control.setEnabled(enabled)
        if not enabled:
            self.flow_control.setChecked(False)

    def _restart_dir(self) -> Path | None:
        text = self.restart_source.filePath().strip()
        if not text:
            return None
        path = Path(text)
        return path if path.is_dir() else None

    def _restore_restart_source(self, saved: str) -> None:
        path = Path(saved) if saved else None
        if path is not None and path.is_dir():
            self.restart_source.setFilePath(str(path))
        else:
            remembered = QgsSettings().value(f"{SETTINGS}/restart_source", "", type=str)
            if remembered and Path(remembered).is_dir():
                self.restart_source.setFilePath(remembered)
            else:
                self.restart_source.setFilePath("")
        self._sync_restart_source()

    def _sync_restart_source(self) -> None:
        show = self.initial_heads.currentData() == "restart"
        self.restart_source_label.setVisible(show)
        self.restart_source.setVisible(show)

    def _on_initial_heads_changed(self, *_args) -> None:
        self._sync_restart_source()
        if not self._applying_model:
            self._write_summary()
        self.update_buttons()

    def _on_restart_source_changed(self, _path: str = "") -> None:
        if self.initial_heads.currentData() == "restart" and not self._applying_model:
            self._write_summary()
        self.update_buttons()

    def _remember_restart_source(self) -> None:
        source = self._restart_dir()
        if source is not None:
            QgsSettings().setValue(f"{SETTINGS}/restart_source", str(source))

    def persist_settings(self) -> None:
        """Write current Build MUT controls into project.yaml for the typed model name."""
        if self.project is None:
            return
        name = self.model_name_text()
        spec = self.current_mesh()
        if not name or spec is None:
            return
        existing = self.project.get_model(name)
        climate = self.climate.currentData()
        if climate not in CLIMATE_MODES:
            if existing is None:
                return
            climate = existing.climate
        try:
            model = merge_model_settings(
                existing,
                name=name,
                mesh=spec.name,
                include_swf=self.include_swf.isChecked(),
                include_cln=self.include_cln.isChecked(),
                include_stream_nchos=self.include_nchos.isChecked(),
                climate=climate,
                recharge_mm_per_yr=float(self.recharge.value()),
                lake_level_obs=self.lake_level_obs.isChecked(),
                flow_control_structures=self.flow_control.isChecked(),
                initial_heads=self.initial_heads.currentData() or "surface",
                restart_source=self.restart_source.filePath().strip(),
                status=existing.status if existing else "defined",
            )
            self.project.set_model(model)
            self.project.save()
            remember_name("build_last_model", model.name)
            remember_name("build_last_mesh", spec.name)
            self._remember_restart_source()
        except (OSError, ValueError, TypeError):
            pass

    def update_buttons(self) -> None:
        busy = self.task is not None
        climate = self.climate.currentData()
        if climate == "specified":
            climate_ok = self.recharge.value() > 0.0
        elif climate == "gauge":
            climate_ok = self._gauge_info() is not None
        else:
            climate_ok = climate in ("average", "transient", "none")
        restart_ok = self.initial_heads.currentData() != "restart" or self._restart_dir() is not None
        ready = (
            self.project is not None
            and self.current_mesh() is not None
            and bool(self.model_name_text())
            and (self.project.surfaces_dir / "ground_top.tif").exists()
            and climate_ok
            and restart_ok
        )
        self.build_button.setEnabled(ready and not busy)
        proxy = getattr(self, "write_proxy", None)
        if proxy is not None:
            proxy.setEnabled(self.build_button.isEnabled())
        self.cancel_button.setEnabled(busy)
        model = self.project.get_model(self.model_name_text()) if self.project and self.model_name_text() else None
        self.folder_button.setEnabled(model is not None and self.project.model_dir(model).exists())

    def build(self) -> None:
        if self.project is None or self.task is not None:
            return
        name = self.model_name_text()
        spec = self.current_mesh()
        climate = self.climate.currentData()
        if spec is None or not name or climate not in CLIMATE_MODES:
            return
        if climate == "specified" and self.recharge.value() <= 0.0:
            return
        if climate == "gauge" and self._gauge_info() is None:
            return
        if self.initial_heads.currentData() == "restart" and self._restart_dir() is None:
            return
        existing = self.project.get_model(name)
        if existing is not None and existing.status == "built":
            answer = QMessageBox.question(self, "Build MUT project", f"'{existing.name}' already exists. Replace it?")
            if answer != QMessageBox.StandardButton.Yes:
                return
        model = merge_model_settings(
            existing,
            name=name,
            mesh=spec.name,
            include_swf=self.include_swf.isChecked(),
            include_cln=self.include_cln.isChecked(),
            include_stream_nchos=self.include_nchos.isChecked(),
            climate=climate,
            recharge_mm_per_yr=float(self.recharge.value()),
            lake_level_obs=self.lake_level_obs.isChecked(),
            flow_control_structures=self.flow_control.isChecked(),
            initial_heads=self.initial_heads.currentData() or "surface",
            restart_source=self.restart_source.filePath().strip(),
            status=existing.status if existing else "defined",
        )
        remember_name("build_last_model", name)
        remember_name("build_last_mesh", spec.name)
        self._remember_restart_source()
        self.task = BuildMutTask(self.project, spec, model)
        self.task.message.connect(self.append)
        self.task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.task.completed.connect(self.on_built)
        self.progress.setValue(0)
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.task)

    def _message_parent(self):
        proxy = getattr(self, "write_proxy", None)
        if proxy is not None:
            window = proxy.window()
            if window is not None:
                return window
        return self

    def _report_write_error(self, text: str) -> None:
        self.append(text)
        detail = text.strip()
        if "Traceback (most recent call last):" in detail:
            detail = next((line.strip() for line in reversed(detail.splitlines()) if line.strip()), detail)
        QMessageBox.warning(self._message_parent(), "Write MUT project", detail)

    def on_built(self, ok: bool) -> None:
        task, self.task = self.task, None
        try:
            if task is None:
                return
            if not ok or task.result is None:
                self._report_write_error(task.error or "Write MUT project failed.")
                return
            self.project = task.project
            mut = task.result.outputs.get("mut")
            if mut is not None:
                self.append(f"Wrote {mut}")
                self.append(mut.read_text(encoding="utf-8")[:2000])
            post = task.result.outputs.get("post")
            if post is not None:
                self.append(f"Wrote {post}")
            missing = [
                name
                for name, path in (("_build.mut", mut), ("_post.mut", post))
                if path is None or not Path(path).is_file()
            ]
            if missing:
                self._report_write_error(
                    "Write MUT project did not produce " + " and ".join(missing) + "."
                )
                return
            name = self.model_name_text()
            if name and self.model_name.findText(name) < 0:
                self.model_name.blockSignals(True)
                self.model_name.addItem(name)
                self.model_name.blockSignals(False)
            if name and self.project.get_model(name):
                self.apply_saved_model(name)
            else:
                self._write_summary()
        except Exception as exc:  # noqa: BLE001 (shown in the log and a message box)
            self._report_write_error(
                "Write MUT project hit an error after the model files were saved.\n" + str(exc)
            )
        finally:
            self.update_buttons()

    def cancel(self) -> None:
        if self.task is not None:
            self.task.cancel()

    def open_folder(self) -> None:
        name = self.model_name_text()
        model = self.project.get_model(name) if self.project and name else None
        if model is None and self.project and name:
            folder = self.project.model_root / slugify(name, "model")
        elif model is not None:
            folder = self.project.model_dir(model)
        else:
            return
        if folder.exists():
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(folder)))

    def cleanup(self) -> None:
        self.cancel()
