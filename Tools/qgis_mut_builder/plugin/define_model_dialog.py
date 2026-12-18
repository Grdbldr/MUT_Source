"""Conceptual Model and Numerical model sessions. Each window shows one step."""

from __future__ import annotations

from pathlib import Path

from qgis.core import QgsProject
from qgis.PyQt.QtCore import QEvent, QObject, Qt
from qgis.PyQt.QtWidgets import (
    QAbstractSpinBox,
    QApplication,
    QComboBox,
    QDialog,
    QFormLayout,
    QHBoxLayout,
    QLabel,
    QMessageBox,
    QPushButton,
    QSizePolicy,
    QStackedWidget,
    QVBoxLayout,
    QWidget,
)

from ..core.climate import AVERAGE_OC_TIMES, AVERAGE_SPINUP_DAYS
from ..core.mut_build import (
    BEDROCK_EXTENSION_M,
    BEDROCK_SUBLAYERS,
    CLN_CHANNEL_WIDTH_M,
    DEFAULT_CLN_MATERIAL,
    DEFAULT_GWF_BEDROCK_MATERIAL,
    DEFAULT_GWF_MATERIAL,
    DEFAULT_SMS_SET,
    DEFAULT_SWF_MATERIAL,
    SURFICIAL_SUBLAYERS,
)
from .build_dialog import BuildMutDialog
from .focus_dialog import FocusAreaDialog
from .ground_mesh_dialog import GroundMeshDialog
from .observations_dialog import ObservationsDialog
from .streams_dialog import StreamsDialog
from .wells_dialog import WellsDialog
from .wizard import ModelBuilderWizard, _select_unit, suggest_unsaved_project_save

def _note(text: str) -> QLabel:
    label = QLabel(text)
    label.setWordWrap(True)
    return label


def _move_row(
    source: QFormLayout,
    widget: QWidget,
    dest: QFormLayout,
    caption: str | None = None,
) -> None:
    """Move ``widget`` from ``source`` onto ``dest`` without deleting it.

    ``QFormLayout.takeRow`` frees the row when the result is released. Under the
    PyQt shipped with QGIS that deletes the widget, and the next use is an
    access violation. Reparenting removes the row and leaves the widget alive.

    The existing row label is kept and retitled when ``caption`` is set. The
    initial-heads page still holds that QLabel (``restart_source_label``) and
    shows or hides it after the move. Deleting it made the next ``setVisible``
    raise ``RuntimeError: wrapped C/C++ object of type QLabel has been deleted``
    once Write MUT project applied the saved model. Visibility is restored from
    the explicit hidden flag: ``setParent(None)`` hides a widget, and an
    unconditional ``show()`` would turn the Source run row back on.
    """
    label = source.labelForField(widget)
    show_widget = not widget.isHidden()
    show_label = isinstance(label, QLabel) and not label.isHidden()
    widget.setParent(None)
    use_label = None
    if isinstance(label, QLabel):
        label.setParent(None)
        if caption:
            label.setText(caption)
        if label.text().strip():
            use_label = label
        else:
            label.deleteLater()
    if use_label is not None:
        dest.addRow(use_label, widget)
        use_label.setVisible(show_label)
    elif caption:
        dest.addRow(caption, widget)
        created = dest.labelForField(widget)
        if isinstance(created, QLabel):
            created.setVisible(show_label or show_widget)
    else:
        dest.addRow(widget)
    widget.setVisible(show_widget)


class _EscapeFilter(QObject):
    """Embedded dialogs would close themselves on Escape. The window handles that key."""

    def eventFilter(self, watched, event) -> bool:  # noqa: ANN001
        if event.type() == QEvent.Type.KeyPress and event.key() == Qt.Key.Key_Escape:
            return True
        return False


class _WheelFilter(QObject):
    """A combo or spin box changes on the wheel only after it has been clicked.

    Qt delivers the wheel to the widget under the cursor. Returning true after
    ignore() keeps that field from handling it and lets the scroll area take it.
    ChildAdded covers a combo or spin box created after the window is built.
    """

    def eventFilter(self, watched, event) -> bool:  # noqa: ANN001
        if event.type() == QEvent.Type.ChildAdded:
            child = event.child()
            guard = getattr(self.parent(), "_guard_wheels", None)
            if isinstance(child, QWidget) and guard is not None:
                guard(child)
            return False
        if event.type() != QEvent.Type.Wheel:
            return False
        if not isinstance(watched, (QComboBox, QAbstractSpinBox)):
            return False
        if watched.hasFocus():
            return False
        event.ignore()
        return True


class _StepStack(QStackedWidget):
    """Show one step. A hidden step keeps neither its height nor its pixels.

    QStackedWidget's own size is the largest page, and it does not clip children.
    After a step change, the mesh step's build row was still drawn under the Dams page.
    """

    def __init__(self) -> None:
        super().__init__()
        self.setSizePolicy(QSizePolicy.Policy.Preferred, QSizePolicy.Policy.Maximum)
        self.currentChanged.connect(self.fit_current)

    def fit_current(self, _index: int = -1) -> None:
        current = self.currentWidget()
        for i in range(self.count()):
            widget = self.widget(i)
            if widget is not None:
                widget.setVisible(widget is current)
        self.setMinimumHeight(0)
        if current is None:
            self.setMaximumHeight(16777215)
            return
        current.adjustSize()
        height = current.sizeHint().height()
        if height < 1:
            height = current.minimumSizeHint().height()
        self.setMaximumHeight(max(height, 1))
        self.updateGeometry()

    def sizeHint(self):  # noqa: N802
        current = self.currentWidget()
        if current is None:
            return super().sizeHint()
        return current.sizeHint()

    def minimumSizeHint(self):  # noqa: N802
        current = self.currentWidget()
        if current is None:
            return super().minimumSizeHint()
        return current.minimumSizeHint()


class StepWindow(QDialog):
    """One narrow window. A menu choice shows a single step. Nothing on the step scrolls."""

    MAX_W = 520
    MAX_H = 640

    def __init__(
        self,
        session: "DefineModelDialog",
        title: str,
        steps: list[tuple[str, str, QWidget]],
        *,
        activity: bool = False,
        navigate: bool = False,
    ) -> None:
        super().__init__(session.iface.mainWindow())
        self.session = session
        self.steps = steps
        self.setWindowTitle(title)
        self.setMaximumSize(self.MAX_W, self.MAX_H)
        self.setMinimumWidth(420)
        self.heading = QLabel()
        self.heading.setStyleSheet("font-weight: bold;")
        self.heading.setWordWrap(True)
        # Stay inside the dialog margins so a long step title wraps instead of clipping.
        self.heading.setMaximumWidth(self.MAX_W - 16)
        self.stack = _StepStack()
        for _step_id, _name, widget in steps:
            self.stack.addWidget(widget)
        root = QVBoxLayout(self)
        root.setContentsMargins(8, 8, 8, 8)
        root.addWidget(self.heading)
        root.addWidget(self.stack)
        if activity:
            root.addWidget(session.mesh.progress)
            root.addWidget(session.mesh.log)
            session.mesh.progress.hide()
            session.mesh.log.hide()
        if navigate:
            row = QHBoxLayout()
            self.back_button = QPushButton("Back")
            self.next_button = QPushButton("Next")
            self.back_button.clicked.connect(lambda: self._cycle(-1))
            self.next_button.clicked.connect(lambda: self._cycle(1))
            row.addWidget(self.back_button)
            row.addWidget(self.next_button)
            row.addStretch(1)
            root.addLayout(row)
        self._index = 0
        self._show_index(0, gate=False)

    def _cycle(self, delta: int) -> None:
        """Move to the previous or next allowed step and wrap at the ends.

        A step this window's menu would refuse is skipped. The search wraps
        at most once. If no other step is allowed, stay here. ``show_id`` is
        the same path a menu choice uses, so the download box, Include
        switches, and the other step controls stay on this window.
        """
        count = len(self.steps)
        if count == 0:
            return
        start = self._index
        chosen = ""
        for offset in range(1, count):
            step_id = self.steps[(start + delta * offset) % count][0]
            if self.session.allow_step(step_id, self, announce=False):
                chosen = step_id
                break
        if not chosen:
            # Every other step is closed. One refusal, the same one the menu shows.
            self.session.allow_step(self.steps[(start + delta) % count][0], self)
            return
        self.show_id(chosen)

    def show_id(self, step_id: str) -> None:
        ids = [step[0] for step in self.steps]
        if step_id not in ids:
            return
        self._show_index(ids.index(step_id), gate=True)
        if self.steps[self._index][0] != step_id:
            return
        self.session.wizard.host = self
        self.show()
        self.raise_()
        self.activateWindow()

    def start_fresh(self, **kwargs) -> None:
        """The visible window is the wizard host. New project clears the session."""
        self.session.start_fresh(**kwargs)

    def set_project_path(self, path: str, *, source: str = "header", force: bool = False) -> None:
        """Open and Download report the project file through this window."""
        self.session.set_project_path(path, source=source, force=force)

    def _show_index(self, index: int, gate: bool) -> None:
        step_id = self.steps[index][0]
        if gate and not self.session.allow_step(step_id, self):
            return
        self._index = index
        self.stack.setCurrentIndex(index)
        self.heading.setText(self.steps[index][1])
        self._hide_stale_shells()
        self.session.on_step(step_id, self)
        self.stack.fit_current(index)
        self.adjustSize()
        hint = self.sizeHint()
        width = min(max(hint.width(), 420), self.MAX_W)
        height = max(hint.height(), 1)
        # The open step may be taller than MAX_H. Hidden steps must not add height.
        self.setMaximumWidth(self.MAX_W)
        self.setMaximumHeight(max(self.MAX_H, height))
        self.resize(width, height)

    def _hide_stale_shells(self) -> None:
        """Drop a numerical-model or mesh window left up behind this one.

        Changing the step only updates this window. Another shell on the Mesh
        step stays on screen and its build row and log show under the Dams page.
        """
        titles = {
            self.windowTitle(),
            "MUT Model Builder: ground surface mesh",
        }
        for widget in QApplication.topLevelWidgets():
            if widget is self or not isinstance(widget, QDialog):
                continue
            if widget.windowTitle() not in titles or not widget.isVisible():
                continue
            if widget.isAncestorOf(self):
                continue
            widget.hide()

    def changeEvent(self, event) -> None:  # noqa: N802
        super().changeEvent(event)
        if event.type() != QEvent.Type.ActivationChange or not self.isActiveWindow():
            return
        # The download box belongs on the conceptual window. A numerical step
        # can share an id (streams, lakes, dams) and must not take the box.
        if self is self.session.raw_window and self.steps:
            self.session.place_gather_for(self.steps[self._index][0])

    def closeEvent(self, event) -> None:  # noqa: N802
        self.session._remember_output_folder()
        self.session.note_closed(self)
        super().closeEvent(event)


CONCEPTUAL_STEPS: tuple[tuple[str, str], ...] = (
    ("project", "Project"),
    ("reference", "Reference map"),
    ("region", "Region of interest"),
    ("ground", "Ground surface"),
    ("streams", "Streams and stream gauges"),
    ("lakes", "Lakes"),
    ("dams", "Dams and control structures"),
    ("climate", "Climate"),
)

NUMERICAL_STEPS: tuple[tuple[str, str], ...] = (
    ("boundary", "Outer boundary"),
    ("streams", "Streams"),
    ("lakes", "Lake mesh targets"),
    ("dams", "Dam mesh targets"),
    ("mesh", "Mesh"),
    ("focus", "Focus area"),
    ("heads", "Initial heads"),
    ("swf", "Surface water"),
    ("cln", "Connected linear network"),
    ("wells", "Water wells"),
    ("drains", "Drains"),
    ("recharge", "Recharge"),
    ("observations", "Observation points"),
    ("defaults", "Model defaults"),
    ("write", "Write MUT project"),
)


class DefineModelDialog(QDialog):
    """Holds the model widgets. Conceptual Model and Numerical model are separate short windows."""

    RAW_STEPS = tuple(step_id for step_id, _label in CONCEPTUAL_STEPS)
    MODEL_OPEN = frozenset({"boundary"})

    def __init__(self, iface) -> None:
        super().__init__(iface.mainWindow())
        self.iface = iface
        self.hide()
        self._syncing = False
        self._escape = _EscapeFilter(self)
        self._wheel = _WheelFilter(self)
        self.raw_window: StepWindow | None = None
        self.model_window: StepWindow | None = None
        self._open_windows = 0

        self.wizard = ModelBuilderWizard(iface, embedded=True)
        self.wizard.host = self
        self.mesh = self._panel(GroundMeshDialog(iface, embedded=True))
        self.focus = self._panel(FocusAreaDialog(iface, embedded=True))
        self.focus.host = self
        self.wells = self._panel(WellsDialog(iface, embedded=True))
        self.obs = self._panel(ObservationsDialog(iface, embedded=True))
        self.streams = self._panel(StreamsDialog(iface, embedded=True))
        self.streams.ranking_donor = self.mesh.stream_options
        self.build = BuildMutDialog(iface, embedded=True)
        self._panel(self.build)
        self.build.hide()
        self.mesh.log.setMaximumHeight(48)
        self.mesh.progress.setMaximumHeight(14)
        self.build.log.setMaximumHeight(64)
        self.build.summary.setWordWrap(True)

        self.stress_label = _note("")
        self.output_label = _note("")
        self._refresh_climate_notes()
        self.build.climate.currentIndexChanged.connect(self._refresh_climate_notes)
        self.build.update_buttons()
        self.build.include_swf.setText("Include SWF")
        self.build.include_nchos.setText("Outlet flags (.nchos)")
        self.build.include_cln.setText("Include CLN conduits")

        self._gather_layouts: dict[str, QVBoxLayout] = {}
        self.raw_pages = self._make_raw_pages()
        self.model_pages = self._make_model_pages()
        self._guard_wheels(self)

        beside = FocusAreaDialog.open_project_yaml()
        if beside is not None and beside.is_file():
            self.set_project_path(str(beside), source="header")
        else:
            self.start_fresh()
        self._bury_shells()

    def _bury_shells(self) -> None:
        """Source dialogs keep their widgets after the fields move onto a step.

        Left as parentless windows they can show the mesh build row again.
        """
        for dialog in (self.mesh, self.streams, self.build):
            dialog.setWindowFlags(Qt.WindowType.Widget)
            dialog.setParent(self)
            dialog.setAttribute(Qt.WA_DontShowOnScreen, True)
            dialog.hide()

    def _guard_wheels(self, root: QWidget) -> None:
        """StrongFocus and a wheel filter for every combo and spin box under ``root``.

        The filter is also installed on ordinary widgets. A filter on the dialog
        itself does not see a child's wheel, and a combo created later (folder
        scan roles) must be guarded when it is added.
        """
        if not isinstance(root, QWidget):
            return
        for widget in (root, *root.findChildren(QWidget)):
            if widget.property("_mut_wheel_guard"):
                continue
            widget.setProperty("_mut_wheel_guard", True)
            widget.installEventFilter(self._wheel)
            if isinstance(widget, (QComboBox, QAbstractSpinBox)):
                widget.setFocusPolicy(Qt.FocusPolicy.StrongFocus)

    def _panel(self, dialog: QDialog) -> QDialog:
        dialog.setWindowFlags(Qt.WindowType.Widget)
        dialog.setSizePolicy(QSizePolicy.Policy.Preferred, QSizePolicy.Policy.Minimum)
        if hasattr(dialog, "log"):
            dialog.log.setMaximumHeight(140)
        dialog.installEventFilter(self._escape)
        return dialog

    def open_raw(self, step_id: str = "project") -> None:
        self._open(self._raw_window(), step_id)

    def open_model(self, step_id: str = "boundary") -> None:
        self._open(self._model_window(), step_id)

    def _raw_window(self) -> StepWindow:
        if self.raw_window is None:
            self.raw_window = self._new_window(
                "MUT Model Builder: Conceptual Model",
                self.raw_pages,
                "_raw_shell",
                navigate=True,
            )
        return self.raw_window

    def _model_window(self) -> StepWindow:
        if self.model_window is None:
            self.model_window = self._new_window(
                "MUT Model Builder: Numerical model",
                self.model_pages,
                "_model_shell",
                activity=True,
                navigate=True,
            )
        return self.model_window

    def _new_window(
        self, title: str, pages, shell_attr: str, activity: bool = False, navigate: bool = False
    ) -> StepWindow:
        """A fresh window. The previous shell is removed after its pages have moved."""
        window = StepWindow(self, title, pages, activity=activity, navigate=navigate)
        previous = getattr(self, shell_attr, None)
        setattr(self, shell_attr, window)
        if previous is not None and previous is not window:
            previous.deleteLater()
        self._open_windows += 1
        return window

    def _open(self, window: StepWindow, step_id: str) -> None:
        self.wizard.host = window
        window.show_id(step_id)

    def allow_step(self, step_id: str, window: StepWindow | None = None, *, announce: bool = True) -> bool:
        """Conceptual pages stay open. Numerical pages other than the outer boundary need project.yaml.

        Streams, lakes, and dams share ids across the two menus, so the window decides the gate.
        Back and Next pass ``announce=False`` while looking for an open step, so a closed step
        is skipped without a dialog. Opening the step still goes through ``show_id``.
        """
        if window is self.raw_window or (window is None and step_id in self.RAW_STEPS):
            return True
        if step_id in self.MODEL_OPEN:
            return True
        return self._ensure_project(announce=announce)

    def on_step(self, step_id: str, window: StepWindow | None = None) -> None:
        conceptual = window is self.raw_window or (window is None and step_id in self._gather_layouts)
        numerical = window is self.model_window or (window is None and step_id not in self._gather_layouts)
        if conceptual:
            self.place_gather_for(step_id)
            if step_id == "ground":
                self._refresh_run_summary()
            if step_id in self._gather_layouts:
                self._sync_feature_controls()
        if numerical and step_id == "boundary":
            self._sync_half_width()
        mesh_steps = {"streams", "lakes", "dams", "mesh"}
        if numerical:
            for button in (self.mesh.build_button, self.mesh.cancel_button, self.mesh.folder_button):
                button.setVisible(step_id == "mesh")
            self.mesh.progress.setVisible(step_id == "mesh")
            self.mesh.log.setVisible(step_id in mesh_steps)
        if self.mesh.isVisible() and not self.mesh.isAncestorOf(self.model_window or self):
            self.mesh.hide()
        if step_id in mesh_steps:
            self.mesh.update_buttons()
        if step_id in {
            "heads",
            "swf",
            "cln",
            "wells",
            "drains",
            "recharge",
            "observations",
            "defaults",
            "write",
        }:
            self.build.sync_built_meshes()
        if step_id == "write":
            self.build.update_buttons()

    def place_gather_for(self, step_id: str) -> None:
        """The download progress row stays on the open conceptual data step."""
        layout = self._gather_layouts.get(step_id)
        if layout is not None:
            self._place_gather(layout, "Download")

    def _place_gather(self, layout: QVBoxLayout, label: str) -> None:
        page = self.wizard.project_page
        box = page.download_box
        if page.gather_button.text() != label:
            page.gather_button.setText(label)
        if layout.indexOf(box) < 0:
            layout.addWidget(box)
        box.show()

    def note_closed(self, window: StepWindow) -> None:
        if window is self.raw_window:
            self.raw_window = None
        if window is self.model_window:
            self.model_window = None
        self._open_windows = max(0, self._open_windows - 1)
        if self._open_windows == 0:
            self._cleanup_session()

    def _show_watershed_outlines(self, canvas) -> None:
        """Zoom to a scale where the watershed service actually draws.

        HUC8 lines are drawn only between about 1:2,000,000 and 1:870,000.
        The full service extent is the globe, and at that scale every level is hidden.
        """
        from qgis.core import QgsCoordinateReferenceSystem, QgsCoordinateTransform, QgsPointXY

        destination = canvas.mapSettings().destinationCrs()
        if not destination.isValid():
            destination = QgsCoordinateReferenceSystem("EPSG:3857")
            canvas.setDestinationCrs(destination)
        site = self.wizard.site_page
        lat, lon = site.lat.value(), site.lon.value()
        # 1:5,000,000 shows 6-digit basins. Without a location, 1:40,000,000 shows the 2-digit regions.
        if lat == 0.0 and lon == 0.0:
            lat, lon, scale = 39.0, -98.0, 40_000_000
        else:
            scale = 5_000_000
        source = QgsCoordinateReferenceSystem("EPSG:4326")
        try:
            transform = QgsCoordinateTransform(source, destination, QgsProject.instance())
            center = transform.transform(QgsPointXY(lon, lat))
        except Exception:
            canvas.setDestinationCrs(QgsCoordinateReferenceSystem("EPSG:3857"))
            transform = QgsCoordinateTransform(
                source, canvas.mapSettings().destinationCrs(), QgsProject.instance()
            )
            center = transform.transform(QgsPointXY(lon, lat))
        canvas.setCenter(center)
        canvas.zoomScale(scale)
        canvas.refresh()

    def _sync_half_width(self) -> None:
        square = self.wizard.boundary_page.mode() == "square"
        regional = self.wizard.site_page.regional
        regional.setVisible(square)
        form = self._location_form
        label = form.labelForField(regional)
        if isinstance(label, QLabel):
            label.setVisible(square)

    def _make_raw_pages(self) -> list[tuple[str, str, QWidget]]:
        from ..core.qgis_project import add_reference_layer

        reference = QWidget()
        ref_layout = QVBoxLayout(reference)
        ref_layout.setContentsMargins(0, 0, 0, 0)
        ref_note = QLabel(
            "Add a map before you choose the area. "
            "Watershed outlines cover the United States. "
            "A named river outside the United States is delineated on Region of interest."
        )
        ref_note.setWordWrap(True)
        ref_layout.addWidget(ref_note)
        osm = QPushButton("Add OpenStreetMap")
        outlines = QPushButton("Add watershed outlines")
        osm.setAutoDefault(False)
        outlines.setAutoDefault(False)
        def add_map(kind: str) -> None:
            from qgis.core import QgsCoordinateTransform, QgsRectangle

            layer = add_reference_layer(QgsProject.instance(), kind)
            if layer is None:
                QMessageBox.warning(
                    reference,
                    "Reference map",
                    "The reference map could not be added. Check the network connection and try again.",
                )
                return
            canvas = self.iface.mapCanvas()
            if kind == "watershed":
                self._show_watershed_outlines(canvas)
            else:
                extent = layer.extent()
                if extent.isEmpty():
                    extent = QgsRectangle(-20037508.34, -20037508.34, 20037508.34, 20037508.34)
                destination = canvas.mapSettings().destinationCrs()
                if layer.crs().isValid() and destination.isValid() and layer.crs() != destination:
                    try:
                        transform = QgsCoordinateTransform(layer.crs(), destination, QgsProject.instance())
                        extent = transform.transformBoundingBox(extent)
                    except Exception:
                        canvas.setDestinationCrs(layer.crs())
                canvas.setExtent(extent)
                canvas.refresh()

        osm.clicked.connect(lambda: add_map("osm"))
        outlines.clicked.connect(lambda: add_map("watershed"))
        ref_layout.addWidget(osm)
        ref_layout.addWidget(outlines)
        ref_layout.addStretch()

        src = self.wizard.sources_page
        ground = QWidget()
        ground_layout = QVBoxLayout(ground)
        ground_layout.setContentsMargins(0, 0, 0, 0)
        dem_host = QWidget()
        dem_form = QFormLayout(dem_host)
        dem_form.setContentsMargins(0, 0, 0, 0)
        dem_form.addRow(src.dem_30)
        dem_form.addRow(src.dem_1)
        ground_layout.addWidget(dem_host)
        self.wizard.data_page.setContentsMargins(0, 0, 0, 0)
        ground_layout.addWidget(self.wizard.data_page)
        src.climate.setParent(src)
        src.climate.hide()
        ground_layout.addWidget(src)
        ground_note = QLabel(
            "Download writes the ground surface and the bedrock surface. "
            "30 m is the default regional DEM. 1 m uses lidar and sets the regional cell size to 1 m. "
            "A grid above 40 million cells asks for confirmation, and a grid above 250 million cells is refused. "
            "Lakes stay at the water surface until Lakes is included."
        )
        ground_note.setWordWrap(True)
        ground_layout.addWidget(ground_note)

        streams = self._feature_page(
            src.include_streams,
            "Include downloads stream lines and stream gauges for this region. "
            "Unchecking Include leaves those files on disk and keeps streams out of the numerical model.",
        )
        lakes = self._feature_page(
            src.include_lakes,
            "Include lowers lake water surfaces using measured bathymetry where it exists, "
            "otherwise an estimate. The ground surface has to be downloaded first. "
            "Unchecking Include leaves the files on disk and keeps lakes out of the numerical model.",
        )
        lake_form = QFormLayout()
        _move_row(src.options_form, src.lake_area, lake_form, "Smallest lake")
        lakes.layout().insertLayout(1, lake_form)

        dams = self._feature_page(
            src.include_dams,
            "Include downloads dams and control structures. "
            "A manual dam is a crest digitized on the map, with the operating levels from the reservoir chart: "
            "top of dam, summer upper and lower rule curves, and the winter level. "
            "Summer upper is the control stage. "
            "Unchecking Include leaves the files on disk and keeps dams out of the numerical model.",
        )
        src.refresh.setParent(None)
        box_layout = self.wizard.project_page.download_box.layout()
        box_layout.insertWidget(0, src.refresh)
        self.mesh.manual_box.setParent(None)
        dams.layout().insertWidget(2, self.mesh.manual_box)

        climate = self._feature_page(
            src.include_climate,
            "Include downloads domain-mean precipitation, temperature, and outlet flows. "
            "Unchecking Include leaves those files on disk and keeps them out of recharge.",
        )
        for step_id, page in (
            ("ground", ground),
            ("streams", streams),
            ("lakes", lakes),
            ("dams", dams),
            ("climate", climate),
        ):
            layout = page.layout()
            assert isinstance(layout, QVBoxLayout)
            self._gather_layouts[step_id] = layout
        self._place_gather(ground_layout, "Download")
        for box in (src.include_streams, src.include_lakes, src.include_dams, src.include_climate):
            box.toggled.connect(self._persist_includes)
        src.dem_30.toggled.connect(self._persist_includes)

        pages = {
            "project": self.wizard.project_page,
            "reference": reference,
            "region": self.wizard.region_page,
            "ground": ground,
            "streams": streams,
            "lakes": lakes,
            "dams": dams,
            "climate": climate,
        }
        return [(step_id, label, pages[step_id]) for step_id, label in CONCEPTUAL_STEPS]

    def _feature_page(self, include: QWidget, note: str) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(include)
        text = QLabel(note)
        text.setWordWrap(True)
        layout.addWidget(text)
        return page

    def _sync_feature_controls(self) -> None:
        """An unchecked Include leaves the download and the manual dam form inactive."""
        src = self.wizard.sources_page
        page = self.wizard.project_page
        if not page.gather_busy():
            page._set_gather_busy(False)
        self.mesh.manual_box.setEnabled(src.include_dams.isChecked())
        if self.mesh.project is not None:
            self.mesh.update_buttons()

    def _persist_includes(self, _checked: bool = False) -> None:
        """Keep the open project and the mesh dialog on the same include flags."""
        self._sync_feature_controls()
        src = self.wizard.sources_page
        opts = src.options()
        loaded = self.wizard.loaded
        if loaded is not None:
            loaded.options.include_streams = opts.include_streams
            loaded.options.include_lakes = opts.include_lakes
            loaded.options.include_dams = opts.include_dams
            loaded.options.include_climate = opts.include_climate
            loaded.options.climate_retrieval = opts.climate_retrieval
            loaded.options.coarse_resolution_m = opts.coarse_resolution_m
            loaded.options.lake_min_area_ha = opts.lake_min_area_ha
            if loaded.yaml_path.is_file():
                try:
                    loaded.save()
                except OSError:
                    pass
        mesh_project = self.mesh.project
        if mesh_project is not None:
            mesh_project.options.include_streams = opts.include_streams
            mesh_project.options.include_lakes = opts.include_lakes
            mesh_project.options.include_dams = opts.include_dams
            mesh_project.options.include_climate = opts.include_climate
            mesh_project.options.climate_retrieval = opts.climate_retrieval
            self.mesh.update_buttons()

    def _make_model_pages(self) -> list[tuple[str, str, QWidget]]:
        boundary = QWidget()
        boundary_layout = QVBoxLayout(boundary)
        boundary_layout.setContentsMargins(0, 0, 0, 0)
        location = QWidget()
        form = QFormLayout(location)
        form.setContentsMargins(0, 0, 0, 0)
        self._location_form = form
        site = self.wizard.site_page
        _move_row(site.layout(), site.lat, form, "Latitude")
        _move_row(site.layout(), site.lon, form, "Longitude")
        pick = QPushButton("Pick on map")
        pick.setAutoDefault(False)
        pick.clicked.connect(self.wizard.start_pick)
        form.addRow("", pick)
        site.auto_crs.setText("UTM zone of this location")
        _move_row(site.layout(), site.auto_crs, form)
        _move_row(site.layout(), site.crs, form, "Projection")
        _move_row(site.layout(), site.regional, form, "Half-width")
        boundary_layout.addWidget(location)
        boundary_layout.addWidget(self.wizard.boundary_page)
        self.wizard.boundary_page.group.idToggled.connect(lambda _i, checked: checked and self._sync_half_width())

        mesh_page = QWidget()
        mesh_layout = QVBoxLayout(mesh_page)
        mesh_layout.setContentsMargins(0, 0, 0, 0)
        name_host = QWidget()
        name_form = QFormLayout(name_host)
        name_form.setContentsMargins(0, 0, 0, 0)
        _move_row(self.mesh.file_form, self.mesh.name, name_form, "Mesh name")
        mesh_layout.addWidget(name_host)
        mesh_layout.addWidget(self.mesh.sizes_box)
        mesh_layout.addWidget(self.mesh.smooth_box)
        mesh_layout.addWidget(self.mesh.summary)
        row = QHBoxLayout()
        for button in (self.mesh.build_button, self.mesh.cancel_button, self.mesh.folder_button):
            button.setAutoDefault(False)
            row.addWidget(button)
        row.addStretch()
        mesh_layout.addLayout(row)

        swf = QWidget()
        swf_layout = QVBoxLayout(swf)
        swf_layout.setContentsMargins(0, 0, 0, 0)
        swf_form = QFormLayout()
        _move_row(self.build.file_form, self.build.include_swf, swf_form)
        _move_row(self.build.file_form, self.build.include_nchos, swf_form)
        swf_layout.addLayout(swf_form)
        swf_layout.addStretch()

        cln = QWidget()
        cln_layout = QVBoxLayout(cln)
        cln_layout.setContentsMargins(0, 0, 0, 0)
        cln_form = QFormLayout()
        _move_row(self.build.file_form, self.build.include_cln, cln_form)
        _move_row(self.streams.file_form, self.streams.stream_spacing, cln_form, "Conduit spacing")
        cln_layout.addLayout(cln_form)
        cln_layout.addStretch()

        heads = QWidget()
        heads_layout = QVBoxLayout(heads)
        heads_layout.setContentsMargins(0, 0, 0, 0)
        heads_layout.setSpacing(4)
        heads_form = QFormLayout()
        heads_form.setContentsMargins(0, 0, 0, 0)
        heads_form.setHorizontalSpacing(6)
        heads_form.setVerticalSpacing(2)
        # Labels sit above the fields so the source-run path uses the row width
        # instead of a narrow column beside a short label.
        heads_form.setRowWrapPolicy(QFormLayout.RowWrapPolicy.WrapAllRows)
        heads_form.setFieldGrowthPolicy(QFormLayout.FieldGrowthPolicy.AllNonFixedFieldsGrow)
        heads_form.setFormAlignment(Qt.AlignmentFlag.AlignLeft | Qt.AlignmentFlag.AlignTop)
        heads_form.setLabelAlignment(Qt.AlignmentFlag.AlignLeft | Qt.AlignmentFlag.AlignVCenter)
        _move_row(self.build.file_form, self.build.initial_heads, heads_form)
        _move_row(self.build.file_form, self.build.restart_source, heads_form, "Source run")
        self.build.initial_heads.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        self.build.restart_source.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        self.build.restart_source.setMinimumWidth(500)
        heads_layout.addLayout(heads_form)

        drains = QWidget()
        drains_form = QFormLayout(drains)
        _move_row(self.build.fcs_form, self.build.flow_control, drains_form)

        recharge = QWidget()
        recharge_form = QFormLayout(recharge)
        _move_row(self.build.file_form, self.build.climate, recharge_form)
        _move_row(self.build.file_form, self.build.recharge, recharge_form)
        _move_row(self.build.file_form, self.build.gauge_note, recharge_form)

        observations = QWidget()
        obs_layout = QVBoxLayout(observations)
        obs_layout.setContentsMargins(0, 0, 0, 0)
        obs_layout.addWidget(self.obs)
        obs_form = QFormLayout()
        _move_row(self.build.lake_form, self.build.lake_level_obs, obs_form, "Lake levels")
        obs_layout.addLayout(obs_form)

        defaults = QWidget()
        defaults_layout = QVBoxLayout(defaults)
        defaults_layout.setContentsMargins(0, 0, 0, 0)
        text = QLabel(self._defaults_text())
        text.setWordWrap(True)
        defaults_layout.addWidget(text)
        defaults_layout.addWidget(self.stress_label)
        defaults_layout.addWidget(self.output_label)
        defaults_layout.addStretch()

        write = QWidget()
        write_layout = QVBoxLayout(write)
        write_layout.setContentsMargins(0, 0, 0, 0)
        write_form = QFormLayout()
        _move_row(self.build.file_form, self.build.mesh, write_form, "Mesh")
        _move_row(self.build.file_form, self.build.model_name, write_form, "Model name")
        write_layout.addLayout(write_form)
        write_row = QHBoxLayout()
        self.write_button = QPushButton("Write MUT project")
        self.write_button.setAutoDefault(False)
        self.write_button.clicked.connect(self.build.build)
        self.build.write_proxy = self.write_button
        for button in (self.write_button, self.build.cancel_button, self.build.folder_button):
            button.setAutoDefault(False)
            write_row.addWidget(button)
        write_row.addStretch()
        write_layout.addLayout(write_row)
        write_layout.addWidget(self.build.summary)
        write_layout.addWidget(self.build.progress)
        write_layout.addWidget(self.build.log)

        pages = {
            "boundary": boundary,
            "streams": self.mesh.streams_box,
            "lakes": self.mesh.lakes_box,
            "dams": self.mesh.dams_box,
            "mesh": mesh_page,
            "focus": self.focus,
            "heads": heads,
            "swf": swf,
            "cln": cln,
            "wells": self.wells,
            "drains": drains,
            "recharge": recharge,
            "observations": observations,
            "defaults": defaults,
            "write": write,
        }
        return [(step_id, label, pages[step_id]) for step_id, label in NUMERICAL_STEPS]

    def _defaults_text(self) -> str:
        return (
            f"Layers, materials, and the solver stay at the plugin defaults. "
            f"Surficial: {SURFICIAL_SUBLAYERS} log-proportional sublayers, material {DEFAULT_GWF_MATERIAL}. "
            f"Bedrock: {BEDROCK_SUBLAYERS} uniform sublayers, "
            f"base {BEDROCK_EXTENSION_M:g} m below the surficial base, material {DEFAULT_GWF_BEDROCK_MATERIAL}. "
            f"SWF material {DEFAULT_SWF_MATERIAL}. "
            f"CLN material {DEFAULT_CLN_MATERIAL}, channel width {CLN_CHANNEL_WIDTH_M:g} m. "
            f"Solver SMS set {DEFAULT_SMS_SET}. "
            "Stress periods and output times follow the recharge choice."
        )

    def _project_on_disk(self) -> Path | None:
        loaded = self.wizard.loaded
        if loaded is not None and loaded.yaml_path.is_file():
            return loaded.yaml_path
        text = getattr(self, "project_path", "") or ""
        if not text:
            return None
        path = Path(text)
        return path if path.is_file() else None

    def _ensure_project(self, *, announce: bool = True) -> bool:
        """Load the header project file, or write one from Project Setup and the boundary.

        A file already in the header is left as it is. Saving again from the wizard
        would replace meshes and models the mesh page has written.
        """
        existing = self._project_on_disk()
        if existing is not None:
            if self.mesh.project is None:
                self.set_project_path(str(existing), source="header", force=True)
            return True
        page = self.wizard.project_page
        missing: list[str] = []
        if not page.name.text().strip():
            missing.append("project name")
        if not page.output.filePath().strip():
            missing.append("output folder")
        if missing:
            if announce:
                if len(missing) == 1:
                    what = f"the {missing[0]}"
                else:
                    what = "the project name and the output folder"
                QMessageBox.warning(
                    self.model_window or self,
                    "Project file",
                    f"Set {what} on Conceptual Model, Project, before this step. "
                    "The project file is written from those fields and from the boundary.",
                )
            return False
        typed = self.mesh.mesh_name()
        try:
            project = self.wizard.build_project()
            path = project.save()
        except (OSError, ValueError, TypeError) as exc:
            if announce:
                QMessageBox.warning(self, "Project file", str(exc))
            return False
        self.set_project_path(str(path), source="gate", force=True)
        if typed and self.mesh.mesh_name() != typed:
            self.mesh.name.setEditText(typed)
            self.mesh.show_preview()
        return True

    def start_fresh(self, *, focus_name: bool = False) -> None:
        """Drop any remembered project so a new model asks for name, description, and location.

        A blank window leaves focus on New project. The New project button passes
        ``focus_name`` so the cursor moves to the name after the form is cleared.
        """
        self._syncing = True
        try:
            self.project_path = ""
            for dialog in (self.mesh, self.focus, self.wells, self.obs, self.streams, self.build):
                dialog.yaml.blockSignals(True)
                dialog.yaml.setFilePath("")
                dialog.yaml.blockSignals(False)
                dialog.load_project("")
            wizard = self.wizard
            wizard.loaded = None
            project = wizard.project_page
            project.clear_rough()
            project.name.clear()
            project.description.clear()
            project.output.setFilePath("")
            _select_unit(project.length_units, "meters", "meters")
            _select_unit(project.time_units, "days", "days")
            site = wizard.site_page
            site.lat.setValue(0.0)
            site.lon.setValue(0.0)
            site.regional.setValue(20.0)
            boundary = wizard.boundary_page
            boundary.applied_mode = ""
            boundary.boundary_file = ""
            boundary.boundary_name = ""
            boundary.boundary_source = ""
            boundary.candidates = []
            boundary.file.blockSignals(True)
            boundary.file.setFilePath("")
            boundary.file.blockSignals(False)
            boundary.margin.setValue(1.0)
            boundary.set_mode("square")
            data = wizard.data_page
            data.folder.setFilePath("")
            data.set_rows([])
            data.scanned_folder = ""
            src = wizard.sources_page
            for widget in (
                src.dem_30,
                src.include_streams,
                src.include_lakes,
                src.include_dams,
                src.include_climate,
            ):
                widget.blockSignals(True)
            src.dem_30.setChecked(True)
            src.include_streams.setChecked(False)
            src.include_lakes.setChecked(False)
            src.include_dams.setChecked(False)
            src.include_climate.setChecked(False)
            for widget in (
                src.dem_30,
                src.include_streams,
                src.include_lakes,
                src.include_dams,
                src.include_climate,
            ):
                widget.blockSignals(False)
            src._dem_product_changed()
            self.mesh.manual_box.setEnabled(False)
            wizard.update_rubber_bands()
        finally:
            self._syncing = False
        if focus_name:
            self.wizard.project_page.name.setFocus()

    def focus_write(self) -> None:
        self.write_button.setFocus()

    def _refresh_run_summary(self) -> None:
        try:
            self.wizard.sources_page.initializePage()
        except (RuntimeError, ValueError, TypeError):
            pass
        try:
            self.wizard.run_page.initializePage()
        except (RuntimeError, ValueError, TypeError):
            pass

    def _refresh_climate_notes(self) -> None:
        mode = self.build.climate.currentData()
        if mode in ("gauge", "average", "specified"):
            stress = (
                f"One transient stress period of {AVERAGE_SPINUP_DAYS:.0e} days "
                "(ATS maximum step 1e6 days). No type, duration, or ATS editor."
            )
            output = "Output times (days): " + ", ".join(AVERAGE_OC_TIMES) + "."
        elif mode == "transient":
            stress = "Monthly transient stress periods from the downloaded climate series. No type or duration editor."
            output = "One output time at each month end, at most 24 times, from the climate series."
        else:
            stress = "One steady stress period, type SS, duration 1."
            output = "One output time at 1 day."
        self.stress_label.setText("Fixed default. " + stress)
        self.output_label.setText("Fixed default. " + output)

    def set_project_path(self, path: str, *, source: str = "header", force: bool = False) -> None:
        if self._syncing or not path:
            return
        self._syncing = True
        try:
            self.project_path = path
            if source != "wizard" and Path(path).is_file():
                self.wizard.load_yaml_path(path, notify_host=False)
            for dialog in (self.mesh, self.focus, self.wells, self.obs, self.streams, self.build):
                current = dialog.yaml.filePath()
                if current != path:
                    dialog.yaml.setFilePath(path)
                elif force:
                    dialog.load_project(path)
        finally:
            self._syncing = False

    def _cancel(self) -> None:
        busy = False
        if self.build.task is not None:
            self.build.cancel()
            busy = True
        if self.mesh.busy():
            self.mesh.cancel()
            busy = True
        if self.streams.busy():
            self.streams.cancel()
            busy = True
        if self.focus.task is not None or self.focus.build_task is not None:
            self.focus.cancel()
            busy = True
        if self.wizard.run_page.task is not None:
            self.wizard.run_page.cancel()
            busy = True
        if self.wizard.project_page.gather_busy():
            self.wizard.project_page.cancel_gather()
            busy = True
        if not busy:
            self.close()

    def _remember_output_folder(self) -> None:
        page = self.wizard.project_page
        suggest_unsaved_project_save(page.output.filePath(), page.name.text(), create=True)

    def hideEvent(self, event) -> None:  # noqa: N802
        self._remember_output_folder()
        super().hideEvent(event)

    def _cleanup_session(self) -> None:
        if getattr(self, "_cleaning", False):
            return
        self._cleaning = True
        try:
            self._cleanup_parts()
        finally:
            self._cleaning = False

    def _cleanup_parts(self) -> None:
        for part in (self.mesh, self.focus, self.build):
            persist = getattr(part, "persist_settings", None)
            if persist is not None:
                persist()
        for part in (self.wizard, self.mesh, self.focus, self.wells, self.obs, self.streams, self.build):
            cleanup = getattr(part, "cleanup", None)
            if cleanup is not None:
                cleanup()

    def closeEvent(self, event) -> None:  # noqa: N802
        self._remember_output_folder()
        for window in (self.raw_window, self.model_window):
            if window is not None:
                window.close()
        self._cleanup_session()
        for name in ("_raw_shell", "_model_shell"):
            shell = getattr(self, name, None)
            if shell is not None:
                shell.deleteLater()
                setattr(self, name, None)
        super().closeEvent(event)
