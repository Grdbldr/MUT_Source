"""One Define Model window whose pages follow Chapter 3 of the User's Guide."""

from __future__ import annotations

from pathlib import Path

from qgis.gui import QgsFileWidget
from qgis.PyQt.QtCore import QEvent, QObject, Qt
from qgis.PyQt.QtWidgets import (
    QAbstractSpinBox,
    QComboBox,
    QDialog,
    QFormLayout,
    QGroupBox,
    QHBoxLayout,
    QLabel,
    QPushButton,
    QScrollArea,
    QSizePolicy,
    QSplitter,
    QStackedWidget,
    QTreeWidget,
    QTreeWidgetItem,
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
from .chapter3 import Heading, children, sections
from .focus_dialog import FocusAreaDialog
from .ground_mesh_dialog import GroundMeshDialog
from .observations_dialog import ObservationsDialog
from .streams_dialog import StreamsDialog
from .wells_dialog import WellsDialog
from .wizard import ModelBuilderWizard, _select_unit, suggest_unsaved_project_save

# Notes shown on a heading. Flag notes are the folded controls the chapter does not describe.
_FLAG_IDS = frozenset({"gwf_top", "gwf_initial", "bc_rch"})

# Plugin-only rows under Defining the Template Mesh. Not Chapter 3 headings.
_TEMPLATE_TASKS = (
    ("template_boundary", "Boundary"),
    ("template_mesh_build", "Mesh"),
    ("template_rivers", "Rivers and streams"),
    ("template_lakes", "Lakes and dams"),
    ("template_smooth", "Smoothing"),
)
_PAGE_ROLE = Qt.ItemDataRole.UserRole
_SECTION_ROLE = Qt.ItemDataRole.UserRole + 1
# Mesh build, Find streams, and Find dams share this progress bar and log.
_MESH_ACTIVITY = frozenset({"template_mesh_build", "template_rivers", "template_lakes"})


def _flag(text: str) -> QLabel:
    label = QLabel(text)
    label.setWordWrap(True)
    label.setStyleSheet("QLabel { background: #fff4d6; border: 1px solid #e0c36a; padding: 4px; }")
    return label


def _adopt(layout: QVBoxLayout, widget: QWidget) -> None:
    """Reparent ``widget`` onto ``layout`` and keep it visible.

    Hide before dropping the parent so a visible child does not become a window.
    """
    widget.hide()
    widget.setParent(None)
    layout.addWidget(widget)
    widget.show()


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
    """
    label = source.labelForField(widget)
    widget.setParent(None)
    widget.show()
    use_label = None
    if isinstance(label, QLabel):
        text = label.text().strip()
        label.setParent(None)
        if caption is None and text:
            use_label = label
            label.show()
        else:
            label.hide()
            label.deleteLater()
    if caption is not None:
        dest.addRow(caption, widget)
    elif use_label is not None:
        dest.addRow(use_label, widget)
    else:
        dest.addRow(widget)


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


class DefineModelDialog(QDialog):
    """Chapter 3 sections on the left, the inputs for the selected section on the right.

    Defining the Template Mesh nests five task rows. The other sections stay one row each.
    """

    def __init__(self, iface) -> None:
        super().__init__(iface.mainWindow())
        self.iface = iface
        self.setWindowTitle("MUT Model Builder: Define model")
        self.resize(960, 880)
        self.setMinimumWidth(860)
        self._syncing = False
        self._escape = _EscapeFilter(self)
        self._wheel = _WheelFilter(self)
        self._section_items: dict[str, QTreeWidgetItem] = {}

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

        self._static_notes = self._notes()
        self.stress_label = _note("")
        self.output_label = _note("")
        self.swf_heads = _note("")

        root = QVBoxLayout(self)
        root.addWidget(self._header())
        splitter = QSplitter()
        self.page_stack = self._make_stack()
        splitter.addWidget(self.tree)
        splitter.addWidget(self.page_stack)
        splitter.setStretchFactor(0, 0)
        splitter.setStretchFactor(1, 1)
        splitter.setSizes([300, 680])
        root.addWidget(splitter, 1)
        root.addLayout(self._footer())
        self.mesh.log.setMaximumHeight(80)
        root.addWidget(self.mesh.progress)
        root.addWidget(self.mesh.log)
        root.addWidget(self.build.progress)
        root.addWidget(self.build.summary)
        self.build.log.setMaximumHeight(160)
        root.addWidget(self.build.log)

        self.tree.currentItemChanged.connect(self._on_section)
        self.tree.itemClicked.connect(self._on_tree_clicked)
        self.tree.setCurrentItem(self.tree.topLevelItem(0))
        self._on_section(self.tree.currentItem(), None)
        self.build.write_proxy = self.write_button
        self.build.climate.currentIndexChanged.connect(self._refresh_climate_notes)
        self.build.initial_heads.currentIndexChanged.connect(self._refresh_heads)
        self._refresh_climate_notes()
        self._refresh_heads()
        self.build.update_buttons()

        # Settings remember the last project.yaml. An empty QGIS project must not open that
        # file. Only the project.yaml beside the current .qgz is loaded, and only on first open.
        beside = FocusAreaDialog.open_project_yaml()
        if beside is not None and beside.is_file():
            self.set_project_path(str(beside), source="header")
        else:
            self.start_fresh()
        for button in self.findChildren(QPushButton):
            button.setAutoDefault(False)
            button.setDefault(False)
        for dialog in (self.focus, self.wells, self.obs, self.streams):
            dialog.show()
        for page in (
            self.wizard.project_page,
            self.wizard.site_page,
            self.wizard.boundary_page,
            self.wizard.data_page,
            self.wizard.sources_page,
            self.wizard.run_page,
        ):
            page.show()
        self._guard_wheels(self)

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

    def _header(self) -> QWidget:
        box = QWidget()
        layout = QVBoxLayout(box)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(
            _flag(
                "Not a Chapter 3 section. The chapter introduction assumes this working folder already exists. "
                "The model name is the folder written under 3_models."
            )
        )
        form = QFormLayout()
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Project files (*.yaml *.yml)")
        self.yaml.fileChanged.connect(lambda path: self.set_project_path(path, source="header"))
        form.addRow("Project file", self.yaml)
        _move_row(self.build.file_form, self.build.mesh, form, "Mesh")
        _move_row(self.build.file_form, self.build.model_name, form, "Model name")
        layout.addLayout(form)
        return box

    def _footer(self) -> QHBoxLayout:
        # The row of buttons is returned; progress and log are added to the dialog directly
        # by the caller via this method's side effect on ``self``.
        row = QHBoxLayout()
        self.write_button = QPushButton("Write MUT project")
        self.write_button.clicked.connect(self.build.build)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self._cancel)
        self.folder_button = QPushButton("Open model folder")
        self.folder_button.clicked.connect(self.build.open_folder)
        self.back_button = QPushButton("Back")
        self.back_button.clicked.connect(lambda: self._step(-1))
        self.next_button = QPushButton("Next")
        self.next_button.clicked.connect(lambda: self._step(1))
        for button in (self.back_button, self.next_button, self.write_button, self.cancel_button, self.folder_button):
            button.setAutoDefault(False)
            button.setDefault(False)
            row.addWidget(button)
        row.addStretch()
        return row

    def _make_stack(self) -> QStackedWidget:
        self.tree = QTreeWidget()
        self.tree.setHeaderHidden(True)
        self.tree.setMinimumWidth(280)
        self.tree.setWordWrap(True)
        self.tree.setUniformRowHeights(False)
        self.tree.setIndentation(16)
        stack = QStackedWidget()
        selectable = Qt.ItemFlag.ItemIsSelectable | Qt.ItemFlag.ItemIsEnabled
        for heading in sections():
            item = QTreeWidgetItem([heading.title])
            item.setData(0, _SECTION_ROLE, heading.id)
            item.setFlags(selectable)
            self.tree.addTopLevelItem(item)
            if heading.id == "template_mesh":
                item.setFlags(Qt.ItemFlag.ItemIsEnabled)
                for task_id, title in _TEMPLATE_TASKS:
                    child = QTreeWidgetItem([title])
                    child.setData(0, _SECTION_ROLE, task_id)
                    child.setFlags(selectable)
                    child.setData(0, _PAGE_ROLE, stack.addWidget(self._template_task_page(task_id)))
                    item.addChild(child)
                item.setExpanded(True)
                self._section_items[heading.id] = item.child(0)
            else:
                item.setData(0, _PAGE_ROLE, stack.addWidget(self._page(heading)))
                self._section_items[heading.id] = item
        self.mesh.progress.hide()
        self.mesh.log.hide()
        self.mesh.progress.setParent(None)
        self.mesh.log.setParent(None)
        self.mesh.setParent(self)
        self.mesh.hide()
        return stack

    def _page(self, heading: Heading) -> QWidget:
        if heading.id == "project_setup":
            inner = self._project_setup_page()
        elif heading.id == "observations":
            inner = self._observations_page()
        else:
            inner = self._generic(heading)
        return self._wrap(inner)

    def _wrap(self, inner: QWidget) -> QScrollArea:
        scroll = QScrollArea()
        scroll.setWidgetResizable(True)
        scroll.setWidget(inner)
        return scroll

    def _project_setup_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.addWidget(self.wizard.project_page)
        layout.addStretch()
        return page

    def _template_task_page(self, task_id: str) -> QScrollArea:
        page = QWidget()
        layout = QVBoxLayout(page)
        mesh = self.mesh
        if task_id == "template_boundary":
            layout.addWidget(
                _flag(
                    "Not a Chapter 3 instruction. Latitude, longitude, and the regional half-width only place the boundary."
                )
            )
            _adopt(layout, self.wizard.site_page)
            layout.addWidget(
                _flag(
                    "Not a Chapter 3 instruction. The guide loads a Grid Builder mesh (2d mesh from gb) or builds one "
                    "from a boundary file. These tools draw that boundary."
                )
            )
            _adopt(layout, self.wizard.boundary_page)
        elif task_id == "template_mesh_build":
            layout.addWidget(
                _flag("Not a Chapter 3 instruction. The mesh builder writes the Grid Builder files.")
            )
            _adopt(layout, mesh.intro)
            host = QWidget()
            form = QFormLayout(host)
            form.setContentsMargins(0, 0, 0, 0)
            _move_row(mesh.file_form, mesh.name, form, "Mesh name")
            layout.addWidget(host)
            _adopt(layout, mesh.sizes_box)
            _adopt(layout, mesh.summary)
            row = QHBoxLayout()
            for button in (mesh.build_button, mesh.cancel_button, mesh.folder_button):
                button.hide()
                button.setParent(None)
                row.addWidget(button)
                button.show()
            row.addStretch()
            layout.addLayout(row)
        elif task_id == "template_rivers":
            _adopt(layout, mesh.streams_box)
        elif task_id == "template_lakes":
            _adopt(layout, mesh.lakes_box)
            _adopt(layout, mesh.dams_box)
        elif task_id == "template_smooth":
            _adopt(layout, mesh.smooth_box)
        layout.addStretch()
        return self._wrap(page)

    def _observations_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.addWidget(self.obs)
        form = QFormLayout()
        _move_row(self.build.lake_form, self.build.lake_level_obs, form)
        layout.addLayout(form)
        layout.addWidget(
            _note(
                "Lake levels: one SWF observation point at the deepest bathymetry cell of each named lake, "
                "up to 50, largest by area."
            )
        )
        layout.addStretch()
        return page

    def _generic(self, heading: Heading) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        intro = self._static_notes.get(heading.id)
        if intro and not children(heading.id):
            layout.addWidget(self._labeled(heading, intro))
        elif intro:
            layout.addWidget(_note(intro) if heading.id not in _FLAG_IDS else _flag(intro))
        kids = children(heading.id)
        index = 0
        while index < len(kids):
            child = kids[index]
            following = []
            cursor = index + 1
            if child.level == 2:
                while cursor < len(kids) and kids[cursor].level == 3:
                    following.append(kids[cursor])
                    cursor += 1
            if following:
                layout.addWidget(QLabel(f"<b>{child.title}</b>"))
                child_note = self._static_notes.get(child.id)
                if child_note:
                    layout.addWidget(_flag(child_note) if child.id in _FLAG_IDS else _note(child_note))
                extra = self._controls(child.id)
                if extra is not None:
                    layout.addWidget(extra)
                for sub in following:
                    layout.addWidget(self._group(sub))
                index = cursor
            else:
                layout.addWidget(self._group(child))
                index += 1
        layout.addStretch()
        return page

    def _group(self, heading: Heading) -> QGroupBox:
        box = QGroupBox(heading.title)
        layout = QVBoxLayout(box)
        text = self._static_notes.get(heading.id, "")
        if heading.id == "swf_initial":
            layout.addWidget(self.swf_heads)
        elif text:
            layout.addWidget(_flag(text) if heading.id in _FLAG_IDS else _note(text))
        extra = self._controls(heading.id)
        if extra is not None:
            layout.addWidget(extra)
        return box

    def _labeled(self, heading: Heading, text: str) -> QGroupBox:
        box = QGroupBox(heading.title)
        layout = QVBoxLayout(box)
        label = self.stress_label if heading.id == "stress" else self.output_label if heading.id == "output" else _note(text)
        if heading.id in ("stress", "output"):
            layout.addWidget(label)
        else:
            layout.addWidget(_flag(text) if heading.id in _FLAG_IDS else _note(text))
        return box

    def _controls(self, heading_id: str) -> QWidget | None:
        builder = {
            "gwf_top": self._gwf_top_controls,
            "gwf_initial": self._moved_form,
            "swf_generate": self._swf_generate_controls,
            "cln_generate": self._cln_generate_controls,
            "bc_drains_swf": self._drains_controls,
            "bc_wells_cln": self._well_rate_controls,
            "bc_rch": self._recharge_controls,
        }.get(heading_id)
        if builder is None:
            return None
        if heading_id == "gwf_initial":
            return self._moved_form(self.build.initial_heads, self.build.restart_source, self.build.restart_source_label)
        return builder()

    def _moved_form(self, *widgets: QWidget) -> QWidget:
        host = QWidget()
        form = QFormLayout(host)
        for widget in widgets:
            if widget is self.build.restart_source_label:
                continue
            _move_row(self.build.file_form, widget, form)
        return host

    def _gwf_top_controls(self) -> QWidget:
        host = QWidget()
        layout = QVBoxLayout(host)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(self.wizard.data_page)
        layout.addWidget(self.wizard.sources_page)
        layout.addWidget(self.wizard.run_page)
        layout.addWidget(
            _flag(
                "Not a Chapter 3 instruction. A focus area adds a finer ground surface inside the regional model."
            )
        )
        layout.addWidget(self.focus)
        return host

    def _swf_generate_controls(self) -> QWidget:
        host = QWidget()
        layout = QVBoxLayout(host)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(
            _note(
                "The template mesh is shared by SWF and GWF (coincident). "
                "This does not write a separate swf mesh from gb."
            )
        )
        form = QFormLayout()
        _move_row(self.build.file_form, self.build.include_swf, form)
        _move_row(self.build.file_form, self.build.include_nchos, form)
        layout.addLayout(form)
        return host

    def _cln_generate_controls(self) -> QWidget:
        host = QWidget()
        layout = QVBoxLayout(host)
        layout.setContentsMargins(0, 0, 0, 0)
        form = QFormLayout()
        _move_row(self.build.file_form, self.build.include_cln, form)
        layout.addLayout(form)
        layout.addWidget(self.streams)
        layout.addWidget(self.wells)
        return host

    def _drains_controls(self) -> QWidget:
        host = QWidget()
        form = QFormLayout(host)
        _move_row(self.build.fcs_form, self.build.flow_control, form)
        return host

    def _well_rate_controls(self) -> QWidget:
        host = QWidget()
        form = QFormLayout(host)
        _move_row(self.wells.file_form, self.wells.rate, form)
        _move_row(self.wells.file_form, self.wells.rate_field, form)
        return host

    def _recharge_controls(self) -> QWidget:
        host = QWidget()
        form = QFormLayout(host)
        _move_row(self.build.file_form, self.build.climate, form)
        _move_row(self.build.file_form, self.build.recharge, form)
        _move_row(self.build.file_form, self.build.gauge_note, form)
        return host

    def _notes(self) -> dict[str, str]:
        return {
            "gwf": "A GWF domain is always written.",
            "gwf_generate": "The groups below set the top, the layers, the materials, and the initial heads.",
            "gwf_top": (
                "Not a Chapter 3 instruction. The scan, the downloads, and Run produce ground_top.tif. "
                "Write MUT project samples it to GroundElevation.list (elevation from list file)."
            ),
            "gwf_layers": (
                f"Fixed default. Surficial: {SURFICIAL_SUBLAYERS} log-proportional sublayers. "
                f"Bedrock: {BEDROCK_SUBLAYERS} uniform sublayers, "
                f"base = minimum surficial base − {BEDROCK_EXTENSION_M:g} m. "
                "There is no layer editor. Minimum surficial thickness is set with the surface options above."
            ),
            "gwf_connections": "Not set by this plugin.",
            "gwf_materials": (
                f"Fixed default. Surficial material {DEFAULT_GWF_MATERIAL} (Borden sand) and "
                f"bedrock material {DEFAULT_GWF_BEDROCK_MATERIAL} (fractured crystalline rock). "
                "There is no material editor."
            ),
            "gwf_zones": "Not set by this plugin. Zones follow the layers (surficial, then bedrock).",
            "gwf_initial": (
                "Not separate instructions. One choice writes GWF and, when SWF is included, SWF. "
                "Starting heads from another run also writes CLN when that domain is in the source."
            ),
            "swf_connections": "Not set by this plugin.",
            "swf_materials": (
                f"Fixed default. SWF material {DEFAULT_SWF_MATERIAL} (Grass). There is no material editor."
            ),
            "cln_connections": "Not set by this plugin.",
            "cln_materials": (
                f"Fixed default. CLN material {DEFAULT_CLN_MATERIAL} "
                f"(rectangular channel, {CLN_CHANNEL_WIDTH_M:g} m by 1 m). There is no material editor."
            ),
            "cln_cross_section": "Not set by this plugin. There is no tabular cross-section editor.",
            "cln_initial": (
                "Fixed default. Hydro and surface initial heads do not write a CLN depth. "
                "Starting heads from another run copies CLN heads when the source has that domain."
            ),
            "bc_head": "Not set by this plugin.",
            "bc_head_gwf": "Not set by this plugin.",
            "bc_head_swf": "Not set by this plugin.",
            "bc_head_cln": "Not set by this plugin.",
            "bc_drains_gwf": "Not set by this plugin.",
            "bc_wells_gwf": "Not set by this plugin.",
            "bc_wells_swf": "Not set by this plugin. CLN well rates are the group below.",
            "bc_rch": (
                "Not separate instructions. This one choice covers constant-rate recharge, evapotranspiration, "
                "transient recharge, and general spatio-temporal recharge."
            ),
            "bc_evt": "Fixed default. Chosen by Climate Condition under Constant-rate recharge. There is no separate editor.",
            "bc_rts": "Fixed default. Chosen by Climate Condition under Constant-rate recharge. There is no separate editor.",
            "bc_gstr": "Fixed default. Chosen by Climate Condition under Constant-rate recharge. There is no separate editor.",
            "bc_critical": "Fixed default. There is no separate switch.",
            "bc_critical_swf": (
                "Fixed default. When SWF has ranked streams, Write MUT project puts critical depth on the "
                "level-1 outlet (.nchos.Outlet)."
            ),
            "inactive": "Not set by this plugin. It does not write flag chosen cells inactive.",
            "stress": (
                "Fixed default. There is no type, duration, or ATS editor. "
                "The stress period follows Climate Condition under Boundary Conditions."
            ),
            "output": "Fixed default. There is no output-time editor. Times follow Climate Condition.",
            "solver": (
                f"Fixed default. sms database SMS.csv, sms parameter set number {DEFAULT_SMS_SET}. "
                "There is no solver editor."
            ),
            "visualize": (
                "Write MUT project writes _build.mut and _post.mut. "
                "This plugin does not run mut.exe or Tecplot. Open model folder shows the files after a write."
            ),
            "visualize_gwf": "Not set by this plugin. Tecplot frames for this domain are not opened here.",
            "visualize_swf": "Not set by this plugin. Tecplot frames for this domain are not opened here.",
            "visualize_cln": "Not set by this plugin. Tecplot frames for this domain are not opened here.",
        }

    def _selectable_items(self) -> list[QTreeWidgetItem]:
        items: list[QTreeWidgetItem] = []

        def walk(item: QTreeWidgetItem) -> None:
            if item.data(0, _PAGE_ROLE) is not None:
                items.append(item)
            for index in range(item.childCount()):
                walk(item.child(index))

        for index in range(self.tree.topLevelItemCount()):
            walk(self.tree.topLevelItem(index))
        return items

    def _on_tree_clicked(self, item: QTreeWidgetItem, _column: int) -> None:
        if item.data(0, _PAGE_ROLE) is None and item.childCount():
            self.tree.setCurrentItem(item.child(0))

    def _on_section(self, current: QTreeWidgetItem | None, _previous: QTreeWidgetItem | None = None) -> None:
        if current is None:
            return
        page = current.data(0, _PAGE_ROLE)
        if page is None:
            if current.childCount():
                self.tree.setCurrentItem(current.child(0))
            return
        self.page_stack.setCurrentIndex(int(page))
        section_id = current.data(0, _SECTION_ROLE)
        active = section_id in _MESH_ACTIVITY
        self.mesh.progress.setVisible(active)
        self.mesh.log.setVisible(active)
        items = self._selectable_items()
        try:
            index = items.index(current)
        except ValueError:
            return
        self.back_button.setEnabled(index > 0)
        self.next_button.setEnabled(index < len(items) - 1)
        if section_id == "gwf":
            self._refresh_run_summary()

    def _step(self, delta: int) -> None:
        items = self._selectable_items()
        current = self.tree.currentItem()
        if current not in items:
            return
        index = items.index(current) + delta
        if 0 <= index < len(items):
            self.tree.setCurrentItem(items[index])

    def show_section(self, section_id: str) -> None:
        item = self._section_items.get(section_id)
        if item is None:
            return
        self.tree.setCurrentItem(item)
        self.tree.scrollToItem(item)
        page_index = item.data(0, _PAGE_ROLE)
        if page_index is None:
            return
        page = self.page_stack.widget(int(page_index))
        if isinstance(page, QScrollArea):
            page.verticalScrollBar().setValue(0)

    def start_fresh(self) -> None:
        """Drop any remembered project so a new model asks for name, description, and location."""
        self._syncing = True
        try:
            self.yaml.blockSignals(True)
            self.yaml.setFilePath("")
            self.yaml.blockSignals(False)
            for dialog in (self.mesh, self.focus, self.wells, self.obs, self.streams, self.build):
                dialog.yaml.blockSignals(True)
                dialog.yaml.setFilePath("")
                dialog.yaml.blockSignals(False)
                dialog.load_project("")
            wizard = self.wizard
            wizard.loaded = None
            project = wizard.project_page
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
            wizard.update_rubber_bands()
        finally:
            self._syncing = False
        self.show_section("project_setup")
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

    def _refresh_heads(self) -> None:
        self.swf_heads.setText(
            "Same choice as Groundwater Flow, Initial Conditions: "
            f"{self.build.initial_heads.currentText()}."
        )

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
            if source != "header" and self.yaml.filePath() != path:
                self.yaml.blockSignals(True)
                self.yaml.setFilePath(path)
                self.yaml.blockSignals(False)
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
        if not busy:
            self.close()

    def _remember_output_folder(self) -> None:
        page = self.wizard.project_page
        suggest_unsaved_project_save(page.output.filePath(), page.name.text(), create=True)

    def hideEvent(self, event) -> None:  # noqa: N802
        self._remember_output_folder()
        super().hideEvent(event)

    def closeEvent(self, event) -> None:  # noqa: N802
        self._remember_output_folder()
        for part in (self.mesh, self.focus, self.build):
            persist = getattr(part, "persist_settings", None)
            if persist is not None:
                persist()
        for part in (self.wizard, self.mesh, self.focus, self.wells, self.obs, self.streams, self.build):
            cleanup = getattr(part, "cleanup", None)
            if cleanup is not None:
                cleanup()
        super().closeEvent(event)
