"""Define Cartesian model: one page per grid input, graded rows on their own pages."""

from __future__ import annotations

from pathlib import Path

from qgis.core import (
    QgsCoordinateReferenceSystem,
    QgsFeature,
    QgsGeometry,
    QgsPointXY,
    QgsProject,
    QgsRectangle,
    QgsVectorLayer,
)
from qgis.gui import QgsFileWidget, QgsMapToolExtent
from qgis.PyQt.QtCore import QEvent, QObject, Qt, QUrl
from qgis.PyQt.QtGui import QDesktopServices
from qgis.PyQt.QtWidgets import (
    QAbstractSpinBox,
    QButtonGroup,
    QComboBox,
    QDialog,
    QDoubleSpinBox,
    QFormLayout,
    QHBoxLayout,
    QLabel,
    QLineEdit,
    QPlainTextEdit,
    QPushButton,
    QRadioButton,
    QScrollArea,
    QSpinBox,
    QSplitter,
    QStackedWidget,
    QTableWidget,
    QTreeWidget,
    QTreeWidgetItem,
    QVBoxLayout,
    QWidget,
)

from ..core.grid import coordinates, model_directory, write_model
from ..core.project import LENGTH_UNITS, CartesianProject, GradeRow, GridError

_PAGE_ROLE = Qt.ItemDataRole.UserRole
_SECTION_ROLE = Qt.ItemDataRole.UserRole + 1
_GRID_IDS = {0: "uniform", 1: "variable", 2: "graded"}
_GRID_LABEL = {
    "uniform": "uniform rectangles",
    "variable": "variable rectangles",
    "graded": "graded rectangles",
}
_GRADE_HEADERS = ["From", "To", "Start size", "Stretch", "Max size"]


def _note(text: str) -> QLabel:
    label = QLabel(text)
    label.setWordWrap(True)
    return label


def _flag(text: str) -> QLabel:
    label = _note(text)
    label.setStyleSheet("QLabel { background: #fff4d6; border: 1px solid #e0c36a; padding: 4px; }")
    return label


def _spin(value: float, minimum: float = -1.0e9, maximum: float = 1.0e9) -> QDoubleSpinBox:
    box = QDoubleSpinBox()
    box.setRange(minimum, maximum)
    box.setDecimals(6)
    box.setValue(value)
    box.setFocusPolicy(Qt.FocusPolicy.StrongFocus)
    return box


class _WheelFilter(QObject):
    """A combo or spin box changes on the wheel only after it has been clicked."""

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


class CartesianModelDialog(QDialog):
    """Project, uniform, variable, and graded rectangle inputs.

    Graded rectangles opens into Extents, X grades, and Y grades.
    """

    def __init__(self, iface) -> None:
        super().__init__(iface.mainWindow())
        self.iface = iface
        self.setWindowTitle("MUT Cartesian Model")
        self.resize(980, 760)
        self.setMinimumWidth(860)
        self._syncing = False
        self._wheel = _WheelFilter(self)
        self._section_items: dict[str, QTreeWidgetItem] = {}
        self.preview_id = ""
        self.extent_tool: QgsMapToolExtent | None = None
        self._previous_tool = None
        self._draw_target = "uniform"

        root = QVBoxLayout(self)
        root.addWidget(self._header())
        splitter = QSplitter()
        self.page_stack = self._make_stack()
        splitter.addWidget(self.tree)
        splitter.addWidget(self.page_stack)
        splitter.setStretchFactor(0, 0)
        splitter.setStretchFactor(1, 1)
        splitter.setSizes([280, 680])
        root.addWidget(splitter, 1)
        root.addLayout(self._footer())
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        self.log.setMaximumHeight(140)
        root.addWidget(self.log)

        self.tree.currentItemChanged.connect(self._on_section)
        self.tree.itemClicked.connect(self._on_tree_clicked)
        self.tree.setCurrentItem(self.tree.topLevelItem(0))
        self._guard_wheels(self)
        self._load_beside_project()

    def _guard_wheels(self, root: QWidget) -> None:
        if not isinstance(root, QWidget):
            return
        for widget in (root, *root.findChildren(QWidget)):
            if widget.property("_mut_wheel_guard"):
                continue
            widget.setProperty("_mut_wheel_guard", True)
            widget.installEventFilter(self._wheel)
            if isinstance(widget, (QComboBox, QAbstractSpinBox)):
                widget.setFocusPolicy(Qt.FocusPolicy.StrongFocus)

    def _header(self) -> QWidget:
        box = QWidget()
        layout = QVBoxLayout(box)
        layout.setContentsMargins(0, 0, 0, 0)
        form = QFormLayout()
        self.yaml = QgsFileWidget()
        self.yaml.setFilter("Cartesian project (*.yaml *.yml)")
        self.yaml.fileChanged.connect(self._on_yaml)
        form.addRow("Project file", self.yaml)
        self.model_name = QLineEdit()
        self.model_name.setPlaceholderText("Folder written under 3_models")
        form.addRow("Model name", self.model_name)
        layout.addLayout(form)
        return box

    def _footer(self) -> QHBoxLayout:
        row = QHBoxLayout()
        self.back_button = QPushButton("Back")
        self.next_button = QPushButton("Next")
        self.show_button = QPushButton("Show grid")
        self.write_button = QPushButton("Write MUT project")
        self.cancel_button = QPushButton("Cancel")
        self.folder_button = QPushButton("Open model folder")
        self.back_button.clicked.connect(lambda: self._step(-1))
        self.next_button.clicked.connect(lambda: self._step(1))
        self.show_button.clicked.connect(self._show_grid)
        self.write_button.clicked.connect(self._write)
        self.cancel_button.clicked.connect(self.close)
        self.folder_button.clicked.connect(self._open_folder)
        for button in (
            self.back_button,
            self.next_button,
            self.show_button,
            self.write_button,
            self.cancel_button,
            self.folder_button,
        ):
            button.setAutoDefault(False)
            button.setDefault(False)
            row.addWidget(button)
        row.addStretch()
        return row

    def _make_stack(self) -> QStackedWidget:
        self.tree = QTreeWidget()
        self.tree.setHeaderHidden(True)
        self.tree.setMinimumWidth(240)
        self.tree.setIndentation(16)
        stack = QStackedWidget()
        selectable = Qt.ItemFlag.ItemIsSelectable | Qt.ItemFlag.ItemIsEnabled
        self.grid_group = QButtonGroup(self)
        self.grid_group.setExclusive(True)

        pages = [
            ("project", "Project", self._project_page()),
            ("uniform", "Uniform rectangles", self._uniform_page()),
            ("variable", "Variable rectangles", self._variable_page()),
        ]
        for section_id, title, page in pages:
            item = QTreeWidgetItem([title])
            item.setFlags(selectable)
            item.setData(0, _SECTION_ROLE, section_id)
            item.setData(0, _PAGE_ROLE, stack.addWidget(self._wrap(page)))
            self.tree.addTopLevelItem(item)
            self._section_items[section_id] = item

        graded = QTreeWidgetItem(["Graded rectangles"])
        graded.setFlags(Qt.ItemFlag.ItemIsEnabled)
        graded.setData(0, _SECTION_ROLE, "graded")
        self.tree.addTopLevelItem(graded)
        self._section_items["graded"] = graded
        for section_id, title, page in (
            ("extents", "Extents", self._extents_page()),
            ("x_grades", "X grades", self._grades_page("X")),
            ("y_grades", "Y grades", self._grades_page("Y")),
        ):
            child = QTreeWidgetItem([title])
            child.setFlags(selectable)
            child.setData(0, _SECTION_ROLE, section_id)
            child.setData(0, _PAGE_ROLE, stack.addWidget(self._wrap(page)))
            graded.addChild(child)
            self._section_items[section_id] = child
        graded.setExpanded(True)
        self.uniform_choice.setChecked(True)
        return stack

    def _wrap(self, page: QWidget) -> QScrollArea:
        area = QScrollArea()
        area.setWidgetResizable(True)
        area.setWidget(page)
        return area

    def _project_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.addWidget(
            _flag(
                "Coordinates are model X and Y. Negative values are allowed. "
                "This plugin does not use a map projection, watershed, or DEM."
            )
        )
        form = QFormLayout()
        self.output = QgsFileWidget()
        self.output.setStorageMode(QgsFileWidget.StorageMode.GetDirectory)
        form.addRow("Output folder", self.output)
        self.length_units = QComboBox()
        self.length_units.addItems(list(LENGTH_UNITS))
        self.length_units.setFocusPolicy(Qt.FocusPolicy.StrongFocus)
        form.addRow("Length units", self.length_units)
        layout.addLayout(form)
        clear = QPushButton("Set project to local Cartesian (no CRS)")
        clear.clicked.connect(self._local_crs)
        clear.setAutoDefault(False)
        layout.addWidget(clear)
        layout.addWidget(
            _note(
                "Write MUT project writes 3_models/<name>/_build.mut for the grid marked "
                "Write this grid. The build stops at the template mesh."
            )
        )
        layout.addStretch()
        return page

    def _choice(self, group_id: int) -> QRadioButton:
        button = QRadioButton("Write this grid")
        self.grid_group.addButton(button, group_id)
        if group_id == 0:
            self.uniform_choice = button
        elif group_id == 1:
            self.variable_choice = button
        else:
            self.graded_choice = button
        return button

    def _uniform_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.addWidget(self._choice(0))
        layout.addWidget(
            _note(
                "Nodes run from the origin through origin + length. "
                "The origin may be negative. Length must be positive."
            )
        )
        form = QFormLayout()
        self.x_length = _spin(100.0, minimum=0.0)
        self.x_count = QSpinBox()
        self.x_count.setRange(1, 1_000_000)
        self.x_count.setValue(10)
        self.x_origin = _spin(-50.0)
        self.y_length = _spin(100.0, minimum=0.0)
        self.y_count = QSpinBox()
        self.y_count.setRange(1, 1_000_000)
        self.y_count.setValue(10)
        self.y_origin = _spin(-50.0)
        for box in (self.x_count, self.y_count):
            box.setFocusPolicy(Qt.FocusPolicy.StrongFocus)
        form.addRow("X length", self.x_length)
        form.addRow("X rectangle count", self.x_count)
        form.addRow("X origin", self.x_origin)
        form.addRow("Y length", self.y_length)
        form.addRow("Y rectangle count", self.y_count)
        form.addRow("Y origin", self.y_origin)
        layout.addLayout(form)
        draw = QPushButton("Draw rectangle on the map")
        draw.clicked.connect(lambda: self._draw("uniform"))
        draw.setAutoDefault(False)
        layout.addWidget(draw)
        layout.addStretch()
        return page

    def _variable_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.addWidget(self._choice(1))
        layout.addWidget(
            _note(
                "Enter node coordinates, separated by commas or spaces. "
                "The list must be strictly increasing. The count written to MUT is the number of values."
            )
        )
        layout.addWidget(QLabel("X coordinates"))
        self.x_coordinates = QPlainTextEdit("-50, 0, 50")
        self.x_coordinates.setMaximumHeight(80)
        layout.addWidget(self.x_coordinates)
        layout.addWidget(QLabel("Y coordinates"))
        self.y_coordinates = QPlainTextEdit("-50, 0, 50")
        self.y_coordinates.setMaximumHeight(80)
        layout.addWidget(self.y_coordinates)
        layout.addStretch()
        return page

    def _extents_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.addWidget(self._choice(2))
        layout.addWidget(
            _note(
                "Extents are always included. X grades and Y grades add stations. "
                "Points closer than 0.0001 are merged, and both axes are then sorted so they increase."
            )
        )
        form = QFormLayout()
        self.xmin = _spin(-50.0)
        self.xmax = _spin(50.0)
        self.ymin = _spin(-50.0)
        self.ymax = _spin(50.0)
        form.addRow("X minimum", self.xmin)
        form.addRow("X maximum", self.xmax)
        form.addRow("Y minimum", self.ymin)
        form.addRow("Y maximum", self.ymax)
        layout.addLayout(form)
        draw = QPushButton("Draw rectangle on the map")
        draw.clicked.connect(lambda: self._draw("extents"))
        draw.setAutoDefault(False)
        layout.addWidget(draw)
        layout.addStretch()
        return page

    def _grades_page(self, axis: str) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.addWidget(
            _note(
                f"{axis} grade rows are part of the graded grid. "
                "Each row walks from the first station toward the second. "
                "The first step is the start size. Later steps multiply by the stretch factor, "
                "up to the max size. A station that would pass the end is not added. "
                "Show grid draws these rows with the extents. "
                "Write this grid on Extents is what Write MUT project uses."
            )
        )
        table = QTableWidget(0, 5)
        table.setHorizontalHeaderLabels(_GRADE_HEADERS)
        table.setSelectionBehavior(QTableWidget.SelectionBehavior.SelectRows)
        table.horizontalHeader().setStretchLastSection(True)
        table.setMinimumHeight(180)
        if axis == "X":
            self.x_grades = table
        else:
            self.y_grades = table
        self._add_grade(table, GradeRow())
        layout.addWidget(table)
        buttons = QHBoxLayout()
        add = QPushButton("Add row")
        remove = QPushButton("Remove row")
        add.clicked.connect(lambda: self._add_grade(table, GradeRow()))
        remove.clicked.connect(lambda: self._remove_grade(table))
        for button in (add, remove):
            button.setAutoDefault(False)
            buttons.addWidget(button)
        buttons.addStretch()
        layout.addLayout(buttons)
        return page

    def _add_grade(self, table: QTableWidget, row: GradeRow) -> None:
        index = table.rowCount()
        table.insertRow(index)
        values = row.as_tuple()
        minimums = (-1.0e9, -1.0e9, 1.0e-9, 1.0e-6, 1.0e-9)
        for column, (value, minimum) in enumerate(zip(values, minimums)):
            table.setCellWidget(index, column, _spin(value, minimum=minimum))
        self._guard_wheels(table)

    def _remove_grade(self, table: QTableWidget) -> None:
        rows = sorted({item.row() for item in table.selectedIndexes()}, reverse=True)
        if not rows and table.rowCount():
            rows = [table.rowCount() - 1]
        for row in rows:
            table.removeRow(row)

    def _read_grades(self, table: QTableWidget) -> list[GradeRow]:
        rows: list[GradeRow] = []
        for row in range(table.rowCount()):
            values = []
            for column in range(5):
                widget = table.cellWidget(row, column)
                values.append(float(widget.value()) if isinstance(widget, QDoubleSpinBox) else 0.0)
            rows.append(GradeRow(*values))
        return rows

    def _fill_grades(self, table: QTableWidget, rows: list[GradeRow]) -> None:
        table.setRowCount(0)
        for row in rows:
            self._add_grade(table, row)

    def collect(self) -> CartesianProject:
        grid = _GRID_IDS.get(self.grid_group.checkedId(), "uniform")
        return CartesianProject(
            name=self.model_name.text(),
            output_folder=self.output.filePath(),
            length_units=self.length_units.currentText(),
            grid=grid,
            x_length=self.x_length.value(),
            x_count=self.x_count.value(),
            x_origin=self.x_origin.value(),
            y_length=self.y_length.value(),
            y_count=self.y_count.value(),
            y_origin=self.y_origin.value(),
            x_coordinates=self.x_coordinates.toPlainText(),
            y_coordinates=self.y_coordinates.toPlainText(),
            xmin=self.xmin.value(),
            xmax=self.xmax.value(),
            ymin=self.ymin.value(),
            ymax=self.ymax.value(),
            x_grades=self._read_grades(self.x_grades),
            y_grades=self._read_grades(self.y_grades),
        )

    def apply(self, project: CartesianProject) -> None:
        self.model_name.setText(project.name)
        self.output.setFilePath(project.output_folder)
        index = self.length_units.findText(project.length_units)
        if index >= 0:
            self.length_units.setCurrentIndex(index)
        selected = self.uniform_choice
        for key, name in _GRID_IDS.items():
            if name == project.grid:
                selected = {0: self.uniform_choice, 1: self.variable_choice, 2: self.graded_choice}[key]
                break
        selected.setChecked(True)
        self.x_length.setValue(project.x_length)
        self.x_count.setValue(project.x_count)
        self.x_origin.setValue(project.x_origin)
        self.y_length.setValue(project.y_length)
        self.y_count.setValue(project.y_count)
        self.y_origin.setValue(project.y_origin)
        self.x_coordinates.setPlainText(project.x_coordinates)
        self.y_coordinates.setPlainText(project.y_coordinates)
        self.xmin.setValue(project.xmin)
        self.xmax.setValue(project.xmax)
        self.ymin.setValue(project.ymin)
        self.ymax.setValue(project.ymax)
        self._fill_grades(self.x_grades, project.x_grades)
        self._fill_grades(self.y_grades, project.y_grades)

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
        items = self._selectable_items()
        try:
            index = items.index(current)
        except ValueError:
            return
        self.back_button.setEnabled(index > 0)
        self.next_button.setEnabled(index < len(items) - 1)

    def _step(self, delta: int) -> None:
        items = self._selectable_items()
        current = self.tree.currentItem()
        if current not in items:
            return
        index = items.index(current) + delta
        if 0 <= index < len(items):
            self.tree.setCurrentItem(items[index])

    def _log(self, text: str) -> None:
        self.log.appendPlainText(text)

    def _local_crs(self) -> None:
        QgsProject.instance().setCrs(QgsCoordinateReferenceSystem())
        self._log("Project CRS cleared. The canvas uses model X and Y, including negative coordinates.")

    def _draw(self, target: str) -> None:
        canvas = self.iface.mapCanvas()
        if self.extent_tool is None:
            self.extent_tool = QgsMapToolExtent(canvas)
            self.extent_tool.extentChanged.connect(self._extent_drawn)
        self._draw_target = target
        current = canvas.mapTool()
        if current is not self.extent_tool:
            self._previous_tool = current
        canvas.setMapTool(self.extent_tool)
        self._log("Click and drag a rectangle on the map.")

    def _extent_drawn(self, rect: QgsRectangle) -> None:
        canvas = self.iface.mapCanvas()
        if self._previous_tool is not None:
            canvas.setMapTool(self._previous_tool)
        elif self.extent_tool is not None:
            canvas.unsetMapTool(self.extent_tool)
        if self.extent_tool is not None:
            self.extent_tool.clearRubberBand()
        if rect.isEmpty():
            self._log("The rectangle was empty.")
            return
        xmin, xmax = rect.xMinimum(), rect.xMaximum()
        ymin, ymax = rect.yMinimum(), rect.yMaximum()
        if self._draw_target == "uniform":
            self.x_origin.setValue(xmin)
            self.x_length.setValue(max(xmax - xmin, 0.0))
            self.y_origin.setValue(ymin)
            self.y_length.setValue(max(ymax - ymin, 0.0))
        else:
            self.xmin.setValue(xmin)
            self.xmax.setValue(xmax)
            self.ymin.setValue(ymin)
            self.ymax.setValue(ymax)
        self._log(f"Rectangle X {xmin} to {xmax}, Y {ymin} to {ymax}.")
        self.raise_()

    def _page_grid(self) -> str | None:
        """Grid drawn for the page on screen. The Project page follows Write this grid."""
        current = self.tree.currentItem()
        if current is None:
            return None
        section = current.data(0, _SECTION_ROLE)
        if section in ("uniform", "variable"):
            return section
        if section in ("graded", "extents", "x_grades", "y_grades"):
            return "graded"
        return None

    def _show_grid(self) -> None:
        project = self.collect()
        shown = self._page_grid()
        if shown is None:
            shown = project.grid
        else:
            project.grid = shown
        try:
            xs, ys = coordinates(project)
        except GridError as exc:
            self._log(str(exc))
            return
        self._replace_layer(xs, ys)
        written = _GRID_IDS.get(self.grid_group.checkedId(), "uniform")
        if shown != written:
            self._log(
                f"This preview is {_GRID_LABEL[shown]}. "
                f"Write this grid is still {_GRID_LABEL[written]}."
            )
        crs = QgsProject.instance().crs()
        if crs.isValid():
            self._log(
                "The QGIS project still has a map CRS. "
                "Use Set project to local Cartesian so these coordinates stay model X and Y."
            )

    def _replace_layer(self, xs: list[float], ys: list[float]) -> None:
        qproject = QgsProject.instance()
        if self.preview_id:
            existing = qproject.mapLayer(self.preview_id)
            if existing is not None:
                qproject.removeMapLayer(existing)
            self.preview_id = ""
        layer = QgsVectorLayer(
            "Polygon?field=column:integer&field=row:integer",
            "Cartesian grid",
            "memory",
        )
        if not layer.isValid():
            self._log("Could not create the Cartesian grid layer.")
            return
        layer.setCrs(QgsCoordinateReferenceSystem())
        provider = layer.dataProvider()
        features: list[QgsFeature] = []
        for row in range(len(ys) - 1):
            for column in range(len(xs) - 1):
                ring = [
                    QgsPointXY(xs[column], ys[row]),
                    QgsPointXY(xs[column + 1], ys[row]),
                    QgsPointXY(xs[column + 1], ys[row + 1]),
                    QgsPointXY(xs[column], ys[row + 1]),
                    QgsPointXY(xs[column], ys[row]),
                ]
                feature = QgsFeature(layer.fields())
                feature.setAttributes([column + 1, row + 1])
                feature.setGeometry(QgsGeometry.fromPolygonXY([ring]))
                features.append(feature)
        provider.addFeatures(features)
        layer.updateExtents()
        qproject.addMapLayer(layer)
        self.preview_id = layer.id()
        canvas = self.iface.mapCanvas()
        canvas.setExtent(layer.extent())
        canvas.refresh()
        self._log(f"Showed {len(features)} rectangles ({len(xs)} by {len(ys)} nodes).")

    def _write(self) -> None:
        project = self.collect()
        yaml_path = Path(self.yaml.filePath()) if self.yaml.filePath().strip() else None
        try:
            folder = write_model(project, yaml_path)
            xs, ys = coordinates(project)
        except GridError as exc:
            self._log(str(exc))
            return
        except OSError as exc:
            self._log(str(exc))
            return
        dest = yaml_path or project.yaml_path()
        self._syncing = True
        try:
            self.yaml.setFilePath(str(dest))
        finally:
            self._syncing = False
        self._log(f"Wrote {folder / '_build.mut'}")
        self._log(f"Wrote {folder / '_post.mut'}")
        self._log(f"{len(xs) - 1} by {len(ys) - 1} rectangles ({len(xs)} by {len(ys)} nodes).")
        self._log("This build stops at the template mesh. Run mut on _build.mut. No GWF domain is generated.")

    def _open_folder(self) -> None:
        project = self.collect()
        try:
            folder = model_directory(project)
        except GridError as exc:
            self._log(str(exc))
            return
        if not folder.is_dir():
            folder = Path(project.output_folder)
        if not folder.is_dir():
            self._log("The output folder does not exist yet.")
            return
        QDesktopServices.openUrl(QUrl.fromLocalFile(str(folder)))

    def _on_yaml(self, path: str) -> None:
        if self._syncing or not path:
            return
        file = Path(path)
        if not file.is_file():
            return
        try:
            project = CartesianProject.load(file)
        except (OSError, GridError, KeyError, TypeError, ValueError) as exc:
            self._log(f"Could not read {file}: {exc}")
            return
        self._syncing = True
        try:
            self.apply(project)
        finally:
            self._syncing = False
        self._log(f"Loaded {file}")

    def _load_beside_project(self) -> None:
        qgis_path = QgsProject.instance().fileName()
        if not qgis_path:
            return
        beside = Path(qgis_path).with_name("cartesian.yaml")
        if not beside.is_file():
            return
        self._syncing = True
        try:
            self.yaml.setFilePath(str(beside))
        finally:
            self._syncing = False
        self._on_yaml(str(beside))

    def closeEvent(self, event) -> None:  # noqa: N802 (Qt API)
        try:
            project = self.collect()
            path_text = self.yaml.filePath().strip()
            if project.output_folder.strip() or path_text:
                dest = Path(path_text) if path_text else project.yaml_path()
                if project.output_folder.strip() or dest.parent.is_dir():
                    project.save(dest)
        except (OSError, GridError, ValueError):
            pass
        super().closeEvent(event)
