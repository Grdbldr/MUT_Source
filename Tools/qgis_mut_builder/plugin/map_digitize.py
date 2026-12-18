"""Map digitize tools for polylines and single points."""

from __future__ import annotations

from qgis.core import Qgis, QgsGeometry, QgsPointXY
from qgis.gui import QgsMapTool, QgsMapToolEmitPoint, QgsRubberBand
from qgis.PyQt.QtCore import Qt, pyqtSignal
from qgis.PyQt.QtGui import QColor


class DigitizeLineTool(QgsMapTool):
    """Left-click adds a vertex; Backspace undoes; right-click or double-click finishes the line."""

    digitized = pyqtSignal(QgsGeometry)

    def __init__(self, canvas) -> None:
        super().__init__(canvas)
        self.band = QgsRubberBand(canvas, Qgis.GeometryType.Line)
        self.band.setColor(QColor(180, 40, 40))
        self.band.setWidth(2)
        self.points: list[QgsPointXY] = []
        self.after_double_click = False

    def _redraw(self, cursor: QgsPointXY | None = None) -> None:
        points = self.points + ([cursor] if cursor is not None else [])
        self.band.reset(Qgis.GeometryType.Line)
        for p in points:
            self.band.addPoint(p, False)
        self.band.show()
        self.band.updatePosition()
        self.band.update()

    def canvasMoveEvent(self, event) -> None:  # noqa: N802
        if self.points:
            self._redraw(self.toMapCoordinates(event.pos()))

    def canvasReleaseEvent(self, event) -> None:  # noqa: N802
        if self.after_double_click:
            self.after_double_click = False
            return
        if event.button() == Qt.MouseButton.RightButton:
            self.finish()
        elif event.button() == Qt.MouseButton.LeftButton:
            self.points.append(self.toMapCoordinates(event.pos()))
            self._redraw()

    def canvasDoubleClickEvent(self, _event) -> None:  # noqa: N802
        self.after_double_click = True
        self.finish()

    def keyPressEvent(self, event) -> None:  # noqa: N802
        if event.key() == Qt.Key.Key_Backspace and self.points:
            self.points.pop()
            self._redraw()
        elif event.key() == Qt.Key.Key_Escape:
            self.reset()

    def finish(self) -> None:
        points = list(dict.fromkeys((p.x(), p.y()) for p in self.points))
        self.reset()
        if len(points) >= 2:
            self.digitized.emit(QgsGeometry.fromPolylineXY([QgsPointXY(x, y) for x, y in points]))

    def reset(self) -> None:
        self.points = []
        self.band.reset(Qgis.GeometryType.Line)

    def deactivate(self) -> None:
        self.reset()
        super().deactivate()


class DigitizePointTool(QgsMapToolEmitPoint):
    """One map click emits a point geometry."""

    digitized = pyqtSignal(QgsGeometry)

    def __init__(self, canvas) -> None:
        super().__init__(canvas)
        self.canvasClicked.connect(self._on_click)

    def _on_click(self, point: QgsPointXY, _button) -> None:
        self.digitized.emit(QgsGeometry.fromPointXY(point))
