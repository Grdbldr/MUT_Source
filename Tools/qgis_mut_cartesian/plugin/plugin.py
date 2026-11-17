"""QGIS menu entry for the Cartesian template dialog."""

from __future__ import annotations

from qgis.PyQt.QtWidgets import QAction

MENU = "&MUT Cartesian Model"


class MutCartesianPlugin:
    def __init__(self, iface) -> None:
        self.iface = iface
        self.action: QAction | None = None
        self.dialog = None

    def initGui(self) -> None:  # noqa: N802 (QGIS API)
        self.action = QAction("Define Cartesian model", self.iface.mainWindow())
        self.action.setToolTip("Uniform, variable, or graded rectangles on a local Cartesian origin")
        self.action.triggered.connect(self.open_dialog)
        self.iface.addPluginToMenu(MENU, self.action)

    def unload(self) -> None:
        if self.dialog is not None:
            self.dialog.close()
            self.dialog = None
        if self.action is not None:
            self.iface.removePluginMenu(MENU, self.action)
            self.action = None

    def open_dialog(self, _checked: bool = False) -> None:
        from .dialog import CartesianModelDialog

        if self.dialog is None:
            self.dialog = CartesianModelDialog(self.iface)
        self.dialog.show()
        self.dialog.raise_()
        self.dialog.activateWindow()
