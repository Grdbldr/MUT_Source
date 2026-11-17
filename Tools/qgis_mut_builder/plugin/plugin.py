"""QGIS plugin entry: one menu item per Chapter 3 section."""

from __future__ import annotations

from functools import partial

from qgis.PyQt.QtWidgets import QAction

from .chapter3 import sections

MENU = "&MUT Model Builder"


class MutModelBuilderPlugin:
    def __init__(self, iface) -> None:
        self.iface = iface
        self.define = None
        self.actions: list[QAction] = []

    def initGui(self) -> None:  # noqa: N802 (QGIS API)
        parent = self.iface.mainWindow()
        for heading in sections():
            action = QAction(heading.title, parent)
            action.setToolTip(f"Open Define model on {heading.title}")
            action.triggered.connect(partial(self.open_define, heading.id))
            self.iface.addPluginToMenu(MENU, action)
            self.actions.append(action)

    def unload(self) -> None:
        if self.define is not None:
            self.define.close()
            self.define = None
        for action in self.actions:
            self.iface.removePluginMenu(MENU, action)
            self.iface.removeToolBarIcon(action)
        self.actions.clear()

    def open_define(self, section_id: str, _checked: bool = False) -> None:
        from .define_model_dialog import DefineModelDialog

        if self.define is None or not self.define.isVisible():
            self.define = DefineModelDialog(self.iface)
        self.define.show_section(section_id)
        self.define.show()
        self.define.raise_()
        self.define.activateWindow()
        if section_id == "visualize":
            self.define.focus_write()
        elif section_id == "project_setup" and not self.define.wizard.project_page.name.text().strip():
            self.define.wizard.project_page.name.setFocus()
