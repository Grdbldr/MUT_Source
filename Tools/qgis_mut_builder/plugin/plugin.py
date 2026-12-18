"""QGIS plugin entry: Conceptual Model and Numerical model."""

from __future__ import annotations

from qgis.PyQt.QtWidgets import QAction, QMenu

MENU = "&MUT Model Builder"


class MutModelBuilderPlugin:
    def __init__(self, iface) -> None:
        self.iface = iface
        self.session = None
        self.actions: list[QAction] = []
        self.menus: list[QMenu] = []

    def initGui(self) -> None:  # noqa: N802 (QGIS API)
        parent = self.iface.mainWindow()
        from .define_model_dialog import CONCEPTUAL_STEPS, NUMERICAL_STEPS

        conceptual = QMenu("Conceptual Model", parent)
        conceptual.menuAction().setToolTip("Choose a region of interest and download the data for it")
        for step_id, label in CONCEPTUAL_STEPS:
            action = QAction(label, conceptual)
            action.triggered.connect(lambda _checked=False, step_id=step_id: self.open_raw(step_id))
            conceptual.addAction(action)
        numerical = QMenu("Numerical model", parent)
        numerical.menuAction().setToolTip("Set the model boundary, element sizes, and write the MUT project")
        for step_id, label in NUMERICAL_STEPS:
            action = QAction(label, numerical)
            action.triggered.connect(lambda _checked=False, step_id=step_id: self.open_model(step_id))
            numerical.addAction(action)
        for menu in (conceptual, numerical):
            self.iface.addPluginToMenu(MENU, menu.menuAction())
            self.actions.append(menu.menuAction())
            self.menus.append(menu)

    def unload(self) -> None:
        if self.session is not None:
            self.session.close()
            self.session = None
        for action in self.actions:
            self.iface.removePluginMenu(MENU, action)
            self.iface.removeToolBarIcon(action)
        self.actions.clear()
        for menu in self.menus:
            menu.deleteLater()
        self.menus.clear()

    def _session(self):
        if self.session is None:
            from .define_model_dialog import DefineModelDialog

            self.session = DefineModelDialog(self.iface)
        return self.session

    def open_raw(self, step_id: str = "project") -> None:
        session = self._session()
        session.open_raw(step_id)
        if step_id == "project" and not session.wizard.project_page.name.text().strip():
            session.wizard.project_page.new_project.setFocus()

    def open_model(self, step_id: str = "boundary") -> None:
        self._session().open_model(step_id)
