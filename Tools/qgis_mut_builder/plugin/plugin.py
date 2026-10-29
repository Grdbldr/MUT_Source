"""QGIS plugin entry: regional wizard, focus area, mesh, streams, Build MUT, and restart heads."""

from __future__ import annotations

from qgis.core import QgsApplication
from qgis.PyQt.QtWidgets import QAction

MENU = "&MUT Model Builder"


class MutModelBuilderPlugin:
    def __init__(self, iface) -> None:
        self.iface = iface
        self.action: QAction | None = None
        self.focus_action: QAction | None = None
        self.mesh_action: QAction | None = None
        self.streams_action: QAction | None = None
        self.build_action: QAction | None = None
        self.restart_action: QAction | None = None
        self.wizard = None
        self.focus_dialog = None
        self.mesh_dialog = None
        self.streams_dialog = None
        self.build_dialog = None
        self.restart_dialog = None

    def initGui(self) -> None:  # noqa: N802 (QGIS API)
        icon = QgsApplication.getThemeIcon("/mActionNewMap.svg")
        self.action = QAction(icon, "New hydrogeological model...", self.iface.mainWindow())
        self.action.setToolTip("Define a regional model area and build ground and bedrock surfaces for MUT")
        self.action.triggered.connect(self.open_wizard)
        self.iface.addPluginToMenu(MENU, self.action)
        self.iface.addToolBarIcon(self.action)

        icon = QgsApplication.getThemeIcon("/mActionZoomToArea.svg")
        self.focus_action = QAction(icon, "New focus area...", self.iface.mainWindow())
        self.focus_action.setToolTip("Outline a subregion of a regional model and build its ~1 m ground surface")
        self.focus_action.triggered.connect(self.open_focus_dialog)
        self.iface.addPluginToMenu(MENU, self.focus_action)
        self.iface.addToolBarIcon(self.focus_action)

        icon = QgsApplication.getThemeIcon("/mAlgorithmDelaunay.svg")
        self.mesh_action = QAction(icon, "New mesh...", self.iface.mainWindow())
        self.mesh_action.setToolTip("Build a 2D Delaunay triangle mesh of the model area for MUT ('2d mesh from gb')")
        self.mesh_action.triggered.connect(self.open_mesh_dialog)
        self.iface.addPluginToMenu(MENU, self.mesh_action)
        self.iface.addToolBarIcon(self.mesh_action)

        icon = QgsApplication.getThemeIcon("/mActionAddLine.svg")
        self.streams_action = QAction(icon, "Add streams...", self.iface.mainWindow())
        self.streams_action.setToolTip(
            "Find rivers for a built mesh: attach as CLN, map onto the mesh for SWF, or rebuild with fixed stream nodes"
        )
        self.streams_action.triggered.connect(self.open_streams_dialog)
        self.iface.addPluginToMenu(MENU, self.streams_action)
        self.iface.addToolBarIcon(self.streams_action)

        icon = QgsApplication.getThemeIcon("/mActionFileSaveAs.svg")
        self.build_action = QAction(icon, "Build MUT project...", self.iface.mainWindow())
        self.build_action.setToolTip(
            "Write 3_models/<name>/_build.mut, _post.mut and elevation lists from the open project's mesh and surfaces"
        )
        self.build_action.triggered.connect(self.open_build_dialog)
        self.iface.addPluginToMenu(MENU, self.build_action)
        self.iface.addToolBarIcon(self.build_action)

        icon = QgsApplication.getThemeIcon("/mActionRefresh.svg")
        self.restart_action = QAction(icon, "Starting heads from another run...", self.iface.mainWindow())
        self.restart_action.setToolTip(
            "Copy or 3D-krige final heads from a completed model onto another built mesh"
        )
        self.restart_action.triggered.connect(self.open_restart_dialog)
        self.iface.addPluginToMenu(MENU, self.restart_action)
        self.iface.addToolBarIcon(self.restart_action)

    def unload(self) -> None:
        dialogs = (
            self.wizard,
            self.focus_dialog,
            self.mesh_dialog,
            self.streams_dialog,
            self.build_dialog,
            self.restart_dialog,
        )
        for dialog in dialogs:
            if dialog is not None:
                dialog.cleanup()
                dialog.close()
        self.wizard = self.focus_dialog = self.mesh_dialog = None
        self.streams_dialog = self.build_dialog = self.restart_dialog = None
        actions = (
            self.action,
            self.focus_action,
            self.mesh_action,
            self.streams_action,
            self.build_action,
            self.restart_action,
        )
        for action in actions:
            if action is not None:
                self.iface.removePluginMenu(MENU, action)
                self.iface.removeToolBarIcon(action)
        self.action = self.focus_action = self.mesh_action = None
        self.streams_action = self.build_action = self.restart_action = None

    def open_wizard(self) -> None:
        from .wizard import ModelBuilderWizard

        if self.wizard is None or not self.wizard.isVisible():
            self.wizard = ModelBuilderWizard(self.iface)
        self.wizard.show()
        self.wizard.raise_()
        self.wizard.activateWindow()

    def open_focus_dialog(self) -> None:
        from .focus_dialog import FocusAreaDialog

        if self.focus_dialog is None or not self.focus_dialog.isVisible():
            self.focus_dialog = FocusAreaDialog(self.iface)
        self.focus_dialog.show()
        self.focus_dialog.raise_()
        self.focus_dialog.activateWindow()

    def open_mesh_dialog(self) -> None:
        from .mesh_dialog import MeshDialog

        if self.mesh_dialog is None or not self.mesh_dialog.isVisible():
            self.mesh_dialog = MeshDialog(self.iface)
        self.mesh_dialog.show()
        self.mesh_dialog.raise_()
        self.mesh_dialog.activateWindow()

    def open_streams_dialog(self) -> None:
        from .streams_dialog import StreamsDialog

        if self.streams_dialog is None or not self.streams_dialog.isVisible():
            self.streams_dialog = StreamsDialog(self.iface)
        self.streams_dialog.show()
        self.streams_dialog.raise_()
        self.streams_dialog.activateWindow()

    def open_build_dialog(self) -> None:
        from .build_dialog import BuildMutDialog

        if self.build_dialog is None or not self.build_dialog.isVisible():
            self.build_dialog = BuildMutDialog(self.iface)
        self.build_dialog.show()
        self.build_dialog.raise_()
        self.build_dialog.activateWindow()

    def open_restart_dialog(self) -> None:
        from .restart_dialog import RestartHeadsDialog

        if self.restart_dialog is None or not self.restart_dialog.isVisible():
            self.restart_dialog = RestartHeadsDialog(self.iface)
        self.restart_dialog.show()
        self.restart_dialog.raise_()
        self.restart_dialog.activateWindow()
