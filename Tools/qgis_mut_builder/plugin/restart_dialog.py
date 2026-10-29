"""'Starting heads from another run...' dialog: copy or 3D-krige final heads onto another built model."""

from __future__ import annotations

from pathlib import Path

from qgis.core import QgsApplication, QgsSettings
from qgis.gui import QgsFileWidget
from qgis.PyQt.QtCore import QUrl
from qgis.PyQt.QtGui import QDesktopServices
from qgis.PyQt.QtWidgets import (
    QDialog,
    QFormLayout,
    QHBoxLayout,
    QLabel,
    QPlainTextEdit,
    QProgressBar,
    QPushButton,
    QVBoxLayout,
)

from .task import RestartHeadsTask
from .wizard import SETTINGS


class RestartHeadsDialog(QDialog):
    def __init__(self, iface) -> None:
        super().__init__(iface.mainWindow())
        self.iface = iface
        self.setWindowTitle("MUT Model Builder: starting heads from another run")
        self.resize(640, 480)
        self.task: RestartHeadsTask | None = None

        layout = QVBoxLayout(self)
        intro = QLabel(
            "Reads final heads from a completed model and writes "
            "<tt>GWF_InitialHeads.csv</tt>, <tt>SWF_InitialHeads.csv</tt> and "
            "<tt>CLN_InitialHeads.csv</tt> for another model that already has a built mesh. "
            "A domain whose cell coordinates match within 1 mm is copied. "
            "Otherwise the heads are local 3D kriging onto the target cells. "
            "The target <tt>_build.mut</tt> gets a restart block that loads those files. "
            "Does not run <tt>mut.exe</tt>."
        )
        intro.setWordWrap(True)
        layout.addWidget(intro)

        form = QFormLayout()
        self.source = QgsFileWidget()
        self.source.setStorageMode(QgsFileWidget.StorageMode.GetDirectory)
        self.source.fileChanged.connect(self.update_buttons)
        form.addRow("Source run", self.source)
        self.target = QgsFileWidget()
        self.target.setStorageMode(QgsFileWidget.StorageMode.GetDirectory)
        self.target.fileChanged.connect(self.update_buttons)
        form.addRow("Target model", self.target)
        layout.addLayout(form)

        self.summary = QLabel("Choose the completed run and the model that should start from it.")
        self.summary.setWordWrap(True)
        layout.addWidget(self.summary)

        row = QHBoxLayout()
        self.run_button = QPushButton("Write starting heads")
        self.run_button.clicked.connect(self.run)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.clicked.connect(self.cancel)
        self.folder_button = QPushButton("Open target folder")
        self.folder_button.clicked.connect(self.open_folder)
        for widget in (self.run_button, self.cancel_button, self.folder_button):
            row.addWidget(widget)
        row.addStretch()
        layout.addLayout(row)
        self.progress = QProgressBar()
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)
        layout.addWidget(self.progress)
        layout.addWidget(self.log, 1)
        self.finished.connect(self.cleanup)

        settings = QgsSettings()
        source = settings.value(f"{SETTINGS}/restart_source", "", type=str)
        target = settings.value(f"{SETTINGS}/restart_target", "", type=str)
        if source and Path(source).is_dir():
            self.source.setFilePath(source)
        if target and Path(target).is_dir():
            self.target.setFilePath(target)
        self.update_buttons()

    def append(self, text: str) -> None:
        self.log.appendPlainText(text)

    def _dir(self, widget: QgsFileWidget) -> Path | None:
        text = widget.filePath().strip()
        if not text:
            return None
        path = Path(text)
        return path if path.is_dir() else None

    def update_buttons(self, _path: str = "") -> None:
        busy = self.task is not None
        source = self._dir(self.source)
        target = self._dir(self.target)
        self.run_button.setEnabled(source is not None and target is not None and not busy)
        self.cancel_button.setEnabled(busy)
        self.folder_button.setEnabled(target is not None)
        if source is None or target is None:
            self.summary.setText("Choose the completed run and the model that should start from it.")
        else:
            self.summary.setText(f"Source: {source.name}<br>Target: {target.name}")

    def run(self) -> None:
        if self.task is not None:
            return
        source = self._dir(self.source)
        target = self._dir(self.target)
        if source is None or target is None:
            return
        settings = QgsSettings()
        settings.setValue(f"{SETTINGS}/restart_source", str(source))
        settings.setValue(f"{SETTINGS}/restart_target", str(target))
        self.task = RestartHeadsTask(source, target)
        self.task.message.connect(self.append)
        self.task.progressChanged.connect(lambda pct: self.progress.setValue(int(pct)))
        self.task.completed.connect(self.on_finished)
        self.progress.setValue(0)
        self.update_buttons()
        QgsApplication.taskManager().addTask(self.task)

    def on_finished(self, ok: bool) -> None:
        task, self.task = self.task, None
        self.update_buttons()
        if task is None:
            return
        if not ok or task.result is None:
            self.append(task.error or "Starting heads failed.")
            return
        names = ", ".join(f"{item.domain} ({item.method})" for item in task.result.domains)
        self.append(f"Done: {names}")

    def cancel(self) -> None:
        if self.task is not None:
            self.task.cancel()

    def open_folder(self) -> None:
        target = self._dir(self.target)
        if target is not None:
            QDesktopServices.openUrl(QUrl.fromLocalFile(str(target)))

    def cleanup(self, _result: int = 0) -> None:
        self.cancel()
