"""QgsSettings helpers for remembering last-selected names in MUT Model Builder dialogs."""

from __future__ import annotations

from qgis.core import QgsSettings
from qgis.PyQt.QtWidgets import QComboBox

from ..core.settings_persist import pick_saved_name
from .wizard import SETTINGS


def remember_name(key: str, name: str) -> None:
    """Store the last-selected entity name under ``mut_model_builder/<key>``."""
    name = (name or "").strip()
    if name:
        QgsSettings().setValue(f"{SETTINGS}/{key}", name)


def last_name(key: str) -> str:
    return QgsSettings().value(f"{SETTINGS}/{key}", "", type=str) or ""


def select_combo_name(combo: QComboBox, candidates: list[str], settings_key: str) -> str:
    """Select the remembered name in an editable or plain combo; return the chosen name.

    Does not emit ``currentTextChanged`` while updating. Caller should invoke its
    ``name_changed`` / ``mesh_changed`` handler afterward when a name was selected.
    """
    chosen = pick_saved_name(candidates, last_name(settings_key))
    combo.blockSignals(True)
    if chosen:
        idx = combo.findText(chosen)
        if idx >= 0:
            combo.setCurrentIndex(idx)
        elif combo.isEditable():
            combo.setEditText(chosen)
        else:
            combo.setCurrentIndex(0 if combo.count() else -1)
            chosen = combo.currentText().strip() if combo.count() else ""
    elif candidates:
        combo.setCurrentIndex(0)
        chosen = candidates[0]
    elif combo.isEditable():
        combo.setEditText("")
        chosen = ""
    else:
        chosen = ""
    combo.blockSignals(False)
    if chosen:
        remember_name(settings_key, chosen)
    return chosen
