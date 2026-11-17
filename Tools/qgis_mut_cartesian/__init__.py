"""MUT Cartesian Model: a QGIS plugin for a local Cartesian MODFLOW template.

QGIS loads this package through ``classFactory``. Grid math lives in ``core``
and does not import QGIS.
"""


def classFactory(iface):  # noqa: N802 (QGIS plugin entry-point name)
    from .plugin.plugin import MutCartesianPlugin

    return MutCartesianPlugin(iface)
