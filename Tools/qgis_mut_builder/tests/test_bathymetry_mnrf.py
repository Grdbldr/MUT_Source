"""Ontario bathymetry queries that the LIO service refuses."""

from __future__ import annotations

import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

if "osgeo" not in sys.modules:
    osgeo = types.ModuleType("osgeo")
    from unittest.mock import MagicMock

    osgeo.osr = MagicMock()
    osgeo.ogr = MagicMock()
    osgeo.gdal = MagicMock()
    sys.modules["osgeo"] = osgeo
    sys.modules["osgeo.osr"] = osgeo.osr
    sys.modules["osgeo.ogr"] = osgeo.ogr
    sys.modules["osgeo.gdal"] = osgeo.gdal

from core.bathymetry import _mnrf_ids, mnrf_samples  # noqa: E402
from core.geo import GeoBBox  # noqa: E402


class MnrfQuery(unittest.TestCase):
    def test_failed_envelope_is_split_into_tiles(self):
        def fake(_layer, params, attempts=1):
            west, _south, east, _north = (float(v) for v in params["geometry"].split(","))
            if east - west > 0.15:
                raise RuntimeError("Ontario bathymetry service: Error performing query operation")
            return {"objectIds": [int(round((west + east) * 1000))]}

        bbox = GeoBBox(-80.8, 43.4, -80.4, 43.6)
        with patch("core.bathymetry._mnrf_query", side_effect=fake):
            ids = _mnrf_ids(30, bbox)
        self.assertGreaterEqual(len(ids), 2)
        self.assertEqual(len(ids), len(set(ids)))

    def test_service_failure_returns_no_samples_and_does_not_cache(self):
        notes = []
        bbox = GeoBBox(-80.7, 43.4, -80.5, 43.5)
        with tempfile.TemporaryDirectory() as tmp:
            with patch(
                "core.bathymetry._mnrf_layer",
                side_effect=RuntimeError("Ontario bathymetry service: Error performing query operation"),
            ):
                out = mnrf_samples(bbox, 32617, 30.0, Path(tmp), False, notes.append)
            self.assertEqual(len(out), 0)
            self.assertEqual(list(Path(tmp).glob("mnrf_bathymetry_*.json")), [])
        self.assertTrue(any("estimated" in note for note in notes))
        self.assertTrue(any("Error performing query operation" in note for note in notes))
