"""Offline unit tests for climate aggregation, Hargreaves PET, gauge pick and MUT forcing text.

Run from the plugin folder (plain Python with numpy):

    python -m pytest tests/test_climate_flows.py -q
    python tests/test_climate_flows.py
"""

from __future__ import annotations

import sys
import tempfile
import types
import unittest
from datetime import date
from pathlib import Path
from unittest.mock import MagicMock, patch

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

# Offline tests must not require QGIS / GDAL Python bindings.
if "osgeo" not in sys.modules:
    osgeo = types.ModuleType("osgeo")
    osgeo.osr = MagicMock()
    osgeo.ogr = MagicMock()
    osgeo.gdal = MagicMock()
    sys.modules["osgeo"] = osgeo
    sys.modules["osgeo.osr"] = osgeo.osr
    sys.modules["osgeo.ogr"] = osgeo.ogr
    sys.modules["osgeo.gdal"] = osgeo.gdal

from core.climate import (  # noqa: E402
    AVERAGE_ATS_DELTAT_DAYS,
    AVERAGE_ATS_TADJAT,
    AVERAGE_ATS_TMAXAT_DAYS,
    AVERAGE_ATS_TMINAT_DAYS,
    AVERAGE_OC_TIMES,
    AVERAGE_SPINUP_DAYS,
    BORDEN_K_M_PER_D,
    BORDEN_SY,
    MIN_SPINUP_DAYS,
    SPINUP_SAFETY,
    aggregate_monthly,
    average_oc_times,
    estimate_ss_spinup_days,
    hargreaves_pet_mm,
    lattice_points,
    long_term_average,
    monthly_climatology,
    net_recharge_m_per_d,
    record_window,
    write_climate_forcing_instructions,
    write_constant_arcascii,
    write_precipitation_rts,
)
from core.flow_control import FlowControlStructure  # noqa: E402
from core.geo import GeoBBox  # noqa: E402


class ClimateHelpers(unittest.TestCase):
    def test_parse_daymet_headers_with_units(self):
        from core.climate import _parse_daymet

        sample = (
            "Daymet Single Pixel Extraction\n"
            "year,yday,prcp (mm/day),tmax (deg c),tmin (deg c)\n"
            "2020,1,1.5,2.0,-3.0\n"
            "2020,2,0.0,3.0,-2.0\n"
        )
        rows = _parse_daymet(sample)
        self.assertEqual(len(rows), 2)
        self.assertEqual(rows[0]["date"], date(2020, 1, 1))
        self.assertAlmostEqual(rows[0]["prcp_mm"], 1.5)
        self.assertAlmostEqual(rows[1]["tmax"], 3.0)

    def test_record_window_ten_complete_years(self):
        start, end = record_window(date(2026, 10, 18))
        self.assertEqual(start, date(2016, 1, 1))
        self.assertEqual(end, date(2025, 12, 31))

    def test_lattice_respects_limit(self):
        pts = lattice_points(GeoBBox(-81.0, 43.0, -79.5, 44.0), step=0.25, limit=9)
        self.assertLessEqual(len(pts), 9)
        self.assertGreaterEqual(len(pts), 1)

    def test_hargreaves_positive_summer(self):
        pet = hargreaves_pet_mm(28.0, 14.0, 43.5, 180)
        self.assertTrue(pet > 1.0)
        self.assertTrue(pet < 15.0)

    def test_hargreaves_zero_when_tmax_equals_tmin(self):
        pet = hargreaves_pet_mm(10.0, 10.0, 43.5, 100)
        self.assertEqual(pet, 0.0)

    def test_aggregate_and_lta(self):
        daily = []
        for i in range(31):
            daily.append({
                "date": date(2020, 1, i + 1),
                "P_m_per_d": 0.002,
                "T_C": 0.0,
                "PET_m_per_d": 0.001,
                "source": "test",
            })
        for i in range(29):
            daily.append({
                "date": date(2020, 2, i + 1),
                "P_m_per_d": 0.004,
                "T_C": 2.0,
                "PET_m_per_d": 0.002,
                "source": "test",
            })
        monthly = aggregate_monthly(daily)
        self.assertEqual(len(monthly), 2)
        self.assertAlmostEqual(monthly[0]["P_m_per_d"], 0.002)
        self.assertAlmostEqual(monthly[1]["P_m_per_month"], 0.004 * 29, places=6)
        lta = long_term_average(daily)
        self.assertAlmostEqual(lta["P_m_per_d"], (0.002 * 31 + 0.004 * 29) / 60, places=6)
        clim = monthly_climatology(daily)
        self.assertIn("1", clim)
        self.assertIn("2", clim)


class MutForcing(unittest.TestCase):
    def test_net_recharge_clamp(self):
        net, clamped = net_recharge_m_per_d({"P_m_per_d": 0.001, "PET_m_per_d": 0.002})
        self.assertEqual(net, 0.0)
        self.assertTrue(clamped)
        net, clamped = net_recharge_m_per_d({"P_m_per_d": 0.0025, "PET_m_per_d": 0.0018})
        self.assertAlmostEqual(net, 0.0007)
        self.assertFalse(clamped)

    def test_estimate_ss_spinup_days(self):
        # L = 10 km, b = 20 m, K = 0.864 m/d, Sy = 0.34
        # τ = L² Sy / (K b) = 1e8 * 0.34 / 17.28 ≈ 1.9676e6 d; safety=1 → duration = τ
        duration, detail = estimate_ss_spinup_days(area_m2=1.0e8, thickness_m=20.0)
        self.assertAlmostEqual(detail["length_m"], 10_000.0)
        self.assertAlmostEqual(detail["k_m_per_d"], BORDEN_K_M_PER_D)
        self.assertAlmostEqual(detail["sy"], BORDEN_SY)
        self.assertAlmostEqual(SPINUP_SAFETY, 1.0)
        tau = (10_000.0**2) * BORDEN_SY / (BORDEN_K_M_PER_D * 20.0)
        self.assertAlmostEqual(detail["tau_days"], tau, places=3)
        self.assertAlmostEqual(duration, tau, places=3)
        self.assertAlmostEqual(duration, SPINUP_SAFETY * tau, places=3)
        self.assertGreater(duration, MIN_SPINUP_DAYS)
        # Tiny domain floors at MIN_SPINUP_DAYS
        small, _ = estimate_ss_spinup_days(area_m2=100.0, thickness_m=50.0)
        self.assertEqual(small, MIN_SPINUP_DAYS)

    def test_average_oc_times_fixed(self):
        times = average_oc_times(1.0e7)
        self.assertEqual(times, list(AVERAGE_OC_TIMES))
        self.assertEqual(times[0], "1e-4")
        self.assertEqual(times[-1], "1e7")
        self.assertIn("1e6", times)
        self.assertEqual(average_oc_times(), list(AVERAGE_OC_TIMES))

    def test_constant_arcascii(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = write_constant_arcascii(
                Path(tmp) / "NetRecharge.asc",
                xmin=0.0,
                ymin=0.0,
                xmax=1000.0,
                ymax=500.0,
                value=0.0007,
            )
            text = path.read_text(encoding="utf-8")
            self.assertIn("ncols 2", text)
            self.assertIn("0.00070000", text)

    def test_average_instructions(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "ClimateForcing.instructions"
            # P=0.0025, PET=0.0018 → net=0.0007; with CLN footprint reduce SWF rate
            a_mesh = 1.0e8
            a_cln = 1.0e6
            swf = 0.0007 * (a_mesh - a_cln) / a_mesh
            write_climate_forcing_instructions(
                path,
                mode="average",
                monthly=[],
                lta={"P_m_per_d": 0.0025, "PET_m_per_d": 0.0018},
                include_swf=True,
                outlet_rel="..\\..\\2_mesh\\R\\R.nchos.Outlet",
                observed_notes=["Observed outlet Q: ECCC 02GA003"],
                include_cln=True,
                net_rate=0.0007,
                swf_rate=swf,
                net_asc_rel="NetRecharge.asc",
                a_mesh_m2=a_mesh,
                a_cln_m2=a_cln,
            )
            text = path.read_text(encoding="utf-8")
            self.assertIn("stress period", text)
            self.assertIn("TR", text)
            self.assertAlmostEqual(AVERAGE_SPINUP_DAYS, 1.0e7)
            self.assertIn(f"{AVERAGE_SPINUP_DAYS:.1f}", text)
            self.assertIn("tmaxat", text)
            self.assertIn("tadjat", text)
            self.assertAlmostEqual(AVERAGE_ATS_TADJAT, 1.1)
            self.assertAlmostEqual(AVERAGE_ATS_TMAXAT_DAYS, 1.0e6)
            self.assertRegex(
                text,
                rf"tmaxat\n\s+{AVERAGE_ATS_TMAXAT_DAYS:.1f}\n\s+tadjat\n\s+{AVERAGE_ATS_TADJAT:.1f}\n",
            )
            self.assertIn("deltat", text)
            self.assertIn("tminat", text)
            self.assertAlmostEqual(AVERAGE_ATS_DELTAT_DAYS, 1.0e-7)
            self.assertAlmostEqual(AVERAGE_ATS_TMINAT_DAYS, 1.0e-7)
            self.assertIn(f"{AVERAGE_ATS_DELTAT_DAYS:.6e}", text)
            self.assertIn(f"{AVERAGE_ATS_TMINAT_DAYS:.6e}", text)
            self.assertLessEqual(AVERAGE_ATS_TMINAT_DAYS, AVERAGE_ATS_DELTAT_DAYS)
            self.assertNotIn("\n    SS\n", text)
            self.assertIn("cln gstr", text)
            self.assertIn("Rain_CLN", text)
            self.assertIn("NetRecharge.asc", text)
            self.assertIn("swf recharge", text)
            self.assertIn(f"{swf:.8f}", text)
            self.assertNotIn("gwf evt", text)
            # SWF RCH must be the reduced rate, not full P (P may still appear in comments)
            self.assertRegex(text, r"swf recharge\n\s+0\.00069300\n")
            self.assertIn("swf critical depth", text)
            self.assertIn("Outlet", text)
            self.assertIn("R.nchos.Outlet", text)
            self.assertNotIn("Stream level", text)
            self.assertIn("Observed outlet Q", text)
            self.assertIn("fixed duration", text)
            self.assertNotIn("L^2*Sy/T", text)
            self.assertNotIn("10 x", text)

    def test_outlet_rel_rejects_stream_level(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "ClimateForcing.instructions"
            with self.assertRaises(ValueError):
                write_climate_forcing_instructions(
                    path,
                    mode="average",
                    monthly=[],
                    lta={"P_m_per_d": 0.0025, "PET_m_per_d": 0.0018},
                    include_swf=True,
                    outlet_rel="..\\..\\2_mesh\\R\\R.nchos.Stream level 1",
                    observed_notes=[],
                    include_cln=False,
                    net_rate=0.0007,
                    swf_rate=0.0007,
                )

    def test_average_swf_only(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "ClimateForcing.instructions"
            write_climate_forcing_instructions(
                path,
                mode="average",
                monthly=[],
                lta={"P_m_per_d": 0.0025, "PET_m_per_d": 0.0018},
                include_swf=True,
                outlet_rel=None,
                observed_notes=[],
                include_cln=False,
                net_rate=0.0007,
                swf_rate=0.0007,
            )
            text = path.read_text(encoding="utf-8")
            self.assertIn("0.00070000", text)
            self.assertNotIn("cln gstr", text)
            self.assertNotIn("gwf evt", text)

    def test_transient_monthly_instructions(self):
        monthly = [
            {"year": 2020, "month": 1, "year_month": "2020-01", "days": 31, "P_m_per_d": 0.001, "PET_m_per_d": 0.0005, "T_C": 0.0, "source": "t"},
            {"year": 2020, "month": 2, "year_month": "2020-02", "days": 29, "P_m_per_d": 0.002, "PET_m_per_d": 0.0008, "T_C": 1.0, "source": "t"},
        ]
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "ClimateForcing.instructions"
            write_climate_forcing_instructions(
                path,
                mode="transient",
                monthly=monthly,
                lta={},
                include_swf=True,
                outlet_rel=None,
                observed_notes=[],
            )
            text = path.read_text(encoding="utf-8")
            self.assertEqual(text.count("end stress period"), 2)
            self.assertIn("TR", text)
            self.assertIn("31.0", text)
            self.assertIn("29.0", text)
            self.assertIn("0.00100000", text)
            self.assertIn("0.00200000", text)
            self.assertIn("deltat", text)
            self.assertIn(f"{AVERAGE_ATS_DELTAT_DAYS:.6e}", text)
            self.assertIn(f"{AVERAGE_ATS_TMINAT_DAYS:.6e}", text)
            self.assertNotIn("drain return elevation", text)

    def test_transient_writes_seasonal_drain_elevation(self):
        monthly = [
            {"year": 2020, "month": 1, "year_month": "2020-01", "days": 31, "P_m_per_d": 0.001, "PET_m_per_d": 0.0005, "T_C": 0.0, "source": "t"},
            {"year": 2020, "month": 3, "year_month": "2020-03", "days": 31, "P_m_per_d": 0.002, "PET_m_per_d": 0.001, "T_C": 2.0, "source": "t"},
            {"year": 2020, "month": 10, "year_month": "2020-10", "days": 31, "P_m_per_d": 0.003, "PET_m_per_d": 0.001, "T_C": 8.0, "source": "t"},
        ]
        dam = FlowControlStructure(
            dam_name="Laurel Creek Dam",
            lake_name="Laurel Creek Reservoir",
            crest_m=339.24,
            crest_source="winter_level_m",
            x_up=0.0, y_up=0.0, z_up=0.0,
            x_down=1.0, y_down=1.0, z_down=0.0,
            summer_level_m=342.5,
            winter_from="10-15",
            winter_to="03-02",
            summer_from="03-03",
            summer_to="10-15",
        )
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "ClimateForcing.instructions"
            write_climate_forcing_instructions(
                path,
                mode="transient",
                monthly=monthly,
                lta={},
                include_swf=True,
                outlet_rel=None,
                observed_notes=[],
                seasonal_dams=[dam],
            )
            text = path.read_text(encoding="utf-8")
            self.assertEqual(text.count("drain return elevation"), 3)
            self.assertEqual(text.count("Laurel Creek Dam"), 3)
            self.assertEqual(text.count("339.240000"), 2)
            self.assertEqual(text.count("342.500000"), 1)
            self.assertLess(text.index("end stress period"), text.index("drain return elevation"))

    def test_average_ignores_seasonal_dam(self):
        dam = FlowControlStructure(
            dam_name="Laurel Creek Dam",
            lake_name="Laurel Creek Reservoir",
            crest_m=339.24,
            crest_source="winter_level_m",
            x_up=0.0, y_up=0.0, z_up=0.0,
            x_down=1.0, y_down=1.0, z_down=0.0,
            summer_level_m=342.5,
            winter_from="10-15",
            winter_to="03-02",
            summer_from="03-03",
            summer_to="10-15",
        )
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "ClimateForcing.instructions"
            write_climate_forcing_instructions(
                path,
                mode="average",
                monthly=[],
                lta={"P_m_per_d": 0.0025, "PET_m_per_d": 0.0018},
                include_swf=True,
                outlet_rel=None,
                observed_notes=[],
                include_cln=False,
                net_rate=0.0007,
                swf_rate=0.0007,
                seasonal_dams=[dam],
            )
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("drain return elevation", text)

    def test_precipitation_rts(self):
        daily = [
            {"date": date(2020, 1, 1), "P_m_per_d": 0.0, "T_C": 0.0, "PET_m_per_d": 0.0, "source": "t"},
            {"date": date(2020, 1, 2), "P_m_per_d": 0.01, "T_C": 0.0, "PET_m_per_d": 0.0, "source": "t"},
        ]
        with tempfile.TemporaryDirectory() as tmp:
            path = write_precipitation_rts(Path(tmp) / "Precipitation.rts", daily)
            lines = path.read_text(encoding="utf-8").strip().splitlines()
            self.assertEqual(len(lines), 2)
            self.assertTrue(lines[1].endswith("0.01000000"))


class FlowsHelpers(unittest.TestCase):
    def test_nearest_gauge(self):
        from core.flows import Outlet, _nearest

        outlet = Outlet("test", -80.3, 43.1)
        stations = [
            {"id": "A", "name": "far", "lon": -81.0, "lat": 44.0},
            {"id": "B", "name": "near", "lon": -80.31, "lat": 43.11},
        ]
        match = _nearest(outlet, stations, max_km=25.0)
        self.assertIsNotNone(match)
        self.assertEqual(match["id"], "B")
        self.assertLess(match["distance_km"], 5.0)

    def test_nearest_positive_skips_zero_and_keeps_short_series(self):
        from core.flows import Outlet, _nearest_positive

        outlet = Outlet("Geum", 127.593, 36.049, source="Regional_preview.gpkg")
        # About 1 km, 3 km, and 40 km east of the outlet.
        stations = [
            {"id": "dry", "name": "zero", "lon": 127.604, "lat": 36.049},
            {"id": "wet", "name": "october", "lon": 127.627, "lat": 36.049},
            {"id": "far", "name": "outside", "lon": 128.05, "lat": 36.049},
        ]
        series = {
            "dry": [{"date": date(2025, 10, d), "Q_m3s": 0.0} for d in range(1, 32)],
            "wet": [
                {"date": date(2025, 10, 1), "Q_m3s": 1.36},
                {"date": date(2025, 10, 2), "Q_m3s": 30.16},
            ],
            "far": [{"date": date(2025, 10, 1), "Q_m3s": 99.0}],
        }
        match, daily = _nearest_positive(
            outlet, stations, lambda station: series.get(station["id"], []), 25.0,
        )
        self.assertIsNotNone(match)
        self.assertEqual(match["id"], "wet")
        self.assertEqual(len(daily), 2)
        self.assertLess(match["distance_km"], 25.0)
        none_match, none_daily = _nearest_positive(
            outlet, [stations[0]], lambda station: series["dry"], 25.0,
        )
        self.assertIsNone(none_match)
        self.assertEqual(none_daily, [])

    def test_stream_outlet_ignores_zero_project_location_match(self):
        from core.flows import Outlet, select_climate_gauge

        outlet = Outlet("Geum", 127.59302, 36.04885, source="Regional_preview.gpkg")
        stored = {
            "gauges": [{
                "outlet": "project_location",
                "agency": "kwater",
                "station_id": "3002630",
                "lta": {"mean_m3s": 0.0, "n_days": 32},
            }]
        }
        area = [
            {
                "agency": "kwater", "station_id": "3002630", "station_name": "dry",
                "lon": 127.52778, "lat": 35.95139, "mean_m3s": 0.0,
            },
            {
                "agency": "kwater", "station_id": "3004620", "station_name": "Jeokbyeok",
                "lon": 127.59333, "lat": 36.04889, "mean_m3s": 15.758,
            },
            {
                "agency": "kwater", "station_id": "3006680", "station_name": "far",
                "lon": 127.67139, "lat": 36.2375, "mean_m3s": 96.0,
            },
        ]
        gauge = select_climate_gauge(stored, [outlet], area)
        self.assertEqual(gauge["station_id"], "3004620")
        self.assertAlmostEqual(gauge["lta"]["mean_m3s"], 15.758)
        self.assertLess(gauge["distance_km"], 1.0)

        # A positive gauge already matched to the stream outlet is kept.
        stored["gauges"] = [{
            "outlet": "Geum",
            "agency": "kwater",
            "station_id": "3004620",
            "lta": {"mean_m3s": 15.758},
        }]
        self.assertEqual(select_climate_gauge(stored, [outlet], area)["station_id"], "3004620")

        # ECCC at the project location is unchanged when no stream outlet exists.
        eccc = {
            "gauges": [{
                "outlet": "project_location",
                "agency": "eccc",
                "station_id": "02GA024",
                "lta": {"mean_m3s": 1.0},
            }]
        }
        kept = select_climate_gauge(
            eccc,
            [Outlet("project_location", -80.5, 43.5, source="project")],
            [{"agency": "eccc", "station_id": "other", "lon": -80.5, "lat": 43.5, "mean_m3s": 9.0}],
        )
        self.assertEqual(kept["station_id"], "02GA024")

    def test_kwater_station_spec(self):
        from core.flows import _decode_table, _parse_kwater_stations

        text = (
            "수위관측소 코드,수위관측소 명,수계,경도,위도,관측개시일\n"
            "3001620,장수군(연화교),금강,127.52722222,35.78583333,1999\n"
            "1000002,나쁜좌표,금강,bad,35.5,1999\n"
            "1000003,범위밖,금강,127.0,999,2000\n"
        )
        stations = _parse_kwater_stations(text)
        self.assertEqual(len(stations), 1)
        geum = stations[0]
        self.assertEqual(geum["id"], "3001620")
        self.assertEqual(geum["name"], "장수군(연화교)")
        self.assertEqual(geum["basin"], "금강")
        self.assertAlmostEqual(geum["lon"], 127.52722222)
        self.assertAlmostEqual(geum["lat"], 35.78583333)
        from_cp949 = _parse_kwater_stations(_decode_table(text.encode("cp949")))
        self.assertEqual(from_cp949, stations)
        from_bom = _parse_kwater_stations(_decode_table(text.encode("utf-8-sig")))
        self.assertEqual(from_bom, stations)
        english = _parse_kwater_stations(
            "code,name,basin,longitude,latitude\n3001620,장수군(연화교),Geum,127.52722222,35.78583333\n"
        )
        self.assertEqual(english[0]["basin"], "Geum")
        self.assertAlmostEqual(english[0]["lat"], 35.78583333)

    def test_kwater_hourly_daily_means(self):
        from core.flows import _aggregate_kwater_hourly

        text = (
            "측정시간,관측소명,시간별수위,시간별표고수위,시간별유량\n"
            "2025-10-01 01:00,장수군(연화교),1.13,62.4,2\n"
            "2025-10-01 02:00,장수군(연화교),1.12,62.4,4\n"
            "2025-10-01 03:00,장수군(연화교),1.10,62.4,\n"
            "2025-10-01 04:00,장수군(연화교),1.10,62.4,-\n"
            "2025100105,장수군(연화교),1,1,0\n"
            "2025-10-02 01:00,장수군(연화교),1,1,\n"
            "2025-10-02 02:00,장수군(연화교),1,1,N/A\n"
            "2025-10-03 01:00,장수군(연화교),1,1,9\n"
            "2024-12-31 23:00,장수군(연화교),1,1,99\n"
        )
        rows = _aggregate_kwater_hourly(text, date(2025, 1, 1), date(2025, 10, 2))
        self.assertEqual(list(rows), ["장수군(연화교)"])
        self.assertEqual(
            [(row["date"], row["Q_m3s"]) for row in rows["장수군(연화교)"]],
            [(date(2025, 10, 1), 2.0)],
        )

    def test_kwater_name_join(self):
        from core.flows import _kwater_series_for_stations, _parse_kwater_stations

        stations = _parse_kwater_stations(
            "수위관측소 코드,수위관측소 명,수계,경도,위도,관측개시일\n"
            "3001620,장수군(연화교),금강,127.52722222,35.78583333,1999\n"
            "3002630,진안군(신용담교),금강,127.52777778,35.95138889,2001\n"
        )
        hourly = (
            "측정시간,관측소명,시간별수위,시간별표고수위,시간별유량\n"
            "2025-10-01 01:00,장수군(연화교),1,1,2\n"
            "2025-10-01 06:00,장수군 (연화교),1,1,6\n"
            "2025-10-01 01:00,없는관측소,1,1,8\n"
        )
        series = _kwater_series_for_stations(stations, hourly, date(2025, 1, 1), date(2025, 12, 31))
        self.assertEqual(set(series), {"3001620"})
        self.assertEqual(series["3001620"][0]["date"], date(2025, 10, 1))
        self.assertAlmostEqual(series["3001620"][0]["Q_m3s"], 4.0)

    def test_kwater_gunsan_selects_geum_and_grand_does_not_call(self):
        from core.flows import _kwater_stations

        spec = (
            "수위관측소 코드,수위관측소 명,수계,경도,위도,관측개시일\n"
            "3001620,장수군(연화교),금강,127.52722222,35.78583333,1999\n"
            "1000001,밖,한강,126.90000000,37.60000000,2000\n"
            "1000002,나쁜좌표,금강,bad,35.5,1999\n"
        )
        gunsan = GeoBBox(126.30, 35.34, 127.99, 36.04)
        with tempfile.TemporaryDirectory() as tmp:
            with patch("core.flows._kwater_download", return_value=spec.encode("cp949")) as download:
                found = _kwater_stations(gunsan, Path(tmp), False)
        self.assertEqual(download.call_count, 1)
        self.assertIn("FILE_000000002531896", download.call_args.args[0])
        self.assertNotIn("FILE_000000003546079", download.call_args.args[0])
        self.assertEqual([row["id"] for row in found], ["3001620"])
        self.assertEqual(found[0]["name"], "장수군(연화교)")
        self.assertEqual(found[0]["basin"], "금강")

        grand = GeoBBox(-80.6, 43.3, -80.2, 43.7)
        with tempfile.TemporaryDirectory() as tmp:
            with patch("core.flows._kwater_download") as download:
                found = _kwater_stations(grand, Path(tmp), False)
        self.assertEqual(found, [])
        self.assertEqual(download.call_count, 0)

    def test_parts_for_download_menu(self):
        from core.pipeline import parts_for

        self.assertEqual(
            parts_for("everything"),
            {"surfaces", "lakes", "climate", "flows", "gauges", "streams", "dams"},
        )
        self.assertEqual(parts_for("gauges"), {"gauges", "flows"})
        self.assertEqual(parts_for("climate"), {"climate"})
        self.assertEqual(parts_for("streams"), {"streams"})
        self.assertEqual(parts_for("streams_gauges"), {"streams", "gauges", "flows"})
        self.assertEqual(parts_for("dams"), {"dams"})
        self.assertEqual(parts_for("lakes"), {"lakes"})
        self.assertEqual(parts_for("surfaces"), {"surfaces"})
        self.assertEqual(parts_for("  Gauges "), {"gauges", "flows"})
        with self.assertRaises(ValueError):
            parts_for("bedrock")

    def test_kwater_stops_when_the_host_is_down(self):
        import requests

        from core.flows import _KwaterDown, _kwater_daily, _kwater_download, _kwater_stations

        logs: list[str] = []
        gunsan = GeoBBox(126.30, 35.34, 127.99, 36.04)
        with tempfile.TemporaryDirectory() as tmp:
            with patch(
                "core.flows._kwater_download",
                side_effect=_KwaterDown("K-water files were not downloaded from data.go.kr."),
            ) as download:
                found = _kwater_stations(gunsan, Path(tmp), False, log=logs.append)
        self.assertEqual(found, [])
        self.assertEqual(download.call_count, 1)
        self.assertEqual(len(logs), 1)
        self.assertIn("K-water files were not downloaded from data.go.kr", logs[0])

        with patch("core.flows.session") as session:
            session.return_value.get.side_effect = requests.exceptions.ConnectionError("timed out")
            with self.assertRaises(_KwaterDown) as caught:
                _kwater_download("https://www.data.go.kr/cmm/cmm/fileDownload.do?atchFileId=FILE_000000002531896")
        self.assertIn("K-water files were not downloaded from data.go.kr", str(caught.exception))

        response = MagicMock()
        response.raise_for_status.side_effect = requests.exceptions.HTTPError("503")
        with patch("core.flows.session") as session:
            session.return_value.get.return_value = response
            with self.assertRaises(_KwaterDown) as caught:
                _kwater_download("https://www.data.go.kr/cmm/cmm/fileDownload.do?atchFileId=FILE_000000003546079")
        self.assertIn("K-water files were not downloaded from data.go.kr", str(caught.exception))

        spec = (
            "수위관측소 코드,수위관측소 명,수계,경도,위도\n"
            "3001620,장수군(연화교),금강,127.52722222,35.78583333\n"
        )

        def get(url, timeout=None, headers=None):
            if "FILE_000000002531896" in url:
                ok = MagicMock()
                ok.content = spec.encode("utf-8")
                ok.raise_for_status.return_value = None
                return ok
            raise requests.exceptions.ConnectionError("hourly down")

        with tempfile.TemporaryDirectory() as tmp:
            with patch("core.flows.session") as session:
                session.return_value.get.side_effect = get
                with self.assertRaises(_KwaterDown):
                    _kwater_daily("3001620", date(2025, 1, 1), date(2025, 12, 31), Path(tmp), False)
                with self.assertRaises(_KwaterDown):
                    _kwater_daily("3001620", date(2025, 1, 1), date(2025, 12, 31), Path(tmp), False)
            self.assertEqual(session.return_value.get.call_count, 2)

    def test_downstream_gauge_and_recharge(self):
        from core.flows import (
            downstream_gauge,
            gauge_recharge_m_per_d,
            m_per_d_to_mm_per_yr,
            mm_per_yr_to_m_per_d,
        )

        flows = {
            "gauges": [
                {"station_id": "small", "lta": {"mean_m3s": 0.2}},
                {"station_id": "main", "agency": "eccc", "station_name": "Laurel", "lta": {"mean_m3s": 1.5}},
                {"station_id": "dry", "lta": {"mean_m3s": 0.0}},
                {"station_id": "missing", "lta": {}},
            ]
        }
        gauge = downstream_gauge(flows)
        self.assertIsNotNone(gauge)
        self.assertEqual(gauge["station_id"], "main")
        self.assertIsNone(downstream_gauge({"gauges": []}))
        self.assertIsNone(downstream_gauge(None))
        self.assertAlmostEqual(gauge_recharge_m_per_d(1.0, 86400.0), 1.0)
        self.assertAlmostEqual(m_per_d_to_mm_per_yr(1.0), 365250.0)
        self.assertAlmostEqual(mm_per_yr_to_m_per_d(365250.0), 1.0)

    def test_uniform_recharge_instructions(self):
        notes = [
            "Downstream gauge ECCC 02GA003 (Laurel Creek), mean Q=1 m3/s",
            "A_mesh=86400.000 m2; uniform recharge=1.00000000 m/d",
        ]
        with tempfile.TemporaryDirectory() as tmp:
            swf_path = Path(tmp) / "swf.instructions"
            write_climate_forcing_instructions(
                swf_path,
                mode="gauge",
                monthly=[],
                lta={},
                include_swf=True,
                outlet_rel="..\\..\\2_mesh\\R\\R.nchos.Outlet",
                observed_notes=[],
                uniform_rate=1.0,
                rate_notes=notes,
            )
            text = swf_path.read_text(encoding="utf-8")
            self.assertIn("TR", text)
            self.assertIn(f"{AVERAGE_SPINUP_DAYS:.1f}", text)
            self.assertIn("Downstream gauge ECCC 02GA003", text)
            self.assertIn("A_mesh=86400.000", text)
            self.assertRegex(text, r"swf recharge\n\s+1\.00000000\n\s+4\n")
            self.assertIn("swf critical depth", text)
            self.assertIn("R.nchos.Outlet", text)
            self.assertNotIn("cln gstr", text)
            self.assertNotIn("gwf evt", text)
            self.assertNotIn("Stream level", text)

            gwf_path = Path(tmp) / "gwf.instructions"
            write_climate_forcing_instructions(
                gwf_path,
                mode="specified",
                monthly=[],
                lta={},
                include_swf=False,
                outlet_rel=None,
                observed_notes=[],
                uniform_rate=0.001,
                rate_notes=["Specified uniform recharge=0.00100000 m/d (365.25 mm/yr) over the entire domain"],
            )
            gwf = gwf_path.read_text(encoding="utf-8")
            self.assertIn("Specified recharge", gwf)
            self.assertRegex(gwf, r"gwf recharge\n\s+0\.00100000\n\s+1\n")
            self.assertNotIn("swf recharge", gwf)
            self.assertNotIn("cln gstr", gwf)
            self.assertIn(f"{AVERAGE_SPINUP_DAYS:.1f}", gwf)

            with self.assertRaises(ValueError):
                write_climate_forcing_instructions(
                    Path(tmp) / "bad.instructions",
                    mode="gauge",
                    monthly=[],
                    lta={},
                    include_swf=True,
                    outlet_rel=None,
                    observed_notes=[],
                )


if __name__ == "__main__":
    unittest.main()
