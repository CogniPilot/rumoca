# SPDX-License-Identifier: Apache-2.0
"""Offline airport directory and map fallback regressions."""

from concurrent.futures import ThreadPoolExecutor
import json
import math
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from airports import Airports, _rows


class DirectoryTest(unittest.TestCase):
    def setUp(self):
        cache = tempfile.TemporaryDirectory()
        self.addCleanup(cache.cleanup)
        self.cache = Path(cache.name)
        (self.cache / "airports.csv").write_text(
            "ident,type,name,latitude_deg,longitude_deg,elevation_ft,icao_code,iata_code,gps_code,municipality\n"
            "XYAB,large_airport,São Oeste,5,-44,100,XYAB,XAB,XYAB,Metro\n"
            "XYAC,large_airport,São Este,6,-44,20,XYAC,XAC,XYAC,Metro\n"
            "XOLD,closed,São Velho,6,-44,20,XOLD,OLD,XOLD,Metro\n", encoding="utf8")
        (self.cache / "runways.csv").write_text(
            "id,airport_ident,closed,length_ft,width_ft,surface,le_ident,le_latitude_deg,le_longitude_deg,"
            "le_displaced_threshold_ft,he_ident,he_latitude_deg,he_longitude_deg,he_displaced_threshold_ft\n"
            "9,XYAB,0,4000,100,ASP,09L,5,-44,400,27R,5,-43.99,\n"
            "8,XYAB,1,4000,100,ASP,09R,5,-44,,27L,5,-43.99,\n")
        self.directory = Airports(self.cache)

    def test_alias_search_and_errors(self):
        self.assertEqual(len(self.directory.search("sao")), 2)
        self.assertEqual(self.directory.search("XaB")[0], dict(
            name="São Oeste", code="XYAB", iata="XAB", latitude=5, longitude=-44))
        with self.assertRaisesRegex(ValueError, "Ambiguous"):
            self.directory.resolve("são")
        with self.assertRaisesRegex(ValueError, "Unknown"):
            self.directory.resolve("../XOLD")

    @patch("airports._request", side_effect=AssertionError("Unexpected request"))
    def test_nearby_uses_half_open_chart_coordinates(self, fetch):
        nearby = self.directory.nearby
        self.assertEqual(nearby(5, -44, 0, 0, 4096), ["XYAB"])
        self.assertEqual(nearby(5, -44, -4096, 0, 4096), [])
        self.assertEqual(nearby(5, -44, 0, -4096, 4096), [])
        # A user approaching from the north-east of the airport.
        scale = 6378137 * math.cos(math.radians(6))
        x = (math.radians(-44) - math.radians(-43)) * scale
        z = (math.asinh(math.tan(math.radians(6))) - math.asinh(math.tan(math.radians(5)))) * scale
        self.assertEqual(nearby(6, -43, x, z, 1), ["XYAB"])
        self.assertEqual(nearby(6, -43, x - 1, z, 1), [])
        self.assertEqual(nearby(6, -43, x, z - 1, 1), [])
        for bad in (0, -1, math.inf, math.nan):
            with self.assertRaises(ValueError):
                nearby(5, -44, 0, 0, bad)
        fetch.assert_not_called()

    @patch("airports._request", side_effect=AssertionError("Unexpected request"))
    def test_nearby_only_lists_active_landside_airports_with_usable_pavement(self, fetch):
        with (self.cache / "airports.csv").open("a") as airports:
            for code, kind in (("HEL", "heliport"), ("SEA", "seaplane_base"),
                               ("XA", "small_airport"), ("XB", "medium_airport"),
                               ("XC", "small_airport"), ("XD", "small_airport")):
                airports.write(f"{code},{kind},{code},5,-44,100,,,,\n")
        with (self.cache / "runways.csv").open("a") as runways:
            for index, (code, surface) in enumerate((
                ("HEL", "ASP"), ("SEA", "CON"), ("XA", "GRS"), ("XB", "CON"),
                ("XC", "GRVL"), ("XOLD", "CON"), ("XD", "ASP"), ("XYAC", "ASP"),
            )):
                closed = int(code == "XD")
                runways.write(f"{index},{code},{closed},4000,100,{surface},09,5,-44,,27,5,-43.99,\n")
        directory = Airports(self.cache)
        self.assertEqual(directory.nearby(6, -44, 0, 0, 120_000), ["XB", "XYAB", "XYAC"])
        for code in ("HEL", "SEA", "XA", "XC", "XD", "XOLD", "XAB", "../XYAB"):
            with self.assertRaises(ValueError):
                directory.passing(code)
        self.assertEqual(list(self.cache.glob("*.json")), [])
        fetch.assert_not_called()

    @patch("airports._rows", wraps=_rows)
    def test_parallel_pages_index_runways_once(self, rows):
        self.assertEqual(self.directory.nearby(15, 35, 0, 0, 1024), [])
        rows.assert_not_called()
        with ThreadPoolExecutor(max_workers=5) as pool:
            results = list(pool.map(lambda _: self.directory.nearby(5, -44, 0, 0, 1024), range(20)))
        self.assertEqual(results, [["XYAB"]] * 20)
        rows.assert_called_once_with(self.cache, "runways.csv")

    @patch("airports._request")
    def test_passing_is_offline_and_does_not_suppress_explicit_map_selection(self, fetch):
        result = self.directory.passing("XYAB")
        self.assertEqual(result, (5, -44, 30.48, self.cache / "XYAB.passing.json"))
        self.assertEqual(self.directory.passing("XYAB"), result)
        self.assertFalse((self.cache / "XYAB.runways.json").exists())
        usable, extension = json.loads(result[-1].read_bytes())["elements"]
        self.assertEqual(usable["tags"]["ref"], "09L/27R")
        self.assertEqual(usable["geometry"][0], extension["geometry"][1])
        with self.assertRaisesRegex(ValueError, "No usable paved runway"):
            self.directory.passing("XYAC")
        fetch.assert_not_called()
        fetch.return_value = json.dumps({"elements": [usable]}).encode()
        self.assertEqual(self.directory.resolve("XAB")[-1], self.cache / "XYAB.osm.json")
        self.assertEqual(self.directory.passing("XYAB")[-1], self.cache / "XYAB.osm.json")
        fetch.assert_called_once()

    @patch("airports._request", side_effect=OSError("offline"))
    def test_offline_pavement_excludes_closed_runway_and_splits_displacement(self, fetch):
        lat, lon, elevation, path = self.directory.resolve("sao oeste")
        self.assertEqual((lat, lon, elevation), (5, -44, 30.48))
        self.assertIn("timeout:", fetch.call_args.args[1])
        usable, extension = json.loads(path.read_text())["elements"]
        self.assertEqual(usable["tags"]["ref"], "09L/27R")
        self.assertEqual(extension["tags"]["runway"], "displaced_threshold")
        self.assertAlmostEqual(usable["geometry"][0]["lon"], -43.999)
        self.assertEqual(usable["geometry"][0], extension["geometry"][1])
        self.assertEqual(self.directory.resolve("XYAB")[-1], path)
        self.assertEqual(self.directory.passing("XYAB")[-1], path)
        fetch.assert_called_once()
        with self.assertRaisesRegex(ValueError, "No usable runway"):
            self.directory.resolve("XYAC")

    @patch("airports._request")
    def test_map_is_fetched_only_on_first_selection(self, fetch):
        fetch.return_value = json.dumps({"elements": [
            {"type":"way", "tags":{"aeroway":"runway"},
             "geometry":[{"lat":5,"lon":-44},{"lat":5,"lon":-43.99}]}]}).encode()
        self.directory.search("XAB")
        fetch.assert_not_called()
        result = self.directory.resolve("XAB")
        self.assertEqual(result, self.directory.resolve("XYAB"))
        self.assertEqual(result[-1].read_bytes(), fetch.return_value)
        fetch.assert_called_once()


if __name__ == "__main__":
    unittest.main()
