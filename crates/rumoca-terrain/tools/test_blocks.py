# SPDX-License-Identifier: Apache-2.0
"""Offline tile/path checks plus opt-in integration against versioned OpenFreeMap tiles."""
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from blocks import Blocks, _airfield, _airport, _bounds, _exterior, _tags, _ways
from vector_tile import paths


def ring(x, y):
    return [dict(lon=x + dx, lat=y + dy) for dx, dy in
            ((0, 0), (0.001, 0), (0.001, 0.001), (0, 0.001), (0, 0))]


def way(ident, points, **tags):
    return dict(type="way", id=ident, geometry=points, tags=tags)


class BlockTests(unittest.TestCase):
    def test_civic_use_picks_the_main_footprint_and_retains_ranked_tenants(self):
        main = [(10, 10), (70, 10), (70, 70), (10, 70), (10, 10)]
        drum = [(30, 30), (50, 30), (50, 50), (30, 50), (30, 30)]
        roofs = [("building", {"render_height": 22}, 1024, main),
                 ("building", {"render_height": 28}, 1024, drum)]
        uses = [
            ("poi", {"class": "shop", "subclass": "bakery", "name": "Bakes"}, 1024, [(18, 15)]),
            ("poi", {"class": "town_hall", "subclass": "courthouse", "name": "Court"}, 1024, [(40, 40)]),
            ("poi", {"class": "cafe", "access": "private", "name": "Staff"}, 1024, [(56, 25)]),
        ]
        result = []
        for index, ordering in enumerate((uses, uses[::-1])):
            with patch("blocks.paths", return_value=roofs + ordering):
                hall, tower = _ways(0, 0, bytes([index]), (0, 0, 1, 1))
            self.assertNotIn("amenity", tower["tags"])
            self.assertEqual(hall["tags"]["amenity"], "courthouse")
            self.assertEqual(hall["tags"]["name"], "Court")
            tenants = json.loads(hall["tags"]["tenants"])
            self.assertEqual(len(tenants), 3)
            self.assertIn("poi:lon", tenants[0])
            self.assertTrue(any(t.get("access") == "private" for t in tenants))
            self.assertTrue(any(t.get("shop") == "bakery" for t in tenants))
            result.append(hall)
        self.assertEqual(result[0], result[1])

    def test_parking_poi_matches_only_its_containing_footprint(self):
        outline = [(0, 0), (40, 0), (40, 12), (10, 12), (10, 40), (0, 40), (0, 0)]
        props = dict(render_height=5)
        source = [
            ("building", props, 1024, outline),
            ("building", props, 1024, [(x + 100, y) for x, y in outline]),
            ("poi", {"class": "parking", "subclass": "parking"}, 2048, [(38, 10)]),
            ("poi", {"class": "parking"}, 1024, [(120, 20)]),  # Outside the L-shaped wall.
        ]
        with patch("blocks.paths", return_value=source):
            garage, adjacent = _ways(0, 0, b"parking-test", (0, 0, 1, 1))
        self.assertEqual(garage["tags"]["amenity"], "parking")
        self.assertEqual(adjacent["tags"], {"building": "yes"})
        self.assertEqual(_tags("building", {"parking": "multi-storey", "parking:levels": 5}),
                         {"building": "yes", "parking": "multi-storey", "parking:levels": "5"})

    def test_ksfo_airport_ways_replace_only_the_same_vector_footprint(self):
        bounds = _bounds(37.616, -122.385, -512, -512, 1024)
        points = ring(-122.386, 37.616)
        entries = {
            21: way(21, ring(-122.38599, 37.616), building="yes"),
            22: way(22, ring(-122.388, 37.616), building="yes"),
        }
        richer = [way(90, points, aeroway="terminal", name="Boarding"),
                  way(91, points[:2], aeroway="taxiway"),
                  way(92, ring(-123, 37), building="yes")]
        _airport(entries, json.dumps({"elements": richer}), bounds)
        self.assertEqual(set(entries), {22, 90, 91})
        self.assertEqual(entries[90]["tags"]["building"], "terminal")

    def test_frontage_includes_local_public_streets_only(self):
        rows = [("transportation", {"class": "minor"}, 1000, [(0, 0), (500, 500)]),
                ("transportation", {"class": "primary"}, 1000, [(215, 150), (215, 100)]),
                ("transportation", {"class": "secondary"}, 1000, [(300, 300), (900, 300)])]
        for attrs in ({"class": "rail"}, {"class": "footway"}, {"class": "motorway"},
                      {"class": "minor", "brunnel": "bridge"}, {"class": "primary", "ramp": 1},
                      {"class": "minor", "access": "private"}, {"class": "minor", "brunnel": "tunnel"}):
            rows.append(("transportation", attrs, 1000, [(0, 0), (200, 200)]))
        with patch("blocks.paths", return_value=rows) as decode:
            lines = list(_ways(0, 0, b"frontage", (0, 0, .2, .2)))
        self.assertIn(b"transportation", decode.call_args.args[1])
        self.assertEqual([w["tags"] for w in lines], [{"highway": "residential"}, {"highway": "primary"}])
        self.assertTrue(all(len(w["geometry"]) == 2 for w in lines))

    @patch("blocks._get", side_effect=AssertionError("unexpected request"))
    def test_nearby_extracts_merge_once_by_revision_and_way(self, request):
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            blocks = Blocks(root)
            blocks.template = "offline"
            args = (37.616, -122.385, -512, -512, 1024)
            left, right = root / "a.osm.json", root / "b.osm.json"
            roof = ring(-122.386, 37.616)
            apron = ring(-122.383, 37.615)
            left.write_text(json.dumps({"elements": [
                way(1, roof, aeroway="hangar"), way(2, apron, aeroway="apron")]}))
            rows = [way(1, roof, aeroway="hangar", name="Hangar A"),
                    way(3, apron[:2], aeroway="taxiway"),
                    way(4, ring(-123, 37), aeroway="terminal")]
            right.write_text(json.dumps({"elements": rows}))
            with patch.object(blocks, "_tile", return_value=b""), patch("blocks._airfield", wraps=_airfield) as index:
                def page(fields):
                    return blocks.read(*args, airport=fields)

                with ThreadPoolExecutor(max_workers=4) as pool:
                    results = list(pool.map(page, [(left, right), (right, left), (left, right, left)]))
                self.assertEqual(len(set(results)), 1)
                self.assertEqual(page((left,)), page(left))
                self.assertEqual(page(()), page(None))
                self.assertEqual(page((left, root / "runway.passing.json")), page(left))
                self.assertEqual(index.call_count, 2)
                features = json.loads(results[0].read_bytes())["elements"]
                self.assertEqual([w["id"] for w in features], [1, 2, 3])
                self.assertEqual(features[0]["tags"], {"aeroway": "hangar", "building": "hangar", "name": "Hangar A"})
                rows[0]["tags"]["name"] = "Hangar B"
                replacement = root / "next.json"
                replacement.write_text(json.dumps({"elements": rows}))
                replacement.replace(right)
                revised = page((left, right))
                self.assertNotEqual(revised, results[0])
                self.assertEqual(index.call_count, 3)
                self.assertEqual(json.loads(revised.read_bytes())["elements"][0]["tags"]["name"], "Hangar B")
            request.assert_not_called()

    def test_grid_halo_and_holes_do_not_create_more_buildings(self):
        rectangle = [(-4, 4), (8, 4), (8, 9), (-4, 9), (-4, 4)]
        clipped = _exterior(rectangle, 10)
        self.assertEqual(clipped, [(0, 4), (8, 4), (8, 9), (0, 9), (0, 4)])
        self.assertEqual(_exterior(list(reversed(rectangle)), 10), [])
        self.assertIsNone(_tags("building", dict(render_height=15, hide_3d=True)))
        self.assertEqual(_tags("building", dict(render_height=55))["height"], "55")

    def test_truncated_mvt_is_rejected(self):
        with self.assertRaises(ValueError):
            list(paths(b"\x1a\x81\x01"))

    def test_shared_atomic_cache_and_airport_revision(self):
        with tempfile.TemporaryDirectory() as folder:
            b = Blocks(Path(folder))
            b.template = "https://example.invalid/{z}/{x}/{y}.pbf"
            args = (37.79, -122.4, 0, 0, 10)
            with patch("blocks._get", return_value=b"") as request:
                with ThreadPoolExecutor(max_workers=6) as pool:
                    results = list(pool.map(lambda _: b.read(*args), range(6)))
                self.assertEqual(request.call_count, 1)
                self.assertEqual(len(set(results)), 1)
                airport = Path(folder) / "airport.json"
                airport.write_text('{"elements":[]}')
                revision = b.read(*args, airport=airport)
                self.assertNotEqual(revision, results[0])
                self.assertEqual(request.call_count, 1)

    @unittest.skipUnless(os.environ.get("RUMOCA_BLOCK_TEST_CACHE"), "requires network or local MVT cache")
    def test_ksfo_and_san_francisco(self):
        b = Blocks(Path(os.environ["RUMOCA_BLOCK_TEST_CACHE"]))
        for lat, lon, minimum in [(37.616, -122.385, 10), (37.79, -122.4, 100)]:
            result = b.read(lat, lon, -512, -512, 1024)
            ways = json.loads(result.read_bytes())["elements"]
            buildings = [w for w in ways if "building" in w["tags"]]
            self.assertGreater(len(buildings), minimum)
            self.assertEqual(len(set(w["id"] for w in ways)), len(ways))
            self.assertTrue(all(w["geometry"][0] == w["geometry"][-1] for w in buildings))
            with patch("blocks._get", side_effect=AssertionError("unexpected request")):
                self.assertEqual(b.read(lat, lon, -512, -512, 1024), result)


if __name__ == "__main__":
    unittest.main()
