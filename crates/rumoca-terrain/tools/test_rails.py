# SPDX-License-Identifier: Apache-2.0
"""Pinned tile extraction and empty-cell fast path, without network access."""
import unittest
from unittest.mock import patch

from rails import Rails, _features


class RailwayTests(unittest.TestCase):
    @patch("rails.paths")
    def test_filters_active_lines_and_clips_source_overlap(self, paths):
        def line(props):
            return "transportation", props, 100, [(-5, 20), (110, 20)]

        paths.side_effect = [
            [line({"class": "rail", "gauge": "1000", "brunnel": "bridge"}),
             line({"class": "rail", "brunnel": "tunnel"}),
             line({"class": "path", "subclass": "platform", "width": 4}),
             line({"class": "minor"})],
            [("poi", {"class": "railway", "subclass": "station"}, 100, [(4, 8), (102, 8)]),
             ("poi", {"class": "bus", "subclass": "station"}, 100, [(10, 20)])],
        ]
        rail, platform, stop = _features(b"tile")
        self.assertTrue(rail[0]["bridge"])
        self.assertEqual(rail[0]["gauge"], 1000)
        self.assertEqual(rail[2], [(0, 20), (100, 20)])
        self.assertTrue(platform[0]["platform"])
        self.assertEqual(platform[0]["width"], 4)
        self.assertEqual(stop, (None, 100, [(4, 8)]))

    def test_reuse_the_same_enu_positions_in_adjoining_cells(self):
        rail = Rails(".", "terrain")
        origin = dict(latitude=0, longitude=0)
        geometry = [(None, 4096, [(1720, 10)])]
        with patch.object(rail, "_index", side_effect=lambda x, y: geometry if (x, y) == (8192, 8192) else []):
            a = rail.observation(origin, dict(west=0, south=0), 1024)
            b = rail.observation(origin, dict(west=1024, south=0), 1024)
        self.assertEqual(a["stations"], b["stations"])
        east, north = a["stations"][0]
        self.assertAlmostEqual(east, 1027.15, delta=0.1)
        self.assertLess(north, 0)

    def test_empty_page_skips_building_query_and_generator(self):
        rail = Rails(".", "terrain")
        with patch.object(rail, "_index", return_value=[]):
            self.assertEqual(rail.read(dict(latitude=5, longitude=10), dict(west=0, south=0),
                                       1024, lambda: self.fail("loaded buildings")), b"")


if __name__ == "__main__":
    unittest.main()
