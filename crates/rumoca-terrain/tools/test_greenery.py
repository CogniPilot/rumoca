# SPDX-License-Identifier: Apache-2.0
"""Check mapped vegetation sources without contacting a vector tile server."""

from pathlib import Path
import unittest
from unittest.mock import patch

from greenery import Greenery, _class


class GreeneryTests(unittest.TestCase):
    def test_park_subclass_plants_trees_but_plain_grass_remains_open(self):
        self.assertEqual(_class("landcover", {"class": "grass", "subclass": "park"}), (3, 0))
        self.assertEqual(_class("landcover", {"class": "grass", "subclass": "grass"}), (1, 0))
        self.assertEqual(_class("landuse", {"class": "commercial"}), (0, 0))

    def test_paving_and_water_have_priority_over_planting(self):
        wood, _ = _class("landcover", {"class": "wood"})
        for layer, kind in [("water", "river"), ("aeroway", "apron"), ("building", "")]:
            label, margin = _class(layer, {"class": kind})
            self.assertGreater(label, wood)
            self.assertGreater(margin, 0)
        self.assertEqual(_class("transportation", {"class": "minor", "brunnel": "tunnel"}), (0, 0))

    def test_runway_exclusion_follows_departure_even_if_vector_tile_is_empty(self):
        source = Greenery(Path("."), "unused")
        departures = [{"east": 300, "north": 100, "length": 600, "heading": 90, "width": 42}]
        origin = {"latitude": 36, "longitude": -122, "departures": departures}
        grid = {"west": 0, "south": -1024}
        with patch.object(source, "_index", return_value=[]):
            entries = list(source._paths(origin, grid, 1024))
        self.assertEqual(len(entries), 1)
        label, role, width, (start, end) = entries[0]
        self.assertEqual((label, role, width, start), (0, 5, 42, [300, 924]))
        self.assertAlmostEqual(end[0], 900)
        self.assertAlmostEqual(end[1], 924)
