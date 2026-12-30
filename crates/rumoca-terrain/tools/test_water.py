# SPDX-License-Identifier: Apache-2.0
"""Exercise shoreline classification without a live map server."""

from pathlib import Path
import unittest
from unittest.mock import patch

from water import Water, _classify, _banks, _axes


def square(lo, hi):
    return [(lo, lo), (hi, lo), (hi, hi), (lo, hi), (lo, lo)]


class WaterTests(unittest.TestCase):
    def test_ocean_with_island_does_not_flood_inland_water(self):
        rings = [("water", {"class": "ocean"}, 100, square(-5, 105)),
                 ("water", {"class": "ocean"}, 100, square(20, 80)[::-1]),
                 ("water", {"class": "lake"}, 100, square(40, 60))]
        mask = bytearray(5)
        with patch("water.paths", return_value=rings):
            _classify(mask, b"", list(enumerate([.1, .2, .5, .8, .9])), [(0, .5)])
        self.assertEqual(list(mask), [2, 1, 1, 2, 2])

    def test_tile_boundary_uses_the_same_owner_from_either_side(self):
        water = Water(Path("."))
        rings = [("water", {"class": "ocean"}, 100, square(-5, 105))]
        with (patch.object(water, "_tile", side_effect=lambda x, y, z: x),
              patch("water.paths", side_effect=lambda x, *_: rings if x % 2 == 0 else [])):
            left = water.read(0, 0, -4096, 0, 4096)
            right = water.read(0, 0, 0, 0, 4096)
        self.assertEqual(left[64::65], right[::65])
        self.assertEqual(set(left[64::65]), {2})
        self.assertEqual(set(left[63::65]), {1})

    def test_inland_polygon_keeps_hole_and_has_half_open_tile_bounds(self):
        rings = [("water", {"class": "ocean"}, 100, square(0, 100)),
                 ("water", {"class": "river"}, 100, square(-5, 105)),
                 ("water", {"class": "river"}, 100, square(20, 80)[::-1])]
        with patch("water.paths", return_value=rings):
            west, east = [list(_banks(b"", i, 0, 0, 0, .01, (50, 10, 100))) for i in (0, 1)]
        self.assertEqual([row[0]["rect"] for row in (west, east)],
                         [[50, 10, 100, 100], [100, 10, 150, 100]])
        self.assertTrue(west[0]["river"])
        self.assertEqual(len(west[0]["rings"]), 2)
        self.assertEqual(len(west), 1)
        self.assertEqual(west[0]["axes"], [])

    def test_bank_retains_source_direction_and_cross_cell_tangent(self):
        rings = [("water", {"class": "river"}, 100, square(0, 100)),
                 ("water", {"class": "lake"}, 100, square(40, 60))]
        lines = [("waterway", {"class": "river"}, 200, [(180, 20), (100, 100), (100, 100), (20, 180)]),
                 ("waterway", {"class": "canal"}, 100, [(30, 30), (20, 20)]),
                 ("waterway", {"class": "river", "brunnel": "tunnel"}, 100, [(1, 1), (90, 90)]),
                 ("waterway", {"class": "river"}, 100, [(130, 10), (140, 20)])]
        with patch("water.paths", side_effect=lambda _, layers, __: rings if b"water" in layers else lines):
            # Offset tile origin by +100 m east, -100 m south.
            west, east = [list(_banks(b"", 2, 1, 1, 2, .01, (x, -75, 50))) for x in (100, 150)]
        expected = [[[190, -90], [150, -50], [110, -10]], [[130, -70], [120, -80]]]
        for river, lake in (west, east):
            self.assertEqual(river["axes"], expected)
            self.assertEqual(lake["axes"], [])

    def test_confluence_and_islands_split_only_the_affected_segments(self):
        channel = [[5, 50], [15, 50], [50, 50], [85, 50], [95, 50]]
        tributary = [[-100, 10], [-30, 10], [2, 10], [6, 10]]
        axes = _axes([square(0, 100), square(30, 70)[::-1]], [tributary, channel])
        self.assertEqual(axes, [channel[:2], channel[-2:], tributary[-2:]])

    def test_waterway_does_not_fetch_extra_tiles(self):
        water = Water(Path("."))
        banks = []
        with patch.object(water, "_tile", return_value=b"") as fetch:
            water.read(0, 0, 0, 0, 4096, banks)
        fetch.assert_called_once_with(1024, 1024, 11)

    def test_offline_preserves_unknown_instead_of_forcing_land(self):
        water = Water(Path("."))
        with (patch.object(water, "_tile", side_effect=OSError("offline")),
              self.assertLogs(level="WARNING")):
            self.assertEqual(water.read(0, 0, 0, 0, 4096), bytes(65 * 65))


if __name__ == "__main__":
    unittest.main()
