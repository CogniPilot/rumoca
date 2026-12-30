# SPDX-License-Identifier: Apache-2.0
"""Mapped paths use one owner independently of the departure chart."""
import math
import unittest

from crossings import paths, projector, terrain_cells
from streets import _tags


def bridge(role, *points, **tags):
    geometry = [dict(lon=math.degrees(x / 6378137),
                     lat=math.degrees(math.atan(math.sinh(y / 6378137)))) for x, y in points]
    return dict(tags={'highway': role, 'bridge': 'yes', **tags}, geometry=geometry)


class CrossingTests(unittest.TestCase):
    def test_shared_projector_returns_east_and_north(self):
        origin = dict(latitude=40, longitude=-87)
        local = projector(origin)
        self.assertEqual(local(dict(lat=40, lon=-87)), [0., 0.])
        east, north = local(dict(lat=40.001, lon=-87.001))
        self.assertAlmostEqual(east, -85.276, places=2)
        self.assertAlmostEqual(north, 111.32, places=2)

    def test_opposite_split_carriageway_consumes_only_its_walk(self):
        ways = [bridge('primary', (340, -100), (190, -100)),
                bridge('primary', (190, -100), (40, -100)),
                bridge('footway', (36, -105), (275, -106), (333, -106)),
                bridge('cycleway', (41, -75), (339, -75)),
                bridge('footway', (200, -130), (200, -80))]
        origin = dict(latitude=0, longitude=0)
        for inputs in (ways, reversed(ways)):
            selected = list(paths(origin, inputs, 0, 0, 1024))
            self.assertCountEqual([(p['shared'], round(math.dist(*p['points']))) for p in selected],
                                  [(True, 298), (False, 50)])

    def test_overlapping_segments_do_not_double_count_or_replace_a_separate_crossing(self):
        ways = [bridge('secondary', (10, -50), (70, -50)),
                bridge('secondary', (70, -60), (10, -60)),
                bridge('footway', (10, -55), (110, -55))]
        origin = dict(latitude=0, longitude=0)
        self.assertEqual(len(list(paths(origin, ways, 0, 0, 1024))), 1)
        ways.append(bridge('secondary', (70, -50), (110, -50), bridge='no'))
        self.assertEqual(len(list(paths(origin, ways, 0, 0, 1024))), 1)

    def test_explicit_carriageway_width_includes_walk_and_preserves_detached_bridge(self):
        road = bridge('primary', (10, -10), (80, -10), width='14m')
        ways = [road, bridge('footway', (10, -19), (80, -19)),
                bridge('footway', (10, -25), (80, -25))]
        result = list(paths(dict(latitude=0, longitude=0), ways, 0, 0, 1024))
        self.assertEqual(len(result), 1)
        self.assertAlmostEqual(result[0]['points'][0][1], -25.)

    def test_shared_path_keeps_tags_and_both_banks(self):
        tags = _tags(dict(brunnel='bridge', **{'class': 'path', 'subclass': 'cycleway', 'width': '7m'}))
        way = dict(tags=tags, geometry=[dict(lat=0, lon=-.001), dict(lat=0, lon=.001)])
        for lon in (0, -.012, .009):
            origin = dict(latitude=0, longitude=lon)
            bridges = [line for i in range(-3, 3) for line in paths(origin, [way], i, 0, 1024)]
            self.assertEqual(len(bridges), 1)
            bridge = bridges[0]
            self.assertTrue(bridge['shared'])
            self.assertEqual(bridge['width'], 7)
            self.assertAlmostEqual(math.dist(*bridge['points']), 222.639, places=3)
            if lon == 0:
                self.assertEqual(terrain_cells(bridges, 4096), [(-1, 0), (0, 0)])

    def test_tunnels_and_ordinary_streets_have_no_footbridge(self):
        self.assertIsNone(_tags({'class': 'path', 'subclass': 'cycleway', 'brunnel': 'tunnel'}))
        ways = [dict(tags={'highway': 'primary', 'bridge': 'yes'}), dict(tags={'highway': 'path'})]
        self.assertEqual(list(paths(dict(latitude=30, longitude=10), ways, 0, 0, 1024)), [])
