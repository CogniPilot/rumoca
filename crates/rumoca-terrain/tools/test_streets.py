# SPDX-License-Identifier: Apache-2.0
"""Mapping of walking and bicycle paths to the streamed street recipe."""
import math
import unittest
from unittest.mock import patch

from neural_earth import Earth, GROUND
from streets import _areas, _roundabouts, _tags


class PathTests(unittest.TestCase):
    def test_plazas_and_pitches_bind_metadata_across_tile_extents(self):
        outline = [(0, 0), (50, 0), (50, 50), (0, 50), (0, 0)]
        polygons = [
            ("transportation", {"class": "path", "subclass": "pedestrian"}, 100, outline),
            ("landuse", {"class": "pitch"}, 100, outline),
            ("landuse", {"class": "pitch"}, 100, list(reversed(outline))),
        ]
        points = [
            ("poi", {"class": "pitch", "subclass": "soccer", "name": "Park"}, 1000, [(300, 300)]),
            ("poi", {"class": "pitch", "subclass": "tennis"}, 1000, [(600, 600)]),
            ("poi", {"class": "ice_rink"}, 1000, [(820, 480)]),
            ("poi", {"class": "fountain"}, 1000, [(220, 90), (-10, 90)]),
            ("poi", {"class": "grocery", "subclass": "marketplace"}, 1000, [(90, 90)]),
        ]
        with patch("streets.paths", side_effect=lambda _, layers, kinds: points if kinds == (1,) else polygons):
            plaza, pitch, rink, fountain, market = _areas(b"venue-fixture")
        self.assertEqual(plaza[2], {"highway": "pedestrian", "area": "yes"})
        self.assertEqual(pitch[2], {"leisure": "pitch", "area": "yes", "name": "Park", "sport": "soccer"})
        self.assertEqual(rink, (1, [(.82, .48)], {"leisure": "ice_rink"}))
        self.assertEqual(fountain, (1, [(.22, .09)], {"amenity": "fountain"}))
        self.assertEqual(market[2], {"amenity": "marketplace"})
        _roundabouts({0: {"tags": rink[2]}, 1: {"tags": plaza[2]}})

    def test_abutment_fetches_only_the_four_samples_at_the_far_bank(self):
        class Ground:
            def elevation_grid(self, key, x, z):
                return dict(west=x*GROUND, south=z*GROUND, step=GROUND//2, side=3,
                            heights=list(range(9)))

        grid = Earth.abutment(Ground(), 'test', -1, -GROUND-1)
        self.assertEqual(grid, dict(west=-GROUND//2, south=GROUND, side=2,
                                    step=GROUND//2, heights=[1, 2, 4, 5]))
        grid = Earth.abutment(Ground(), 'test', GROUND, GROUND)
        self.assertEqual(grid['heights'], [0, 1, 3, 4])
        self.assertEqual((grid['west'], grid['south']), (GROUND, -GROUND))

    def test_foot_and_bicycle_paths_preserve_physical_attributes(self):
        for role in ("pedestrian", "footway", "cycleway", "steps", "path"):
            tags = _tags({"class": "path", "subclass": role, "width": 2.25, "surface": "paved"})
            self.assertEqual(tags, {"highway": role, "width": "2.25", "surface": "paved"})
        self.assertEqual(_tags({"class": "cycleway", "oneway": 1}),
                         {"highway": "cycleway", "oneway": "1"})
        self.assertEqual(_tags({"class": "path", "surface": "unpaved"}),
                         {"highway": "path", "surface": "unpaved"})

    def test_path_bridge_retains_its_separate_route(self):
        source = {"class": "path", "subclass": "footway", "width": 3}
        self.assertEqual(_tags(dict(source, brunnel="bridge")),
                         {"highway": "footway", "bridge": "yes", "width": "3"})
        self.assertIsNone(_tags(dict(source, brunnel="tunnel")))
        self.assertIsNone(_tags(dict(source, subclass="platform")))

    def test_mapped_walkways_and_junctions_survive_detail_tiles(self):
        fields = dict(layer=1, step_count=11, incline="up", handrail="left", width=2.3)
        steps = _tags(dict(fields, **{"class": "path", "subclass": "steps", "brunnel": "bridge"}))
        self.assertEqual(steps, dict(highway="steps", bridge="yes", layer="1", step_count="11",
                                     incline="up", handrail="left", width="2.3"))
        self.assertEqual(_tags({"class": "path", "subclass": "sidewalk"}),
                         dict(highway="footway", footway="sidewalk"))
        path = {"class": "path", "subclass": "cycleway", "cycleway": "crossing",
                "crossing:markings": "zebra", "crossing:signals": False, "foot": "designated"}
        self.assertEqual(_tags(path), {"highway": "cycleway", "cycleway": "crossing",
                                       "crossing:markings": "zebra", "crossing:signals": "no",
                                       "foot": "designated"})
        road = {"class": "primary", "junction": "roundabout", "sidewalk:left": "no",
                "sidewalk:right": "separate", "lanes": 2}
        self.assertEqual(_tags(road), {"highway": "primary", "junction": "roundabout",
                                       "sidewalk:left": "no", "sidewalk:right": "separate",
                                       "lanes": "2", "oneway": "yes"})
        self.assertEqual(_tags(dict(road, oneway=0))["oneway"], "0")
        self.assertEqual(_tags({"class": "primary", "ramp": 1}), {"highway": "primary_link"})

    def test_only_directed_circular_junctions_are_reconstructed(self):
        def loop(radius=20, stretch=1, exits=2):
            def point(x, y):
                return {"lon": math.degrees(x / 6378137), "lat": math.degrees(y / 6378137)}

            vertices = [point(radius * math.cos(i * math.pi / 8),
                              stretch * radius * math.sin(i * math.pi / 8)) for i in range(16)]
            vertices.append(vertices[0])
            ways = {i: {"geometry": vertices[i*4:i*4+5], "tags": {"highway": "secondary", "oneway": "1"}}
                    for i in range(4)}
            for i in range(exits):
                ways[4+i] = {"geometry": [vertices[8*i], point(100 * (1 - 2*i), 0)],
                             "tags": {"highway": "primary"}}
            return ways

        ring = loop()
        ring[1]["geometry"].reverse()
        ring[1]["tags"]["oneway"] = "-1"
        _roundabouts(ring)
        self.assertEqual([i for i, w in ring.items() if w["tags"].get("junction") == "roundabout"],
                         [0, 1, 2, 3])
        conflicting, motorway, wrong_way = loop(), loop(), loop()
        conflicting[0]["tags"]["junction"] = "circular"
        motorway[0]["tags"]["highway"] = "motorway"
        wrong_way[0]["tags"]["oneway"] = "no"
        for ways in (loop(exits=1), loop(stretch=3), loop(radius=120), conflicting, motorway, wrong_way):
            _roundabouts(ways)
            self.assertFalse(any(w["tags"].get("junction") == "roundabout" for w in ways.values()))


if __name__ == "__main__":
    unittest.main()
