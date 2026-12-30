# SPDX-License-Identifier: Apache-2.0
"""Offline checks for bridge observations, with no site-specific inputs."""

import math
import unittest

from prepare_bridge import degrees, observe


class Transect:
    """A 20 m east-west deck over water, two transverse tower shadows and a shore."""

    width = 500
    height = 200

    def load(self):
        return self

    def __getitem__(self, point):
        x, y = point
        if abs(abs(x - 250) - 100) <= 2:
            return (30,) * 3
        if x >= 400:
            return (90,) * 3
        return (130 if 90 <= y < 110 else 200,) * 3


def point(x, y):
    lon, lat = degrees(x, y)
    return dict(lon=lon, lat=lat)


def deck():
    line = [point(x, -10) for x in range(-200, 201, 10)]
    line += [point(x, 10) for x in range(200, -201, -10)]
    outer = dict(role="outer", geometry=line + [line[0]])
    return dict(type="relation", id=42, members=[outer],
                tags={"man_made": "bridge", "bridge:structure": "suspension"})


def measure(rows, image=Transect()):
    return observe(dict(elements=rows), image, [-250, -100, 250, 100])


class BridgeTest(unittest.TestCase):
    def test_rotated_deck_and_unmapped_towers(self):
        data = measure([deck()])
        self.assertAlmostEqual(data["heading"], math.pi / 2)
        self.assertEqual((data["length"], data["width"]), (400, 20))
        self.assertEqual(data["towers"], [])
        self.assertLessEqual(abs(data["imageWidth"] - 20), 2)
        self.assertEqual(len(data["imageTowers"]), 2)
        for actual, centre in zip(data["imageTowers"], [-100, 100]):
            self.assertLessEqual(abs(actual - centre), 3)

    def test_supports_and_relation_order_are_independent_of_imagery(self):
        rows = [deck(), dict(type="relation", id=51, tags={"type": "bridge", "ele": "22 m"},
                             members=[{"type": "relation", "ref": 42}])]
        for i, (x, h) in enumerate([(123, 59), (-50, 75), (125, 100), (105, 300)]):
            rows.append(dict(type="node", id=i, **point(x, 100 if h == 300 else 0),
                             tags={"tower:type": "bridge", "height": str(h)}))
        data = measure(rows)
        self.assertEqual(data, measure(list(reversed(rows))))
        self.assertEqual(data["elevation"], 22)
        self.assertEqual(data["towers"], [[-50, 75], [124, 100]])


if __name__ == "__main__":
    unittest.main()
