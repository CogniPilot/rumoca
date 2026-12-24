"""Read the surveyed water footprints and connect their surfaces to the existing terrain."""

import json

import numpy as np

from shapely import STRtree
from shapely.affinity import translate
from shapely.geometry import shape


class Water:
    def __init__(self, row, origin):
        self.outline = translate(shape(row["geometry"]), -origin[0], -origin[1])
        self.bank = row["bank"]
        self.north, self.datum, self.grade = row["level"]
        self.north -= origin[1]
        self.datum -= origin[2]
        self.stations = np.asarray(row.get("stations", ()), dtype=float).reshape(-1, 2)
        self.stations -= origin[1:]

    def elevation(self, _east, north):
        if len(self.stations):
            return float(np.interp(north, self.stations[:, 0], self.stations[:, 1]))
        return self.datum + self.grade * (north - self.north)


def load_water(source, origin):
    rows = json.loads((source / "water.json").read_text())["features"]
    waters = [Water(row, origin) for row in rows]
    return waters, STRtree([water.outline for water in waters])


def shore_segments(geometry):
    if geometry.geom_type == "LineString":
        points = list(geometry.coords)
        yield from zip(points, points[1:])
    elif hasattr(geometry, "geoms"):
        for part in geometry.geoms:
            yield from shore_segments(part)


def bank_face(scene, material, left, right, water_left, water_right):
    offset_left = left[1] - water_left[1]
    offset_right = right[1] - water_right[1]
    if offset_left * offset_right >= 0:
        scene.quad(material, [left, right, water_right, water_left])
        return
    # If the terrain crosses the surface, the two halves meet at one point.
    fraction = offset_left / (offset_left - offset_right)
    meeting = tuple(a + (b - a) * fraction for a, b in zip(left, right))
    scene.triangle(material, [left, meeting, water_left])
    scene.triangle(material, [meeting, right, water_right])


def draw_bank(scene, terrain, water, edge):
    seen = set()
    for index in terrain.triangle_index.query(edge, predicate="intersects"):
        for a, b in shore_segments(edge.intersection(terrain.triangle_index.geometries[index])):
            segment = tuple(sorted((a, b)))
            if segment in seen:
                continue
            seen.add(segment)
            ground_a, ground_b = terrain.height(*a), terrain.height(*b)
            level_a, level_b = water.elevation(*a), water.elevation(*b)
            if max(abs(ground_a - level_a), abs(ground_b - level_b)) < .005:
                continue
            bank_face(scene, water.bank, (a[0], ground_a, -a[1]), (b[0], ground_b, -b[1]),
                      (a[0], level_a, -a[1]), (b[0], level_b, -b[1]))
