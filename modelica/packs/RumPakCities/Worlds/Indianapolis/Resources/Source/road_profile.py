"""Construct a measured-plan, authored-elevation road ribbon in the world ENU frame."""

import math

import numpy as np
from shapely.geometry import LineString


def ordered_centerline(ids, centerlines):
    paths = [centerlines[key] for key in ids]
    first, second = paths[:2]
    if min(math.dist(first[0], p) for p in (second[0], second[-1])) < .2:
        first = first[::-1]
    result = list(first)
    for path in paths[1:]:
        if math.dist(result[-1], path[-1]) < .2:
            path = path[::-1]
        if math.dist(result[-1], path[0]) >= .2:
            raise ValueError(f"Disconnected centerlines in deck {ids} at {result[-1]}")
        result.extend(path[1:])
    return result


def unit(direction):
    return direction / np.linalg.norm(direction)


def station_frames(points):
    segments = np.array([unit(vector) for vector in np.diff(points, axis=0)])
    edges = np.column_stack((-segments[:, 1], segments[:, 0]))
    bisectors = np.array([unit(a + b) for a, b in zip(edges[:-1], edges[1:])])
    miters = [n / np.dot(n, a) for n, a in zip(bisectors, edges)]
    return np.array([edges[0], *miters, edges[-1]])


class RoadProfile:
    def __init__(self, definition, centerlines, terrain):
        self.key = definition["id"]
        self.ids = definition["sourceCenterlineIds"]
        self.width = definition["halfWidth"]
        self.lanes = definition["lanes"]
        self.highway = definition.get("highway", False)
        self.fill_ranges = definition.get("fillRanges", ())
        self.reverse = definition.get("reverse", False)
        points = definition.get("centerline") or ordered_centerline(self.ids, centerlines)
        self.line = LineString(points)
        distance = self.line.length
        vertices = np.r_[0, np.cumsum(np.linalg.norm(np.diff(points, axis=0), axis=1))]
        # Keep source vertices and profile knots, even between regular samples.
        knots = np.asarray([k[0] for k in definition["profile"]])
        self.grade_by_north = definition.get("gradeAxis") == "north"
        profile_distances = self.profile_distances(knots, vertices)
        regular = np.arange(0, distance, 6)
        self.stations = sorted(set(round(float(value), 4) for value in (*vertices, *profile_distances, *regular)))
        self.stations[0], self.stations[-1] = 0, distance
        self.points = np.array([self.line.interpolate(t).coords[0] for t in self.stations])
        self.normals = station_frames(self.points)
        self.heights = self.profile_heights(definition["profile"], terrain)

    def profile_distances(self, knots, vertices):
        if not self.grade_by_north:
            return knots * self.line.length
        ys = [self.line.interpolate(t).y for t in vertices]
        if np.all(np.diff(ys) > 0):
            return np.interp(knots, ys, vertices)
        raise ValueError(f"{self.key} needs an increasing north axis")

    def profile_heights(self, profile, terrain):
        sampled = [terrain.height(*point) for point in self.points]
        knots = [point[0] for point in profile]
        levels = [point[1] for point in profile]
        adjusted = []
        # A null endpoint gets the surveyed height at the exact source join.
        for i, level in enumerate(levels):
            if level is None:
                level = sampled[0 if i == 0 else -1]
            adjusted.append(level)
        if not self.grade_by_north:
            coordinates = np.array(self.stations) / self.line.length
        else:
            coordinates = self.points[:, 1]
        intervals = np.clip(np.searchsorted(knots, coordinates) - 1, 0, len(knots) - 2)
        left, right = np.asarray(knots)[intervals], np.asarray(knots)[intervals + 1]
        blend = np.clip((coordinates - left) / (right - left), 0, 1)
        blend = blend * blend * (3 - 2 * blend)
        z = np.asarray(adjusted)
        profile = z[intervals] + blend * (z[intervals + 1] - z[intervals])
        if self.highway:
            # The approaches run on the existing fill before they reach the span.
            profile = np.maximum(profile, sampled)
        return np.round(profile, 5)

    def edge(self, station, offset, rise=0):
        east, north = self.points[station] + self.normals[station] * offset
        return float(east), float(north), float(self.heights[station] + rise)

    def strip(self, station, left, right, rise=0):
        return (
            self.edge(station, left, rise),
            self.edge(station + 1, left, rise),
            self.edge(station + 1, right, rise),
            self.edge(station, right, rise),
        )
