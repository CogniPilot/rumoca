# SPDX-License-Identifier: Apache-2.0
"""Extract bridge observations from Overpass out geom and a north-up EPSG:3857 image.

The output frame is centred on the mapped deck. Station increases along the
heading (radians clockwise from north), transverse distance to its right.
Lengths are local metres. An absent measurement is zero or an empty list.
"""

import argparse
import json
import math
import re
from dataclasses import dataclass
from pathlib import Path
from statistics import median

from PIL import Image

R = 6378137.0


def project(point):
    lon, lat = math.radians(point["lon"]), math.radians(point["lat"])
    return R * lon, R * math.asinh(math.tan(lat))


def degrees(x, y):
    return math.degrees(x / R), math.degrees(math.atan(math.sinh(y / R)))


def metres(raw):
    value = re.fullmatch(r"(\d+(?:\.\d+)?)\s*(m|ft|')?", str(raw).strip())
    if not value:
        return 0.0
    return float(value[1]) * (0.3048 if value[2] in ("ft", "'") else 1)


def shape(row):
    if row["type"] == "node":
        return [project(row)]
    if row["type"] == "relation":
        parts = [m["geometry"] for m in row["members"] if m["role"] == "outer" and m.get("geometry")]
        return [project(p) for part in parts for p in part]
    return list(map(project, row.get("geometry", [])))


@dataclass(frozen=True)
class Deck:
    x: float
    y: float
    heading: float
    length: float
    width: float

    @property
    def scale(self):
        return 1 / math.cosh(self.y / R)

    def local(self, x, y):
        u, v = (x - self.x) * self.scale, (y - self.y) * self.scale
        a, b = math.sin(self.heading), math.cos(self.heading)
        return u * a + v * b, u * b - v * a


def footprint(points, width):
    # A long edge avoids giving a densely mapped end of the structure excess weight.
    p, q = max(zip(points, points[1:]), key=lambda edge: math.dist(*edge))
    if p == q:
        raise ValueError("Degenerate bridge outline")
    if (p[1], p[0]) > (q[1], q[0]):
        p, q = q, p
    h = math.atan2(q[0] - p[0], q[1] - p[1])
    a, b = math.sin(h), math.cos(h)
    u, v = zip(*((x * a + y * b, x * b - y * a) for x, y in points))
    # The end face can be longer than a single segment of a finely divided side.
    if max(v) - min(v) > max(u) - min(u):
        direction = 1 if h <= 0 else -1
        h += direction * math.pi / 2
        a, b = b * direction, -a * direction
        u, v = [t * direction for t in v], [-s * direction for s in u]
    along, across = (min(u) + max(u)) / 2, (min(v) + max(v)) / 2
    x, y = along * a + across * b, along * b - across * a
    scale = 1 / math.cosh(y / R)
    if not width and points[0] == points[-1]:
        width = (max(v) - min(v)) * scale
    return Deck(x, y, h, (max(u) - min(u)) * scale, width)


def select(rows, name):
    candidates = []
    for row in rows:
        tags = row.get("tags", {})
        if name and name not in (tags.get("name"), tags.get("bridge:name")):
            continue
        area = tags.get("man_made") == "bridge"
        if not area and tags.get("bridge", "no") == "no":
            continue
        points = shape(row)
        if len(points) < 2:
            continue
        deck = footprint(points, metres(tags.get("width")))
        candidates.append(((area, deck.length, -row["id"]), deck, row))
    if not candidates:
        raise ValueError("No matching bridge deck or centreline")
    _, deck, row = max(candidates, key=lambda item: item[0])
    tags = {}
    for parent in rows:
        if parent.get("tags", {}).get("type") != "bridge":
            continue
        if any((m["type"], m["ref"]) == (row["type"], row["id"]) for m in parent["members"]):
            tags.update(parent["tags"])
    return deck, {**tags, **row["tags"]}


def supports(rows, deck):
    stations, anchors = [], []
    radius = max(10.0, deck.width)
    for row in rows:
        tags = row.get("tags", {})
        role = tags.get("bridge:support")
        tower = tags.get("tower:type") == "bridge" or role in ("pylon", "tower")
        anchor = role in ("abutment", "anchor", "anchorage") or (
            role == "pier" and "anchor" in tags.get("name", "").casefold()
        )
        points = shape(row) if tower or anchor else []
        if not points:
            continue
        u, v = zip(*(deck.local(*p) for p in points))
        station = (max(u) + min(u)) / 2
        if abs(station) > 0.65 * deck.length or abs(max(v) + min(v)) / 2 > radius:
            continue
        if anchor:
            anchors.append(round(station, 2))
        elif abs(station) <= deck.length / 2:
            stations.append((station, metres(tags.get("height"))))
    groups = []
    for station, height in sorted(stations):
        if not groups or station - groups[-1][0][0] > radius:
            groups.append([])
        groups[-1].append((station, height))
    # Part tags give absolute tops above the foundation, not additive floor heights.
    towers = [[round(median(s for s, _ in group), 2), max(h for _, h in group)] for group in groups]
    return towers, sorted(anchors)


def scan(image, bounds, deck):
    x0, y0, x1, y1 = bounds
    dx, dy = (x1 - x0) / image.width, (y1 - y0) / image.height
    if dx <= 0 or dy <= 0:
        raise ValueError("Expected west,south,east,north in EPSG:3857")
    a, b = math.sin(deck.heading) / deck.scale, math.cos(deck.heading) / deck.scale
    step = max(max(dx, dy) * deck.scale, deck.length / 4096)
    radius = min(256, round(max(deck.width * 3, 60) / step))
    if radius < 8:
        return 0, []
    pixels = image.load()

    def sample(s, t):
        i = math.floor((deck.x - x0 + s * a + t * b) / dx)
        j = math.floor((y1 - deck.y - s * b + t * a) / dy)
        if 0 <= i < image.width and 0 <= j < image.height:
            return sum(pixels[i, j]) // 3
        return None

    run = math.floor(deck.length * 0.46 / step)
    rows = []
    for k in range(-run, run + 1):
        line = [sample(k * step, t * step) for t in range(-radius, radius + 1)]
        if None not in line:
            rows.append((k, line))
    if len(rows) < 20:
        return 0, []
    profile = list(map(median, zip(*(line for _, line in rows))))
    width = deck_width(profile, deck.width / step)
    peaks = crossbars(rows, profile, max(5, round((width or deck.width / step) / 2)))
    return round(width * step, 2), [round(k * step, 2) for k in peaks]


def deck_width(profile, prior):
    # Search *paired* edges: an elevated deck can be visibly displaced by
    # parallax. Require contrast on both sides, avoiding one-sided shadows.
    radius = len(profile) // 2
    low = max(4, int(prior * 0.55))
    high = min(radius, round(prior * 1.6) if prior else radius)
    window = max(2, round((prior or radius / 3) / 6))
    # A parallel shadow can be darker than the actual deck. Search locally
    # around the mapped centreline and require opposite edge slopes.
    edge = {
        i: median(profile[i - window:i]) - median(profile[i:i + window])
        for i in range(window, len(profile) - window + 1)
    }
    best, width = 10, 0
    for w in range(low, high + 1):
        for i, slope in edge.items():
            if abs(i + w / 2 - radius) > radius / 2:
                continue
            second = edge.get(i + w, 0)
            if slope * second >= 0:
                continue
            score = min(abs(slope), abs(second))
            if score > best:
                best, width = score, w
    return width


def crossbars(rows, profile, radius):
    # Towers and their shadows cut across the otherwise longitudinal texture.
    # Score sustained lateral departures from the typical cross section.
    contrast = [median(abs(a - b) for a, b in zip(line, profile)) for _, line in rows]
    # Require a return to the local background on *both* sides, so the
    # transition between open water and an approach does not become a tower.
    scores = []
    for i in range(2 * radius, len(rows) - 2 * radius):
        before = median(contrast[i - 2 * radius:i - radius])
        after = median(contrast[i + radius:i + 2 * radius])
        scores.append((contrast[i] - max(before, after), rows[i][0]))
    if not scores:
        return []
    limit = max(20, 6 * median(abs(s) for s, _ in scores))
    peaks = []
    for score, k in sorted(scores, reverse=True):
        if score <= limit:
            break
        if all(abs(k - existing) > 4 * radius for existing in peaks):
            peaks.append(k)
    return sorted(peaks)


def observe(data, image, bounds, name=None):
    rows = sorted(data["elements"], key=lambda r: (r["type"], r["id"]))
    deck, tags = select(rows, name)
    lon, lat = degrees(deck.x, deck.y)
    towers, anchors = supports(rows, deck)
    width, peaks = scan(image, bounds, deck)
    return dict(
        name=tags.get("bridge:name", tags.get("name", "")),
        structure=tags.get("bridge:structure", tags.get("bridge", "")),
        colour=tags.get("colour", ""), longitude=round(lon, 9), latitude=round(lat, 9),
        heading=round(deck.heading, 9), length=round(deck.length, 2), width=round(deck.width, 2),
        elevation=metres(tags.get("ele")), towers=towers, anchors=anchors,
        imageWidth=width, imageTowers=peaks,
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("osm", type=Path, help="Overpass out geom JSON")
    parser.add_argument("image", type=Path, help="North-up orthophoto")
    parser.add_argument("bounds", help="EPSG:3857 west,south,east,north (comma separated)")
    parser.add_argument("destination", type=Path)
    parser.add_argument("--name", help="Select a named bridge, default is the longest mapped deck")
    args = parser.parse_args()
    with Image.open(args.image) as photo:
        observation = observe(json.loads(args.osm.read_bytes()), photo.convert("RGB"),
                              list(map(float, args.bounds.split(","))), args.name)
    args.destination.write_text(json.dumps(observation, separators=(",", ":"), allow_nan=False) + "\n")
