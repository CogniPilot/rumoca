# SPDX-License-Identifier: Apache-2.0
"""Read OpenMapTiles transportation lines from the same pinned source as Blocks."""

import json
import math
from functools import lru_cache

if __package__:
    from .blocks import Blocks, _bounds, _contains, _COUNT, _DECODE, _digest, _exterior, _REQUESTS, _way, _write
    from .vector_tile import paths
else:
    from blocks import Blocks, _bounds, _contains, _COUNT, _DECODE, _digest, _exterior, _REQUESTS, _way, _write
    from vector_tile import paths

_LINKS = {"motorway", "trunk", "primary", "secondary", "tertiary"}
_CLASSES = _LINKS | {"minor", "residential", "living_street", "unclassified", "service"}
_PATHS = {"footway", "cycleway", "pedestrian", "path", "steps"}
_COMMON = ("layer", "oneway", "width", "bridge", "area", "surface", "junction",
           "footway", "cycleway", "foot", "bicycle", "segregated", "access",
           "crossing", "crossing:markings", "crossing:signals", "crossing:island",
           "crossing_ref", "kerb", "tactile_paving")
_PATH_DETAILS = ("incline", "step_count", "handrail", "handrail:left", "handrail:right",
                 "handrail:center", "ramp", "ramp:bicycle", "ramp:wheelchair")
_ROAD_DETAILS = ("lanes", "turn:lanes", "sidewalk", "sidewalk:left", "sidewalk:right",
                 "sidewalk:both", "sidewalk:width", "sidewalk:left:width", "sidewalk:right:width")


def _text(value):
    if isinstance(value, bool):
        return "yes" if value else "no"
    return str(value)


def _road_class(kind, attrs):
    base = kind.removesuffix("_link")
    if base not in _CLASSES or attrs.get("surface") == "unpaved" or attrs.get("service") == "driveway":
        return None
    if base in _LINKS and (kind != base or attrs.get("ramp") in (1, "1", "yes", "true")):
        return base + "_link"
    return "residential" if base == "minor" else base


def _tags(attrs):
    if attrs.get("brunnel") == "tunnel" or attrs.get("tunnel") in (1, "1", "yes", "true"):
        return None
    kind = attrs.get("class") or attrs.get("highway") or ""
    if kind == "path":
        kind = attrs.get("subclass") or kind
    subtype = kind if kind in ("sidewalk", "crossing") else None
    if subtype:
        kind = "footway"
    if kind not in _PATHS:
        kind = _road_class(kind, attrs)
        if not kind:
            return None
    tags = {"highway": kind}
    fields = _PATH_DETAILS if kind in _PATHS else _ROAD_DETAILS
    for name in _COMMON + fields:
        if attrs.get(name) is not None:
            tags[name] = _text(attrs[name])
    if subtype:
        tags.setdefault("footway", subtype)
    if tags.get("junction") == "roundabout":
        tags.setdefault("oneway", "yes")
    if attrs.get("brunnel") == "bridge":
        tags["bridge"] = "yes"
    return tags


def _segment(a, b, extent):
    # MVT paths extend into neighbouring tiles. For a segment along a grid
    # boundary, keep the copy on the tile whose west or north edge owns it.
    lo, hi = 0.0, 1.0
    for x, y in zip(a, b):
        if x == y:
            if not 0 <= x < extent:
                return None
            continue
        left, right = sorted((-x / (y - x), (extent - x) / (y - x)))
        lo, hi = max(lo, left), min(hi, right)
        if lo >= hi:
            return None

    def point(t):
        return tuple(round(x + t * (y - x), 7) for x, y in zip(a, b))

    return point(lo), point(hi)


def _parts(path, extent):
    part = []
    for a, b in zip(path, path[1:]):
        segment = _segment(a, b, extent)
        if segment is None or segment[0] == segment[1]:
            continue
        if not part or segment[0] != part[-1]:
            if part:
                yield part
            part = [segment[0]]
        part.append(segment[1])
    if part:
        yield part


def _cycles(first, lines, outgoing):
    # Visit a candidate only from its smallest id. Cap the walk in dense
    # one-way grids, where longer alternatives are unlikely to be islands.
    stack = [(first,)]
    for _ in range(128):
        if not stack:
            return
        chain = stack.pop()
        end = lines[chain[-1]][-1]
        if end == lines[first][0]:
            yield chain
        elif len(chain) < 24:
            stack.extend(chain + (i,) for i in outgoing.get(end, ()) if i > first and i not in chain)


def _circular(points):
    # A one-way circuit around a city block must not turn into a rotary.
    if len(points) < 8:
        return False
    x0, y0, _ = points[0]
    dy = math.pi * 6378137 / 180
    dx = dy * math.cos(math.radians(y0))
    ring = [((x - x0) * dx, (y - y0) * dy) for x, y, _ in points]
    xs, ys = zip(*ring)
    cx, cy = (max(xs) + min(xs)) / 2, (max(ys) + min(ys)) / 2
    radii = [math.hypot(x - cx, y - cy) for x, y in ring]
    if min(radii) < 4 or max(radii) > 80 or min(radii) < .76 * max(radii):
        return False
    length = sum(math.dist(ring[i-1], p) for i, p in enumerate(ring))
    twice_area = sum(ring[i-1][0] * y - ring[i-1][1] * x for i, (x, y) in enumerate(ring))
    return length > 0 and math.tau * abs(twice_area) > .9 * length ** 2


def _roundabouts(entries):
    """Recover missing junction tags from connected, directed MVT arcs."""
    lines, outgoing, incident = {}, {}, {}
    for ident in sorted(entries):
        way = entries[ident]
        tags = way["tags"]
        kind = tags.get("highway")
        if not kind or kind in _PATHS or tags.get("area") == "yes":
            continue
        level = tags.get("layer", "1" if tags.get("bridge") == "yes" else "0")
        points = [(p["lon"], p["lat"], level) for p in way["geometry"]]
        for point in (points[0], points[-1]):
            incident.setdefault(point, set()).add(ident)
        if (kind not in _CLASSES or kind in ("motorway", "trunk", "service")
                or tags.get("junction") not in (None, "roundabout")
                or tags.get("oneway") not in ("yes", "1", "true", "-1")):
            continue
        if tags["oneway"] == "-1":
            points.reverse()
        lines[ident] = points
        outgoing.setdefault(points[0], []).append(ident)
    for first in lines:
        for chain in _cycles(first, lines, outgoing):
            ring = [p for i in chain for p in lines[i][:-1]]
            if not _circular(ring):
                continue
            connections = {p for p in ring if p in incident and incident[p].difference(chain)}
            if len(connections) >= 2:
                for ident in chain:
                    entries[ident]["tags"] = dict(entries[ident]["tags"], junction="roundabout")


def _venue(layer, attrs):
    category = attrs.get("class")
    kind = attrs.get("subclass") or category
    if layer == "transportation" and kind in ("pedestrian", "footway"):
        return _tags(attrs)
    if category == "pitch" or kind == "pitch":
        tags = {"leisure": "pitch"}
        sport = attrs.get("sport") or (kind if kind != "pitch" else None)
        if sport:
            tags["sport"] = str(sport)
        return tags
    if kind == "ice_rink":
        return {"leisure": kind}
    if kind in ("marketplace", "fountain"):
        return {"amenity": kind}
    if kind in ("square", "plaza"):
        return {"place": "square"}
    return None


def _place_points(data):
    for layer, props, extent, points in paths(data, (b"poi", b"place"), (1,)):
        tags = _venue(layer, props)
        if not tags:
            continue
        if props.get("name"):
            tags["name"] = props["name"]
        for x, y in points:
            if 0 <= x < extent and 0 <= y < extent:
                yield x / extent, y / extent, tags


def _annotate(tags, ring, extent, points):
    # The sport and name normally live on a POI, not the landuse outline.
    # Never transfer the label of a neighbouring court or a station tenant.
    key = next((k for k in ("leisure", "amenity", "place") if k in tags), None)
    if not key:
        return
    boundary = [dict(lon=x / extent, lat=y / extent) for x, y in ring]
    matches = [i for i, (x, y, attrs) in points.items()
               if attrs.get(key) == tags[key] and _contains(boundary, x, y)]
    for label in ("name", "sport"):
        values = {points[i][2][label] for i in matches if label in points[i][2]}
        if len(values) == 1:
            tags.setdefault(label, values.pop())
    for i in matches:
        del points[i]


@lru_cache(maxsize=6)
def _areas(data):
    points = dict(enumerate(_place_points(data)))
    result = []
    for layer, attrs, extent, ring in paths(data, (b"transportation", b"landuse"), (3,)):
        tags = _venue(layer, attrs)
        if not tags:
            continue
        outline = _exterior(ring, extent)
        if not outline:
            continue
        tags["area"] = "yes"
        _annotate(tags, outline, extent, points)
        result.append((extent, outline, tags))
    # A rink or fountain may have a mapped location but no published outline.
    # An unpaired pitch point lacks the orientation needed for markings.
    result.extend((1, [(x, y)], tags) for x, y, tags in points.values() if tags.get("leisure") != "pitch")
    return result


def _local(path, extent, x, y, bounds):
    left, top, right, bottom = bounds
    xs, ys = zip(*path)
    return (x + max(xs) / extent >= left and x + min(xs) / extent <= right
            and y + max(ys) / extent >= top and y + min(ys) / extent <= bottom)


def _page(data, x, y, bounds):
    for _, attrs, extent, path in paths(data, (b"transportation",), (2,)):
        tags = _tags(attrs)
        if tags and _local(path, extent, x, y, bounds):
            for line in _parts(path, extent):
                yield _way(x, y, extent, line, tags)
    with _DECODE[hash(data) % len(_DECODE)]:
        areas = _areas(data)
    for extent, path, tags in areas:
        if _local(path, extent, x, y, bounds):
            yield _way(x, y, extent, path, tags)


class Streets(Blocks):
    def read(self, lat, lon, west, south, span):
        # Keep full adjoining lines for mitres, sidewalk cuts and dash phase.
        # The mesh is cut to the exact requested rectangle after draping.
        halo = 48
        bounds = _bounds(lat, lon, west - halo, south - halo, span + 2 * halo)
        source = self._source()
        out = self.root / _digest(source) / "streets-bridges" / f"{_digest(('paths-v3', bounds))}.json"
        if out.is_file():
            return out
        left, top, right, bottom = bounds
        cols = range(math.floor(left), math.ceil(right))
        rows = range(max(0, math.floor(top)), min(_COUNT, math.ceil(bottom)))
        if len(cols) * len(rows) > 64:
            raise ValueError("Use a smaller street page")
        jobs = {(x, y): _REQUESTS.submit(self._tile, x, y) for x in cols for y in rows}
        entries = {}
        for (x, y), job in jobs.items():
            for item in _page(job.result(), x, y, bounds):
                entries[item["id"]] = item
        _roundabouts(entries)
        data = {"source": source, "copyright": "OpenFreeMap © OpenMapTiles, data from OpenStreetMap",
                "elements": [entries[k] for k in sorted(entries)]}
        _write(out, json.dumps(data, separators=(",", ":")).encode())
        return out
