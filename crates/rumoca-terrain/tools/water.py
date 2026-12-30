# SPDX-License-Identifier: Apache-2.0
"""Sample the ocean mask and collect inland banks on the same map revision.

Shares the pinned vector source and attribution with Blocks. The global sea
plane represents ocean water only. Rivers and lakes are draped on the local terrain, independent of sea level.
"""

from bisect import bisect_right
import logging
import math

if __package__:
    from .blocks import Blocks, _bounds, _REQUESTS, _ZOOM
    from .vector_tile import paths
else:
    from blocks import Blocks, _bounds, _REQUESTS, _ZOOM
    from vector_tile import paths


_SIDE = 65
# At z11 an MVT pixel is at most 4.8 m on the ground whereas a DEM sample
# is about 76 m. Avoid downloading a street map for every distant ground cell.
_COAST_ZOOM = 11


def _segments(tile):
    for _, tags, extent, ring in paths(tile, (b"water",), (3,)):
        if tags.get("class") != "ocean":
            continue
        if len(ring) < 4 or ring[0] != ring[-1]:
            raise ValueError("Open ocean boundary in vector tile")
        for (x, y), (u, v) in zip(ring, ring[1:]):
            if y != v:
                yield x / extent, y / extent, u / extent, v / extent


def _classify(mask, tile, columns, rows):
    # Even-odd fill preserves islands and holes. Each ground vertex only
    # samples its own XYZ tile, ignoring duplicate polygons in the MVT halo.
    edges = list(_segments(tile))
    for j, y in rows:
        crossings = sorted(x + (y - v) * (u - x) / (w - v)
                           for x, v, u, w in edges if (v > y) != (w > y))
        for i, x in columns:
            mask[j * _SIDE + i] = 1 + bisect_right(crossings, x) % 2


def _axis(origin, start, span, scale):
    # Project the absolute survey position so adjacent cells evaluate their
    # shared boundary with exactly the same floating-point operations.
    columns = {}
    for i in range(_SIDE):
        coord = origin + (start + span * i / (_SIDE - 1)) * scale
        owner = math.floor(coord)
        columns.setdefault(owner, []).append((i, coord - owner))
    return columns


def _waterways(tile, a, b, scale):
    # Keep the source direction, including bends beyond this ground cell so
    # adjacent bank meshes can sample the same downstream tangent.
    for layer, tags, extent, points in paths(tile, (b"waterway",), (2,)):
        if layer != "waterway" or tags.get("class") not in ("river", "canal"):
            continue
        if tags.get("brunnel") == "tunnel" or tags.get("tunnel") in (1, "yes"):
            continue
        axis = []
        for u, v in points:
            point = [a + u / (extent * scale), b + v / (extent * scale)]
            if not axis or point != axis[-1]:
                axis.append(point)
        if len(axis) >= 2:
            yield axis


def _axes(rings, waterways):
    # The waterway and water layers need not share an OSM id. Match by
    # containment in the source bank, accounting for polygon holes.
    xs, ys = zip(*rings[0])
    left, top, right, bottom = min(xs), min(ys), max(xs), max(ys)
    edges = [(u, v, q, (p - u) / (q - v)) for ring in rings
             for (u, v), (p, q) in zip(ring, ring[1:]) if v != q]

    def inside(x, y):
        if not (left <= x <= right and top <= y <= bottom):
            return False
        wet = False
        for u, v, q, slope in edges:
            if (v > y) != (q > y) and x < u + (y - v) * slope:
                wet = not wet
        return wet

    # At a confluence only the short terminal reach of a tributary may lie
    # inside this polygon. Never attach the upstream catchment to this bank.
    parts = []
    for line in waterways:
        run = None
        for p, q in zip(line, line[1:]):
            if not inside((p[0] + q[0]) / 2, (p[1] + q[1]) / 2):
                run = None
                continue
            if run is None:
                run = [p]
                parts.append(run)
            run.append(q)
    return sorted(parts, key=lambda line: -sum(map(math.dist, line, line[1:])))


def _banks(tile, x, y, left, top, scale, bounds):
    # MVT outer rings run clockwise (positive area in screen coordinates).
    # Clip each feature including holes to its owning XYZ tile and ground cell.
    west, south, span = bounds
    a, b = (x-left)/scale, (y-top)/scale
    rect = [max(west, a), max(south, b), min(west+span, a+1/scale), min(south+span, b+1/scale)]
    if rect[0] >= rect[2] or rect[1] >= rect[3]:
        return
    waterways = None

    def with_axes(bank):
        nonlocal waterways
        bank["axes"] = []
        if bank["river"]:
            if waterways is None:
                waterways = list(_waterways(tile, a, b, scale))
            bank["axes"] = _axes(bank["rings"], waterways)
        return bank

    current = None
    for _, tags, extent, ring in paths(tile, (b"water",), (3,)):
        if tags.get("class") == "ocean" or len(ring) < 4:
            continue
        if sum(u*q-v*p for (u,v),(p,q) in zip(ring,ring[1:])) > 0:
            if current:
                yield with_axes(current)
            current = None
            xs, ys = zip(*ring)
            if (a + max(xs)/(extent*scale) <= west or a + min(xs)/(extent*scale) >= west+span or
                    b + max(ys)/(extent*scale) <= south or b + min(ys)/(extent*scale) >= south+span):
                continue
            current = dict(river=tags.get("class") in ("river", "canal"), rect=rect, rings=[])
        if current:
            current["rings"].append([[a + u/(extent*scale), b + v/(extent*scale)] for u,v in ring])
    if current:
        yield with_axes(current)


class Water(Blocks):
    def read(self, lat: float, lon: float, west: float, south: float, span: float, banks=None) -> bytes:
        """Row-major vertex evidence. 0 unknown, 1 land, 2 ocean."""
        left, top, _, _ = _bounds(lat, lon, 0, 0, span)
        scale = (1 << _COAST_ZOOM) / (math.tau * 6378137 * math.cos(math.radians(lat)))
        factor = 1 << (_ZOOM - _COAST_ZOOM)
        cols = _axis(left / factor, west, span, scale)
        rows = _axis(top / factor, south, span, scale)
        if len(cols) * len(rows) > 64:
            raise ValueError("Use a smaller shoreline cell")
        mask = bytearray(_SIDE * _SIDE)
        jobs = {(x, y): _REQUESTS.submit(self._tile, x, y, _COAST_ZOOM)
                for x in cols for y in rows if 0 <= y < (1 << _COAST_ZOOM)}
        for (x, y), job in jobs.items():
            try:
                tile = job.result()
                _classify(mask, tile, cols[x], rows[y])
                if banks is not None:
                    banks.extend(_banks(tile, x, y, left/factor, top/factor, scale, (west,south,span)))
            except (OSError, ValueError) as error:
                logging.warning("No mapped shoreline at %d/%d, using DEM (%s)", x, y, error)
        return bytes(mask)
