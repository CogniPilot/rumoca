# SPDX-License-Identifier: Apache-2.0
"""OpenFreeMap land use, shared height lattice and mapped clearance corridors."""

from functools import lru_cache
import json
import math
import subprocess
import threading

if __package__:
    from .canopy import Canopy
    from .blocks import Blocks, _bounds, _COUNT, _REQUESTS
    from .vector_tile import paths
else:
    from canopy import Canopy
    from blocks import Blocks, _bounds, _COUNT, _REQUESTS
    from vector_tile import paths


_LAYERS = (b"landcover", b"landuse", b"park", b"water", b"waterway",
           b"transportation", b"building", b"aeroway")


def _class(layer, tags):
    # Return area label and corridor type for TreeCanopy.Planting and Margin.
    kind = tags.get("class")
    subclass = tags.get("subclass")
    if layer == "park" or (layer == "landcover" and subclass in ("park", "garden", "village_green")):
        return 3, 0
    if layer == "landcover":
        return {"wood": 4, "grass": 1, "wetland": 6}.get(kind, 0), 0
    if layer == "landuse":
        # A land-use district can enclose mapped lawns, woodland and parks.
        # Only actual paved surfaces should override their explicit cover.
        return {"residential": 2, "cemetery": 3, "park": 3, "forest": 4, "pitch": 5,
                "track": 6, "parking": 6}.get(kind, 0), 0
    if layer == "aeroway":
        return {"runway": (6, 5), "taxiway": (6, 6), "aerodrome": (5, 0)}.get(kind, (6, 7))
    if layer in ("building", "water"):
        return 6, 7
    if layer == "waterway":
        return 0, 3
    if layer == "transportation" and tags.get("brunnel") != "tunnel":
        if kind in ("motorway", "trunk"):
            return 0, 1
        if kind in ("primary", "secondary", "tertiary", "rail"):
            return 0, 2
        return 0, 4 if kind in ("path", "track") else 3
    return 0, 0


class Greenery(Blocks):
    def __init__(self, cache, terrain):
        super().__init__(cache)
        self.command = [terrain, "greenery"]
        self.canopy = Canopy(cache)
        self.jobs = threading.BoundedSemaphore(2)
        self.lock = threading.Lock()
        self.templates = None

    def models(self):
        with self.lock:
            if self.templates is None:
                self.templates = subprocess.check_output([*self.command, "--templates"], timeout=45)
            return self.templates

    @lru_cache(maxsize=24)
    def _index(self, x, y):
        items = []
        for layer, tags, extent, ring in paths(self._tile(x, y), _LAYERS):
            label, role = _class(layer, tags)
            if not (label or role) or len(ring) < 2:
                continue
            a, b = zip(*ring)
            bounds = min(a)/extent, min(b)/extent, max(a)/extent, max(b)/extent
            items.append((bounds, label, role, extent, ring))
        return items

    def _paths(self, origin, grid, span):
        west, south = grid["west"], grid["south"]
        left, top, right, bottom = _bounds(origin["latitude"], origin["longitude"], west, south, span)
        scale = span / (right-left)
        margin = 100 / scale
        cols = range(math.floor(left-margin), math.ceil(right+margin))
        rows = range(max(0, math.floor(top-margin)), min(_COUNT, math.ceil(bottom+margin)))
        if len(cols)*len(rows) > 64:
            raise ValueError("Use a smaller vegetation page")
        jobs = {(i, j): _REQUESTS.submit(self._index, i, j) for i in cols for j in rows}
        for (i, j), job in jobs.items():
            for (a, b, c, d), label, role, extent, ring in job.result():
                if (i+a > right+margin or i+c < left-margin or
                        j+b > bottom+margin or j+d < top-margin):
                    continue
                points = [[round((i-left+u/extent)*scale, 2), round((j-top+v/extent)*scale, 2)]
                          for u, v in ring]
                yield label, role, 0, points
        # Fallback airport axes can exist even if the vector tile has no runway.
        for runway in origin.get("departures", [])[::2]:
            x = runway["east"]-west
            z = -runway["north"]-south
            length = runway["length"]
            angle = math.radians(runway["heading"])
            end = [x + length*math.sin(angle), z - length*math.cos(angle)]
            yield 0, 5, runway["width"], [[x, z], end]

    def read(self, origin, grid, span, streets=None):
        data = dict(latitude=origin["latitude"], longitude=origin["longitude"], grid=grid,
                    paths=list(self._paths(origin, grid, span)), streets=streets,
                    canopy=self.canopy.read(origin, grid, span))
        with self.jobs:
            return subprocess.check_output(self.command, input=json.dumps(data, allow_nan=False,
                separators=(",", ":")).encode(), timeout=20)
