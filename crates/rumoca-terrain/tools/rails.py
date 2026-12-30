# SPDX-License-Identifier: Apache-2.0
"""Rail observations from the same pinned OpenMapTiles pages as the streets."""
from functools import lru_cache
import json
import math
import subprocess
import threading

if __package__:
    from .blocks import Blocks, _bounds, _COUNT, _REQUESTS
    from .streets import _parts
    from .vector_tile import paths
else:
    from blocks import Blocks, _bounds, _COUNT, _REQUESTS
    from streets import _parts
    from vector_tile import paths


def _number(tags, key):
    try:
        number = float(tags.get(key, 0))
        return number if math.isfinite(number) else 0
    except (TypeError, ValueError):
        return 0


def _features(data):
    for _, tags, extent, path in paths(data, (b"transportation",), (2,)):
        kind, sub = tags.get("class"), tags.get("subclass")
        platform = sub == "platform" or kind == "platform"
        if not platform and (kind not in ("rail", "transit") or sub not in (None, "rail", "light_rail", "narrow_gauge")):
            continue
        if tags.get("brunnel") == "tunnel":
            continue
        props = dict(platform=platform, bridge=tags.get("brunnel") == "bridge",
                     gauge=_number(tags, "gauge"), width=_number(tags, "width"))
        for points in _parts(path, extent):
            yield props, extent, points
    for _, tags, extent, points in paths(data, (b"poi",), (1,)):
        if tags.get("class") == "railway" and tags.get("subclass") in ("station", "halt", "train_station"):
            for x, y in points:
                if 0 <= x < extent and 0 <= y < extent:
                    yield None, extent, [(x, y)]


class Rails(Blocks):
    def __init__(self, cache, terrain):
        super().__init__(cache)
        self.command = [terrain, "rails"]
        self.jobs = threading.BoundedSemaphore(2)

    @lru_cache(maxsize=32)
    def _index(self, x, y):
        return list(_features(self._tile(x, y)))

    def observation(self, origin, grid, span):
        west, south = grid["west"], grid["south"]
        left, top, right, bottom = _bounds(origin["latitude"], origin["longitude"], west, south, span)
        scale = span / (right-left)
        margin = 64 / scale
        cols = range(math.floor(left-margin), math.ceil(right+margin))
        rows = range(max(0, math.floor(top-margin)), min(_COUNT, math.ceil(bottom+margin)))
        if len(cols)*len(rows) > 64:
            raise ValueError("Use a smaller railway page")
        jobs = {(x, y): _REQUESTS.submit(self._index, x, y) for x in cols for y in rows}
        tracks, stations = [], []
        for (x, y), job in jobs.items():
            for props, extent, raw in job.result():
                points = [(round(west+(x-left+u/extent)*scale, 3),
                           round(-south-(y-top+v/extent)*scale, 3)) for u, v in raw]
                east, north = zip(*points)
                if (max(east) < west-64 or min(east) > west+span+64
                        or min(north) > -south+64 or max(north) < -south-span-64):
                    continue
                if props is None:
                    stations.append(points[0])
                else:
                    tracks.append(dict(props, points=points))
        return dict(grid=grid, tracks=tracks, stations=stations)

    def read(self, origin, grid, span, boxes=None):
        data = self.observation(origin, grid, span)
        if data["stations"] and boxes:
            data["boxes"] = json.loads(boxes())
        if not data["tracks"] and not data.get("boxes"):
            return b""
        payload = json.dumps(data, allow_nan=False, separators=(",", ":")).encode()
        with self.jobs:
            return subprocess.check_output(self.command, input=payload, timeout=20)
