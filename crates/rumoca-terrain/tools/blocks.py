# SPDX-License-Identifier: Apache-2.0
"""Read only the OpenMapTiles needed for a requested NeuralWorld building page.

OpenFreeMap © OpenMapTiles, data from OpenStreetMap (ODbL).
https://openfreemap.org/ https://www.openmaptiles.org/ https://www.openstreetmap.org/copyright
A cache pins its first TileJSON revision. Set RUMOCA_BLOCK_TILES to a
versioned self-hosted XYZ/MVT template for repeatable offline replays.
"""

import gzip
import hashlib
import json
import math
import os
import struct
import tempfile
import threading
from concurrent.futures import ThreadPoolExecutor
from functools import lru_cache
from itertools import chain
from pathlib import Path
from urllib.error import HTTPError
from urllib.request import Request, urlopen

if __package__:
    from .vector_tile import paths
else:
    from vector_tile import paths


_AGENT = "Rumoca-NeuralWorld/0.1 (+https://github.com/CogniPilot/rumoca)"
_SOURCE = "https://tiles.openfreemap.org/planet"
_ZOOM = 14
_COUNT = 1 << _ZOOM
_LOCKS = [threading.Lock() for _ in range(64)]
_DECODE = [threading.Lock() for _ in range(16)]
_REQUESTS = ThreadPoolExecutor(max_workers=4, thread_name_prefix="blocks")
_CONNECTIONS = threading.BoundedSemaphore(4)


def _write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as tmp:
        tmp.write(data)
    os.replace(tmp.name, path)


def _get(url):
    request = Request(url, headers={"User-Agent": _AGENT, "Accept-Encoding": "gzip"})
    with _CONNECTIONS, urlopen(request, timeout=15) as response:
        data = response.read()
    return gzip.decompress(data) if data.startswith(b"\x1f\x8b") else data


def _cached(path, fetch):
    with _LOCKS[hash(path) % len(_LOCKS)]:
        if path.is_file():
            return path.read_bytes()
        data = fetch()
        _write(path, data)
        return data


def _digest(item):
    return hashlib.blake2b(repr(item).encode(), digest_size=8).hexdigest()


def _bounds(lat, lon, west, south, span):
    if not (abs(lat) < 85.051129 and abs(lon) <= 180 and span > 0):
        raise ValueError("Invalid Web Mercator building request")
    radius = 6378137 * math.cos(math.radians(lat))
    scale = _COUNT / (math.tau * radius)
    x = _COUNT * (0.5 + lon / 360) + west * scale
    y = _COUNT * (0.5 - math.asinh(math.tan(math.radians(lat))) / math.tau) + south * scale
    return x, y, x + span * scale, y + span * scale


def _clip(points, axis, edge, sign):
    # Tile encoders include a halo on each side. Cut crossing footprints at
    # the shared grid plane before deriving identities to avoid duplicated walls.
    def inside(p):
        return (p[axis] - edge) * sign >= 0

    result = []
    a = points[-1]
    for b in points:
        if inside(a) != inside(b):
            t = (edge - a[axis]) / (b[axis] - a[axis])
            q = [a[i] + t * (b[i] - a[i]) for i in (0, 1)]
            q[axis] = edge
            result.append(tuple(q))
        if inside(b):
            result.append(b)
        a = b
    return result


def _exterior(path, extent):
    # Exterior rings are clockwise on the MVT Y-down grid. Leave courtyard
    # rings out of the way feed rather than turning them into separate buildings.
    if len(path) < 4 or path[0] != path[-1]:
        return []
    if sum(a * d - b * c for (a, b), (c, d) in zip(path, path[1:])) <= 0:
        return []
    p = path[:-1]
    for axis in (0, 1):
        if any(q[axis] < 0 for q in p):
            p = _clip(p, axis, 0, 1)
        if any(q[axis] > extent for q in p):
            p = _clip(p, axis, extent, -1)
    p = [v for i, v in enumerate(p) if v != p[i - 1]]
    return p + [p[0]] if len(p) >= 3 else []


def _tags(layer, attrs):
    if layer == "transportation":
        # Only public street axes provide a useful frontage for nearby homes.
        kind = attrs.get("class")
        if (kind not in ("minor", "residential", "living_street", "unclassified",
                         "primary", "secondary", "tertiary")
                or attrs.get("brunnel") in ("bridge", "tunnel")
                or attrs.get("access") in ("private", "no") or attrs.get("ramp")):
            return None
        return {"highway": "residential" if kind == "minor" else kind}
    if layer == "aeroway":
        kind = attrs.get("class")
        return {"aeroway": kind} if kind in ("apron", "taxiway") else None
    if layer != "building" or attrs.get("hide_3d") or attrs.get("render_min_height", 0) > 0:
        return None
    tags = {"building": attrs.get("building") or "yes"}
    for field in ("parking", "amenity", "building:levels", "parking:levels", "roof:shape",
                  "name", "brand", "shop", "tourism", "office", "railway", "access"):
        if attrs.get(field):
            tags[field] = str(attrs[field])
    height = attrs.get("render_height", 0)
    # Five metres is the source's generic extrusion for unknown building height.
    if height != 5 and 1 <= height <= 1200:
        tags["height"] = str(height)
    return tags


def _way(x, y, extent, path, tags):
    def position(dx, dy):
        u, v = (x + dx) / _COUNT, (y + dy) / _COUNT
        lat = math.degrees(math.atan(math.sinh(math.pi * (1 - 2 * v))))
        return {"lon": round(360 * u - 180, 8), "lat": round(lat, 8)}

    geometry = [position(dx / extent, dy / extent) for dx, dy in path]
    if "_uses" in tags:
        tags = tags.copy()
        tenants = []
        for dx, dy, props in tags.pop("_uses"):
            point = {"poi:" + key: str(value) for key, value in position(dx, dy).items()}
            tenants.append({**props, **point})
        tags = {**tenants[0], **tags}
        if len(tenants) > 1:
            tags["tenants"] = json.dumps(tenants, separators=(",", ":"))
    # Synthetic geometry identities are independent of tile visitation order.
    ident = int(_digest((tags.get("aeroway"), geometry)), 16)
    return {"type": "way", "id": ident, "tags": tags, "geometry": geometry}


def _envelope(points):
    xs, ys = zip(*((p["lon"], p["lat"]) for p in points))
    return min(xs), min(ys), max(xs), max(ys)


def _overlap(a, b):
    dx = min(a[2], b[2]) - max(a[0], b[0])
    dy = min(a[3], b[3]) - max(a[1], b[1])
    return max(0, dx) * max(0, dy)


def _intersects(a, b):
    return a[0] <= b[2] and a[1] <= b[3] and a[2] >= b[0] and a[3] >= b[1]


def _contains(points, x, y):
    inside = False
    for p, q in zip(points, points[1:]):
        if (p["lat"] > y) != (q["lat"] > y):
            t = (y - p["lat"]) / (q["lat"] - p["lat"])
            if x < p["lon"] + t * (q["lon"] - p["lon"]):
                inside = not inside
    return inside


def _same_roof(box, points, other, outline):
    area = min(_overlap(box, box), _overlap(other, other))
    if not area or _overlap(box, other) < area * 0.32:
        return False
    # Tile quantization moves small walls. Sample the interior of each
    # footprint in both directions, including split pieces at tile seams.
    for a, ring, b in ((box, points, outline), (other, outline, points)):
        x, y = (a[0] + a[2]) / 2, (a[1] + a[3]) / 2
        if _contains(ring, x, y) and _contains(b, x, y):
            return True
        if any(_contains(b, p["lon"], p["lat"]) for p in ring[:8]):
            return True
    return False


def _airfield(data):
    """Keep coordinates packed until a building page touches this footprint."""
    features = []
    for row in json.loads(data)["elements"]:
        tags = dict(row.get("tags", {}))
        points = row.get("geometry", [])
        if row.get("type") != "way" or len(points) < 2:
            continue
        role = tags.get("aeroway")
        if tags.get("parking") == "multi-storey" and points[0] == points[-1]:
            tags.setdefault("building", "parking")
        if role in ("terminal", "hangar") and points[0] == points[-1]:
            tags.setdefault("building", role)
        building = bool(tags.get("building") and tags["building"] != "no")
        if building:
            if len(points) < 4 or points[0] != points[-1]:
                continue
        elif role not in ("taxiway", "apron"):
            continue
        coords = ((p["lon"], p["lat"]) for p in points)
        packed = struct.pack(f"<{2 * len(points)}d", *chain.from_iterable(coords))
        features.append((_envelope(points), building, row["id"], tags, packed))
    if not features:
        return None, ()
    left, bottom, right, top = zip(*(feature[0] for feature in features))
    return (min(left), min(bottom), max(right), max(top)), features


@lru_cache(maxsize=4)
def _extract(path, _revision):
    data = path.read_bytes()
    return hashlib.sha256(data).hexdigest(), _airfield(data)


def _extracts(airport):
    if isinstance(airport, (str, os.PathLike)):
        airport = (airport,)
    fields = {}
    for path in dict.fromkeys(map(Path, airport or ())):
        # Runway-only sources carry no parcel information.
        if path.name.endswith((".passing.json", ".runways.json")):
            continue
        with _DECODE[hash(path) % len(_DECODE)]:
            status = path.stat()
            key = (status.st_dev, status.st_ino, status.st_size, status.st_mtime_ns, status.st_ctime_ns)
            digest, index = _extract(path, key)
        fields[digest] = index
    if not fields:
        return None, ()
    # Page identities depend on content, independent of local cache paths,
    # discovery order or repeated extracts in overlapping search regions.
    revisions = sorted(fields)
    revision = revisions[0] if len(fields) == 1 else hashlib.sha256("".join(revisions).encode()).hexdigest()
    return revision, tuple(fields[k] for k in revisions)


def _nearby(fields, area, expanded):
    selected = {}
    for envelope, features in fields:
        if envelope is None or not _intersects(envelope, expanded):
            continue
        for box, building, ident, tags, packed in features:
            if not _intersects(box, expanded) or (building and not _overlap(area, box)):
                continue
            if ident not in selected or len(tags) > len(selected[ident][2]):
                selected[ident] = box, building, tags, packed
    for ident, (box, building, tags, packed) in selected.items():
        points = [dict(lon=x, lat=y) for x, y in struct.iter_unpack("<dd", packed)]
        yield box, building, dict(type="way", id=ident, geometry=points, tags=tags)


def _airport(entries, fields, bounds):
    if isinstance(fields, (str, bytes)):
        fields = (_airfield(fields),)

    def degrees(x, y):
        return (x / _COUNT * 360 - 180,
                math.degrees(math.atan(math.sinh(math.pi * (1 - 2 * y / _COUNT)))))

    west, south = degrees(bounds[0], bounds[3])
    east, north = degrees(bounds[2], bounds[1])
    area = west, south, east, north
    # Access surfaces can be just outside the current building page.
    expanded = west - 0.002, south - 0.002, east + 0.002, north + 0.002
    roofs, rich = [], {}
    for box, building, item in _nearby(fields, area, expanded):
        if building:
            roofs.append((box, item["geometry"]))
        rich[item["id"]] = item

    for ident, item in list(entries.items()):
        if "building" not in item["tags"] or not roofs:
            continue
        points = item["geometry"]
        box = _envelope(points)
        if any(_intersects(box, other) and _same_roof(box, points, other, ring)
               for other, ring in roofs):
            del entries[ident]
    entries.update(rich)


def _poi(props):
    category = props.get("class")
    kind = props.get("subclass") or category
    tags = {k: str(props[k]) for k in ("name", "brand", "shop", "tourism", "amenity", "office", "access")
            if props.get(k)}
    if category == "parking" and kind == "parking":
        if props.get("parking") in ("surface", "underground", "rooftop"):
            return None
        tags["amenity"] = "parking"
    elif kind == "courthouse":
        tags["amenity"] = "courthouse"
    elif category == "railway" and kind == "station":
        tags["railway"] = "station"
    elif kind in ("cinema", "theatre", "restaurant", "bar", "bank", "cafe", "fast_food",
                  "community_centre", "townhall", "post_office", "police", "fire_station",
                  "pharmacy", "hospital", "clinic", "library", "school", "university", "pub",
                  "ice_cream", "dentist", "doctors", "kindergarten", "veterinary"):
        tags.setdefault("amenity", kind)
    elif category == "shop" or kind in ("mall", "supermarket", "bakery", "beauty", "convenience",
                                        "books", "hairdresser", "alcohol", "clothes", "bicycle",
                                        "car_repair", "florist", "hardware", "furniture"):
        tags.setdefault("shop", kind)
    elif category == "lodging" or kind in ("museum", "gallery", "hotel", "motel"):
        tags.setdefault("tourism", kind)
    elif category == "office":
        tags.setdefault("office", kind)
    elif not any(key in tags for key in ("amenity", "tourism", "shop", "office")):
        return None
    return tags


def _building_use(rows, uses):
    # POIs and footprints may use different tile extents. Bin points by
    # normalized grid square, then require actual polygon containment.
    candidates = {}
    for i, (box, tags, extent, packed) in enumerate(rows):
        if "building" not in tags or tags.get("access") == "private":
            continue
        lo, top, hi, bottom = (math.floor(q * 32) for q in box)
        for x in range(max(-1, lo), min(33, hi) + 1):
            for y in range(max(-1, top), min(33, bottom) + 1):
                if (x, y) in uses:
                    candidates.setdefault((x, y), []).append(i)
    selected = {}
    for cell, indexes in candidates.items():
        for u, v, rank, props in uses[cell]:
            options = []
            whole = props.get("amenity") in ("courthouse", "parking") or "railway" in props
            for i in indexes:
                box, tags, extent, packed = rows[i]
                if not (box[0] <= u <= box[2] and box[1] <= v <= box[3]):
                    continue
                if "amenity" in tags or "parking" in tags or "shop" in tags:
                    continue
                if whole and tags["building"] not in ("yes", "civic", "government", "train_station",
                                                      props.get("amenity")):
                    continue
                points = [{"lon": x, "lat": y} for x, y in struct.iter_unpack("<ii", packed)]
                if _contains(points, u * extent, v * extent):
                    area = (box[2] - box[0]) * (box[3] - box[1])
                    options.append((-area if whole else area, i))
            if options:
                _, i = min(options)
                priority = (not whole, "name" not in props, rank, tuple(sorted(props.items())), u, v)
                selected.setdefault(i, {})[priority] = (u, v, props)
    for i, matches in selected.items():
        box, tags, extent, packed = rows[i]
        rows[i] = box, dict(tags, _uses=[matches[key] for key in sorted(matches)]), extent, packed


@lru_cache(maxsize=8)
def _features(data):
    """Cache decoded paths on the MVT grid. Reproject only matching roofs."""
    rows = []
    styles = {}
    uses = {}
    layers = (b"building", b"aeroway", b"poi", b"transportation")
    for layer, props, extent, path in paths(data, layers, (1, 2, 3)):
        if layer == "poi":
            if use := _poi(props):
                for x, y in path:
                    u, v = x / extent, y / extent
                    cell = math.floor(u * 32), math.floor(v * 32)
                    uses.setdefault(cell, []).append((u, v, props.get("rank", 0), use))
            continue
        tags = _tags(layer, props)
        if not tags or len(path) < 2:
            continue
        bounds = None
        if layer in ("building", "transportation"):
            xs, ys = zip(*path)
            # Include access along the opposite side of a page boundary.
            halo = 0.04 if layer == "transportation" else 0
            bounds = (min(xs) / extent - halo, min(ys) / extent - halo,
                      max(xs) / extent + halo, max(ys) / extent + halo)
        tags = styles.setdefault(tuple(tags.items()), tags)
        # Dense tiles contain tens of thousands of integer coordinate pairs.
        # Keep the path compact between requests, with no per-point objects.
        packed = struct.pack(f"<{2 * len(path)}i", *chain.from_iterable(path))
        rows.append((bounds, tags, extent, packed))
    _building_use(rows, uses)
    return rows


def _ways(x, y, data, area):
    # Concurrent pages can share a first decode. The byte key also prevents
    # reusing stale paths after switching to a different map snapshot.
    with _DECODE[hash(data) % len(_DECODE)]:
        rows = _features(data)
    for box, tags, extent, packed in rows:
        if box is not None and (x + box[2] < area[0] or x + box[0] > area[2] or
                                y + box[3] < area[1] or y + box[1] > area[3]):
            continue
        path = list(struct.iter_unpack("<ii", packed))
        if "building" in tags:
            path = _exterior(path, extent)
            if len(path) < 2:
                continue
        yield _way(x, y, extent, path, tags)


class Blocks:
    def __init__(self, cache: Path):
        self.root = Path(cache) / "blocks"
        self.template = os.environ.get("RUMOCA_BLOCK_TILES")

    def _source(self):
        if not self.template:
            data = _cached(self.root / "planet.json", lambda: _get(_SOURCE))
            self.template = json.loads(data)["tiles"][0]
        return self.template

    def _tile(self, x, y, zoom=_ZOOM):
        source = self._source()
        column = x % (1 << zoom)
        url = source.format(z=zoom, x=column, y=y)
        path = self.root / _digest(source) / str(zoom) / str(column) / f"{y}.pbf"

        def fetch():
            try:
                return _get(url)
            except HTTPError as error:
                if error.code != 404:
                    raise
                # A missing or expired revision must not become a cached empty city.
                raise FileNotFoundError(f"No vector data at {url}") from error

        return _cached(path, fetch)

    def read(self, lat: float, lon: float, west: float, south: float, span: float,
             airport: Path | tuple[Path, ...] | None = None) -> Path:
        bounds = _bounds(lat, lon, west, south, span)
        source = self._source()
        revision, fields = _extracts(airport)
        out = self.root / _digest(source) / "ways" / f"{_digest(('use-v5', bounds, revision))}.json"
        if out.is_file():
            return out
        left, top, right, bottom = bounds
        cols = range(math.floor(left), math.ceil(right))
        rows = range(max(0, math.floor(top)), min(_COUNT, math.ceil(bottom)))
        if len(cols) * len(rows) > 64:
            raise ValueError("Use a smaller building page")
        jobs = {(x, y): _REQUESTS.submit(self._tile, x, y) for x in cols for y in rows}
        entries = {}
        for (x, y), job in jobs.items():
            for item in _ways(x, y, job.result(), bounds):
                entries[item["id"]] = item
        if fields:
            _airport(entries, fields, bounds)
        data = {"generator": "Rumoca NeuralWorld", "source": source, "airport": revision,
                "copyright": "OpenFreeMap © OpenMapTiles, data from OpenStreetMap",
                "elements": [entries[k] for k in sorted(entries)]}
        _write(out, json.dumps(data, separators=(",", ":")).encode())
        return out
