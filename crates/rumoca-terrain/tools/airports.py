# SPDX-License-Identifier: Apache-2.0
"""Airport directory and lazy OSM extracts for the terrain aerodrome command.

OurAirports (public domain, https://ourairports.com/data/) supplies the index
and fallback axes. Real map extracts are © OpenStreetMap contributors, ODbL,
https://www.openstreetmap.org/copyright. For simulation only.
"""

import argparse
from bisect import bisect_left
import csv
from dataclasses import dataclass
import json
import logging
import math
import re
import tempfile
import threading
import unicodedata
import urllib.parse
import urllib.request
from pathlib import Path

DIRECTORY = "https://davidmegginson.github.io/ourairports-data/"
OVERPASS = "https://overpass-api.de/api/interpreter"
AGENT = "Rumoca-NeuralEarth/1.0 (+https://github.com/CogniPilot/rumoca)"
MAX_BYTES = 32 * 1024 * 1024
METRES = 0.3048
RANK = {"large_airport": 0, "medium_airport": 1, "small_airport": 2}


def _request(url, query=None):
    post = urllib.parse.urlencode({"data": query}).encode() if query else None
    request = urllib.request.Request(url, data=post, headers={"User-Agent": AGENT})
    with urllib.request.urlopen(request, timeout=35) as response:
        data = response.read(MAX_BYTES + 1)
    if len(data) > MAX_BYTES:
        raise ValueError(f"Response exceeds {MAX_BYTES} bytes for {url}")
    return data


def _save(path, data):
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as tmp:
        tmp.write(data)
    Path(tmp.name).replace(path)


def _rows(cache, filename):
    path = cache / filename
    if not path.exists():
        data = _request(DIRECTORY + filename)
        if not data.lstrip(b'\xef\xbb\xbf"').startswith(b"id"):
            raise ValueError(f"Invalid OurAirports response for {filename}")
        _save(path, data)
    with path.open(encoding="utf-8-sig", newline="") as source:
        yield from csv.DictReader(source)


def _key(text):
    folded = unicodedata.normalize("NFKD", text.casefold())
    plain = "".join(c for c in folded if not unicodedata.combining(c))
    return " ".join(re.findall(r"\w+", plain))


def _point(row, prefix):
    lat, lon = (row[prefix + "_" + name + "_deg"] for name in ("latitude", "longitude"))
    return (float(lat), float(lon)) if lat and lon else None


def _ends(row, center):
    a, b = _point(row, "le"), _point(row, "he")
    if a and b:
        return a, b
    # For sparse records anchor at the known endpoint, or at the airport
    # centre when only a heading and declared length are available.
    heading = row.get("le_heading_degT", "")
    if not heading and row.get("he_heading_degT"):
        heading = float(row["he_heading_degT"]) + 180
    if heading == "" or not row["length_ft"]:
        return None
    bearing = math.radians(float(heading))
    distance = math.degrees(float(row["length_ft"]) * METRES / 6378137)
    dy = distance * math.cos(bearing)
    dx = distance * math.sin(bearing) / math.cos(math.radians(center[0]))

    def move(p, factor):
        return p[0] + factor * dy, p[1] + factor * dx

    if not a:
        a = move(b, -1) if b else move(center, -0.5)
    return a, b or move(a, 1)


@dataclass(slots=True)
class _Axis:
    """Only keep the fields needed to reconstruct the runway or bound a map query."""
    id: int
    ends: tuple
    surface: str
    reference: str
    width: float
    lo: float
    hi: float


def _axis(row, center):
    ends = _ends(row, center)
    if not ends or ends[0] == ends[1]:
        return None
    if not all(abs(lat) < 90 and abs(lon) <= 180 for lat, lon in ends):
        return None
    length = float(row["length_ft"] or 0)
    lo = float(row["le_displaced_threshold_ft"] or 0) / length if length else 0
    hi = 1 - (float(row["he_displaced_threshold_ft"] or 0) / length if length else 0)
    if not 0 <= lo < hi <= 1:
        return None
    # Only infer paving where a surface is known. Other axes still inform
    # the search envelope for an explicitly requested map.
    surface = row["surface"].strip().upper()
    pavement = ""
    if surface.startswith(("CON", "PCC")):
        pavement = "concrete"
    elif surface.startswith(("ASP", "BIT", "PEM", "MAC", "PAV", "TAR")):
        pavement = "asphalt"
    return _Axis(int(row["id"]), ends, pavement, row["le_ident"] + "/" + row["he_ident"],
                 float(row["width_ft"] or 0) * METRES, lo, hi)


def _fallback(axes):
    ways = []
    for axis in axes:
        if not axis.surface:
            continue
        tags = {"aeroway": "runway", "ref": axis.reference, "surface": axis.surface}
        if axis.width:
            tags["width"] = str(axis.width)

        def at(t):
            return dict(zip(("lat", "lon"), (x + t * (y - x) for x, y in zip(*axis.ends))))

        lo, hi = axis.lo, axis.hi
        for i, (start, stop) in enumerate(((lo, hi), (0, lo), (hi, 1))):
            if start == stop:
                continue
            props = dict(tags, runway="displaced_threshold") if i else tags
            ways.append(dict(type="way", id=3 * axis.id + i, tags=props,
                             geometry=[at(start), at(stop)]))
    return {"generator": "OurAirports runway fallback", "elements": ways}


def _query(center, axes):
    lat, lon = center
    points = [p for axis in axes for p in axis.ends]
    scale = math.cos(math.radians(lat))
    radius = max((math.hypot(y-lat, (x-lon)*scale) * 111320 for y, x in points), default=2000)
    dy = min(6000, max(1200, radius + 800)) / 111320
    dx = dy / scale
    bbox = f"({lat-dy:.7f},{lon-dx:.7f},{lat+dy:.7f},{lon+dx:.7f})"
    roles = "runway|taxiway|apron|holding_position|terminal|hangar|aerodrome"
    return (f'[out:json][timeout:25][maxsize:67108864];('
            f'way["aeroway"~"^({roles})$"]{bbox};node["aeroway"="holding_position"]{bbox};'
            f'way["building"]{bbox};);out geom;')


def _usable(data):
    if not isinstance(data, dict) or data.get("remark"):
        return False
    for way in data.get("elements", ()):
        tags = way.get("tags", {})
        if (way.get("type") == "way" and tags.get("aeroway") == "runway"
                and tags.get("runway") != "displaced_threshold"
                and tags.get("surface") not in {"grass", "dirt", "unpaved", "gravel", "sand", "water"}
                and len(way.get("geometry", ())) >= 2):
            return True
    return False


def _south(lat):
    return -math.asinh(math.tan(math.radians(lat)))


class Airports:
    def __init__(self, cache: Path):
        self.cache = Path(cache)
        self.cache.mkdir(parents=True, exist_ok=True)
        self.records = {}
        self.index = []
        self._runways = None
        self._lock = threading.Lock()
        for row in _rows(self.cache, "airports.csv"):
            code = row["ident"]
            if row["type"] not in RANK or not re.fullmatch(r"[\w-]+", code):
                continue
            lat, lon = float(row["latitude_deg"]), float(row["longitude_deg"])
            label = dict(code=code, iata=row["iata_code"], name=row["name"], latitude=lat, longitude=lon)
            self.records[code] = (lat, lon, float(row["elevation_ft"] or 0) * METRES)
            names = _key(row["name"] + " " + row["municipality"])
            codes = tuple(_key(c) for c in (code, row["icao_code"], row["iata_code"], row["gps_code"]) if c)
            self.index.append((codes, names, RANK[row["type"]], label))
        self._locations = sorted((_south(lat), math.radians(lon), code)
                                 for code, (lat, lon, _) in self.records.items())

    def _axes(self, ident):
        # Build once on first use, even when adjacent pages load concurrently.
        with self._lock:
            if self._runways is None:
                active = {}
                for row in _rows(self.cache, "runways.csv"):
                    code = row["airport_ident"]
                    if code not in self.records or row["closed"] == "1":
                        continue
                    try:
                        axis = _axis(row, self.records[code][:2])
                    except ValueError as error:
                        logging.warning("Ignoring malformed runway for %s (%s)", code, error)
                        continue
                    if axis:
                        active.setdefault(code, []).append(axis)
                self._runways = active
        return self._runways.get(ident, ())

    def _passing_path(self, ident):
        # Both explicitly selected and passing extracts are validated before
        # publication. Always prefer the richer map after an explicit visit.
        for kind in ("osm", "runways", "passing"):
            path = self.cache / f"{ident}.{kind}.json"
            if path.is_file():
                return path
        return None

    def nearby(self, lat: float, lon: float, west: float, south: float, span: float) -> list[str]:
        """Airport reference points in the half-open east/south chart square."""
        if not (abs(lat) < 85.051129 and abs(lon) <= 180 and span > 0
                and all(map(math.isfinite, (west, south, span)))):
            raise ValueError("Invalid airport chart request")
        x0, y0 = math.radians(lon), _south(lat)
        scale = 6378137 * math.cos(math.radians(lat))
        # Pad the broad search by a metre to avoid rounding across an edge.
        # Compare in local metres with exactly the same operations as Chart.
        first = bisect_left(self._locations, (y0 + (south - 1) / scale,))
        end = bisect_left(self._locations, (y0 + (south + span + 1) / scale,))
        found = []
        for y, x, ident in self._locations[first:end]:
            if not (west <= (x - x0) * scale < west + span
                    and south <= (y - y0) * scale < south + span):
                continue
            if self._passing_path(ident) or any(axis.surface for axis in self._axes(ident)):
                found.append(ident)
        return sorted(found)

    def passing(self, ident: str) -> tuple[float, float, float, Path]:
        """Use an existing extract or local runway data without querying Overpass."""
        if ident not in self.records:
            raise ValueError(f"Unknown airport {ident!r}")
        lat, lon, elevation = self.records[ident]
        path = self._passing_path(ident)
        if path is None:
            data = _fallback(self._axes(ident))
            if not _usable(data):
                raise ValueError(f"No usable paved runway for {ident}")
            path = self.cache / f"{ident}.passing.json"
            _save(path, json.dumps(data, allow_nan=False, separators=(",", ":")).encode())
        return lat, lon, elevation, path

    def _matches(self, query):
        key = _key(query.strip())
        results = []
        for codes, names, rank, label in self.index:
            if key and key not in names and not any(key in c for c in codes):
                continue
            match = (0 if key == codes[0] else 1 if key in codes else
                     2 if key and key == _key(label["name"]) else 3 if names.startswith(key) else 4)
            results.append((match, rank, label["code"], label))
        return sorted(results)

    def search(self, query: str) -> list[dict]:
        return [row[-1] for row in self._matches(query)[:25]]

    def resolve(self, code: str) -> tuple[float, float, float, Path]:
        if not _key(code):
            raise ValueError("Enter an airport identifier or name")
        matches = self._matches(code)
        if not matches:
            raise ValueError(f"Unknown airport {code!r}")
        if len(matches) > 1 and matches[0][0] == matches[1][0]:
            options = ", ".join(row[2] for row in matches[:5])
            raise ValueError(f"Ambiguous airport {code!r}. Choose a code such as {options}")
        ident = matches[0][2]
        lat, lon, elevation = self.records[ident]
        osm = self.cache / f"{ident}.osm.json"
        fallback = self.cache / f"{ident}.runways.json"
        if osm.exists():
            return lat, lon, elevation, osm
        if fallback.exists():
            return lat, lon, elevation, fallback
        try:
            axes = self._axes(ident)
        except (OSError, ValueError) as error:
            logging.warning("Runway directory unavailable (%s), trying map only", error)
            axes = []
        center = lat, lon
        try:
            data = _request(OVERPASS, _query(center, axes))
            if not _usable(json.loads(data)):
                raise ValueError("No mapped paved runway in Overpass response")
            _save(osm, data)
            return lat, lon, elevation, osm
        except (OSError, ValueError) as error:
            logging.warning("%s map unavailable (%s), checking OurAirports", ident, error)
            data = _fallback(axes)
            if not _usable(data):
                raise ValueError(f"No usable runway data for {ident}. Map lookup failed: {error}") from error
            _save(fallback, json.dumps(data, allow_nan=False, separators=(",", ":")).encode())
            return lat, lon, elevation, fallback


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--cache", type=Path, required=True)
    parser.add_argument("--resolve", action="store_true")
    parser.add_argument("query", nargs="?", default="")
    args = parser.parse_args()
    directory = Airports(args.cache)
    try:
        print(json.dumps(directory.resolve(args.query) if args.resolve else directory.search(args.query),
                         default=str, ensure_ascii=False, indent=2))
    except (OSError, ValueError) as error:
        parser.error(str(error))
