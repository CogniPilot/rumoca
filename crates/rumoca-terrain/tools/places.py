# SPDX-License-Identifier: Apache-2.0
"""Local populated-place search for NeuralEarth.

Display "Place search © GeoNames (indexed), CC BY 4.0" with links to
https://www.geonames.org/ and https://creativecommons.org/licenses/by/4.0/.
Source and fields: https://download.geonames.org/export/dump/readme.txt
The first search pins the cities1000 extract. Remove the cached index to refresh.
"""

import io
from http.client import HTTPException
import logging
from pathlib import Path
import re
import sqlite3
import tempfile
import threading
import time
import unicodedata
from urllib.request import Request, urlopen
import zipfile
import zlib

SOURCE = "https://download.geonames.org/export/dump/cities1000.zip"
AGENT = "Rumoca-NeuralEarth/1.0 (+https://github.com/CogniPilot/rumoca)"
_ARCHIVE_LIMIT = 32 * 1024 * 1024
_TEXT_LIMIT = 96 * 1024 * 1024
_MARKS = re.compile(r"[\u0300-\u036f]")
_PUNCTUATION = re.compile(r"[\W_]+")


def _key(text):
    plain = _MARKS.sub("", unicodedata.normalize("NFKD", text.casefold()))
    return _PUNCTUATION.sub(" ", plain).strip()


def _download():
    with urlopen(Request(SOURCE, headers={"User-Agent": AGENT}), timeout=20) as response:
        raw = response.read(_ARCHIVE_LIMIT + 1)
    if len(raw) > _ARCHIVE_LIMIT:
        raise ValueError("Oversized GeoNames archive")
    return raw


def _rows(source):
    for line in source:
        fields = line.decode("utf-8").split("\t")
        if len(fields) < 19 or fields[6] != "P":
            continue
        lat, lon = float(fields[4]), float(fields[5])
        if not (-90 <= lat <= 90 and -180 <= lon <= 180):
            continue
        # Keep one row per location, including aliases in other scripts.
        name = fields[1]
        key = _key(fields[2]) or _key(name)
        aliases = _key(name + "," + fields[3])
        yield (int(fields[0]), key, name, fields[8], fields[10], lat, lon,
               int(fields[14] or 0), " " + aliases + " ")


def _build(path):
    archive = path.with_name("cities1000.zip")
    if archive.is_file() and archive.stat().st_size > _ARCHIVE_LIMIT:
        raise ValueError("Oversized GeoNames archive")
    raw = archive.read_bytes() if archive.is_file() else _download()
    with zipfile.ZipFile(io.BytesIO(raw)) as source, tempfile.TemporaryDirectory(dir=path.parent) as tmp:
        member = source.getinfo("cities1000.txt")
        if member.file_size > _TEXT_LIMIT:
            raise ValueError("Oversized GeoNames data")
        target = Path(tmp) / path.name
        db = sqlite3.connect(target)
        try:
            db.execute("CREATE TABLE places(id INTEGER PRIMARY KEY, key TEXT, name TEXT,"
                       "country TEXT, region TEXT, latitude REAL, longitude REAL,"
                       "population INTEGER, aliases TEXT)")
            with source.open(member) as rows:
                db.executemany("INSERT INTO places VALUES (?,?,?,?,?,?,?,?,?)", _rows(rows))
            if db.execute("SELECT 1 FROM places LIMIT 1").fetchone() is None:
                raise ValueError("Empty GeoNames data")
            db.execute("CREATE INDEX by_name ON places(key)")
            db.commit()
        finally:
            db.close()
        target.replace(path)


def _lookup(db, key, region):
    columns = "name, country, latitude, longitude"
    scope = " AND (?='' OR country=? OR region=?)"
    args = (region,) * 3
    rows = db.execute(
        f"SELECT {columns}, key=? AS exact FROM places WHERE key>=? AND key<?" + scope +
        " ORDER BY exact DESC, population DESC, id LIMIT 12",
        (key, key, key + "\U0010ffff", *args),
    ).fetchall()
    # Bounded secondary scan for alternate, local-script or noninitial names.
    if len(rows) < 12 and (not rows or not rows[0]["exact"]) and (len(key) > 2 or not key.isascii()):
        aliases = db.execute(
            f"SELECT {columns}, instr(aliases,?)>0 AS exact FROM places WHERE NOT (key>=? AND key<?)"
            " AND instr(aliases,?)>0" + scope +
            " ORDER BY exact DESC, population DESC, id LIMIT 12",
            (" " + key + " ", key, key + "\U0010ffff", " " + key, *args),
        ).fetchall()
        rows = [r for r in aliases if r["exact"]] + rows + [r for r in aliases if not r["exact"]]
    return [{k: row[k] for k in ("name", "country", "latitude", "longitude")} for row in rows[:12]]


class Places:
    def __init__(self, cache: Path):
        self.path = Path(cache) / "places-cities1000-v1.sqlite"
        self.lock = threading.Lock()
        self.retry = 0.

    def search(self, q: str) -> list[dict]:
        """Search a city name with optional comma-separated country or region code."""
        text, _, region = q[:120].partition(",")
        key = _key(text)
        if not key:
            return []
        with self.lock:
            if time.monotonic() < self.retry:
                return []
            try:
                if not self.path.is_file():
                    self.path.parent.mkdir(parents=True, exist_ok=True)
                    _build(self.path)
                db = sqlite3.connect(self.path.resolve().as_uri()+"?mode=ro", uri=True)
                try:
                    db.row_factory = sqlite3.Row
                    return _lookup(db, key, region.strip().upper())
                finally:
                    db.close()
            except (OSError, HTTPException, ValueError, KeyError, sqlite3.Error,
                    zipfile.BadZipFile, zlib.error) as error:
                self.retry = time.monotonic() + 60
                logging.warning("Place search unavailable: %s", error)
                return []
