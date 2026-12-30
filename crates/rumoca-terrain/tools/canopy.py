# SPDX-License-Identifier: Apache-2.0
"""Read small windows of the CHMv2 global canopy-height layer.

Meta and World Resources Institute (WRI), 2026, CHMv2. Source imagery
for CHM © 2016 Vantor. CC BY 4.0. https://registry.opendata.aws/dataforgood-fb-forestsv2/
Only the cropped height estimates drive stem placement. Unknown is distinct
from a measured clearing, including for partially covered coastal tiles.
"""
from concurrent.futures import ThreadPoolExecutor
from functools import lru_cache
import logging
import math
import os
import struct
import time
from urllib.request import Request, urlopen
import zlib

if __package__:
    from .blocks import _AGENT, _bounds, _cached
else:
    from blocks import _AGENT, _bounds, _cached

_ROOT = "https://dataforgood-fb-data.s3.amazonaws.com/forests/v2/global/dinov3_global_chm_v2_ml3/chm/"
_WORK = ThreadPoolExecutor(max_workers=3, thread_name_prefix="canopy")
_TILE = 512
_HEADER = 96 * 1024
_UNKNOWN = 255


def _range(key, offset, length):
    end = offset + length - 1
    request = Request(_ROOT + key + ".tif", headers={
        "User-Agent": _AGENT, "Range": f"bytes={offset}-{end}"})
    with urlopen(request, timeout=4) as response:
        if (response.status != 206 or not
                response.headers.get("Content-Range", "").startswith(f"bytes {offset}-{end}/")):
            raise ValueError("Canopy source does not support the requested range")
        data = response.read(length + 1)
    if len(data) != length:
        raise ValueError("Truncated canopy data")
    return data


def _block(header, side, index):
    """Find a DEFLATE-compressed 8-bit overview and its optional validity mask."""
    if not header.startswith(b"II*\x00"):
        raise ValueError("Expected a little-endian tiled TIFF")
    offset, found = struct.unpack_from("<I", header, 4)[0], {}
    for _ in range(20):
        if offset == 0:
            break
        count = struct.unpack_from("<H", header, offset)[0]
        offset += 2
        tags = {tag: v for tag, _, _, v in struct.iter_unpack(
            "<HHII", header[offset:offset + count * 12])}
        offset = struct.unpack_from("<I", header, offset + count * 12)[0]
        if tags.get(256) != side or tags.get(257) != side:
            continue
        if (tags.get(322) != _TILE or tags.get(323) != _TILE or tags.get(259) != 8
                or tags.get(317, 1) != 1 or tags.get(277) != 1):
            raise ValueError("Unsupported canopy compression or layout")
        block = tuple(struct.unpack_from("<I", header, tags[k] + 4 * index)[0] for k in (324, 325))
        if not 0 < block[1] < 2 * _TILE ** 2:
            raise ValueError("Invalid canopy block size")
        found[tags[258]] = block
    return found[8], found.get(1)


def _inflate(data, expected):
    decoder = zlib.decompressobj()
    raw = decoder.decompress(data, expected + 1)
    if len(raw) != expected or not decoder.eof or decoder.unused_data:
        raise ValueError("Invalid canopy raster size")
    return raw


def _decode(data, size):
    n = _TILE ** 2
    pixels = _inflate(data[:size], n)
    if size < len(data):
        valid = _inflate(data[size:], n // 8)
        if valid.count(255) != len(valid):
            pixels = bytes(h if valid[i >> 3] & (128 >> (i & 7)) else _UNKNOWN
                           for i, h in enumerate(pixels))
    return pixels


def _quad(x, y):
    return "".join(str(((x >> i) & 1) + 2 * ((y >> i) & 1)) for i in reversed(range(10)))


class Canopy:
    def __init__(self, cache):
        self.root = cache / "chm-v2"
        self.enabled = os.environ.get("RUMOCA_CANOPY", "1") != "0"
        self.retry = {}

    @lru_cache(maxsize=32)
    def _window(self, key, side, index):
        folder = self.root / key
        header = _cached(folder / "header", lambda: _range(key, 0, _HEADER))
        (offset, size), mask = _block(header, side, index)

        def fetch():
            if mask and 0 <= mask[0] - offset - size <= 32:
                # Cloud-optimized TIFFs put the mask immediately after the data.
                data = _range(key, offset, mask[0] + mask[1] - offset)
                data = data[:size] + data[-mask[1]:]
            else:
                data = _range(key, offset, size) + (_range(key, *mask) if mask else b"")
            _decode(data, size)
            return data

        packed = _cached(folder / f"{side}-{index}.z", fetch)
        return _decode(packed, size)

    def _read(self, x, y, side):
        blocks = side // _TILE
        key = _quad(x // blocks, y // blocks)
        if self.retry.get(key, 0) > time.monotonic():
            return None
        try:
            return self._window(key, side, (y % blocks) * blocks + x % blocks)
        except (OSError, ValueError, KeyError, struct.error, zlib.error) as error:
            if len(self.retry) >= 64:
                self.retry.clear()
            self.retry[key] = time.monotonic() + 300
            logging.warning("Canopy %s unavailable, using mapped land cover (%s)", key, error)
            return None

    def read(self, origin, grid, span):
        if not self.enabled:
            return None
        lat = origin["latitude"]
        left, top, right, _ = _bounds(lat, origin["longitude"], grid["west"], grid["south"], span)
        # Match the closest source overview to the four metre planting mask.
        side = 8192 if abs(lat) < 63 else 4096
        scale = side / 16  # z14 vector coordinates to pixels of a z10 TIFF.
        delta = (right - left) * scale / 256

        def axis(start):
            return [divmod(math.floor(start * scale + (i + .5) * delta), _TILE) for i in range(256)]

        xs, ys = axis(left), axis(top)
        columns, rows = {x for x, _ in xs}, {y for y, _ in ys}
        keys = {(x, y) for x in columns for y in rows if 0 <= y < 1024 * side // _TILE}
        if len(keys) > 25:
            return None
        jobs = {k: _WORK.submit(self._read, *k, side) for k in keys}
        tiles = {k: job.result() for k, job in jobs.items()}
        if not any(tiles.values()):
            return None
        return [pixels[j * _TILE + i] if (pixels := tiles.get((x, y))) else _UNKNOWN
                for y, j in ys for x, i in xs]
