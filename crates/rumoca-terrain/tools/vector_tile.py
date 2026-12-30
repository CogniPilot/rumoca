# SPDX-License-Identifier: Apache-2.0
"""Small read-only MVT decoder for selected OpenMapTiles layers.

Coordinates stay on the original integer grid until reprojection. A layer's
feature id can denote a whole collection of unrelated building polygons.
"""

import struct


def _uint(data, pos):
    value = 0
    for shift in range(0, 70, 7):
        if pos == len(data):
            break
        byte = data[pos]
        pos += 1
        value |= (byte & 127) << shift
        if byte < 128:
            return value, pos
    raise ValueError("Invalid tile integer")


def _fields(data):
    pos = 0
    while pos < len(data):
        tag, pos = _uint(data, pos)
        number, wire = tag >> 3, tag & 7
        if wire == 0:
            value, pos = _uint(data, pos)
        else:
            if wire == 2:
                size, pos = _uint(data, pos)
            elif wire in (1, 5):
                size = 8 if wire == 1 else 4
            else:
                raise ValueError("Unknown tile field type")
            if pos + size > len(data):
                raise ValueError("Truncated tile")
            value = data[pos : pos + size]
            pos += size
        yield number, value


def _signed(value):
    return (value >> 1) ^ -(value & 1)


def _value(data):
    for key, value in _fields(data):
        if key == 1:
            return value.decode()
        if key in (2, 3):
            return struct.unpack("<f" if key == 2 else "<d", value)[0]
        if key in (4, 5, 7):
            return value
        if key == 6:
            return _signed(value)
    return None


def _tags(data, keys, values):
    tags = {}
    pos = 0
    while pos < len(data):
        k, pos = _uint(data, pos)
        v, pos = _uint(data, pos)
        if k >= len(keys) or v >= len(values):
            raise ValueError("Invalid tile property index")
        tags[keys[k]] = values[v]
    return tags


def _paths(data):
    pos = x = y = 0
    part = []
    while pos < len(data):
        command, pos = _uint(data, pos)
        op, count = command & 7, command >> 3
        if op == 7 and count == 1 and part:
            part.append(part[0])
            yield part
            part = []
            continue
        if op not in (1, 2) or not count:
            raise ValueError("Invalid vector tile geometry")
        if op == 1 and part:
            yield part
            part = []
        for _ in range(count):
            dx, pos = _uint(data, pos)
            dy, pos = _uint(data, pos)
            x += _signed(dx)
            y += _signed(dy)
            part.append((x, y))
    if part:
        yield part


def _layer(data, layers, kinds):
    # Ignore road text, POIs and other large layers without decoding their features.
    if next((v for k, v in _fields(data) if k == 1), b"") not in layers:
        return
    extent = 4096
    keys, values, features = [], [], []
    for key, value in _fields(data):
        if key == 1:
            name = value.decode()
        elif key == 2:
            features.append(value)
        elif key == 3:
            keys.append(value.decode())
        elif key == 4:
            values.append(_value(value))
        elif key == 5:
            extent = value
    if not 1 <= extent <= 1 << 20:
        raise ValueError("Invalid vector extent")
    for feature in features:
        fields = dict(_fields(feature))
        kind = fields.get(3)
        if kind not in kinds:
            continue
        tags = _tags(fields.get(2, b""), keys, values)
        for path in _paths(fields[4]):
            yield name, tags, extent, path


def paths(data, layers=(b"building", b"aeroway"), kinds=(2, 3)):
    """Yield (layer, properties, extent, points) in tile-local, Y-down coordinates."""
    for key, value in _fields(data):
        if key == 3:
            yield from _layer(value, layers, kinds)
