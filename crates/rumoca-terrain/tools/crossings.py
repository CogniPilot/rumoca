# SPDX-License-Identifier: Apache-2.0
"""Supply the shared Modelica deck fitter with mapped paths and terrain samples."""
import math


def projector(origin):
    radius = 6378137 * math.cos(math.radians(origin['latitude']))

    def north(lat):
        return math.asinh(math.tan(math.radians(lat)))

    base = north(origin['latitude'])

    def local(p):
        return [radius * math.radians(p['lon'] - origin['longitude']),
                radius * (north(p['lat']) - base)]

    return local


def _width(tags):
    try:
        width = float(str(tags['width']).rstrip('m'))
    except (KeyError, ValueError):
        return 0.
    return width if math.isfinite(width) and width > 0 else 0.


def _roads(bridges, local):
    # These carriageways already include walks on their raised sections.
    for tags, geometry in bridges:
        if tags.get('highway') not in ('primary', 'secondary', 'tertiary',
                                       'residential', 'living_street', 'unclassified'):
            continue
        points = [local(p) for p in geometry]
        # Allow for sidewalk width and vector tile quantisation at the road edge.
        margin = min(16., (_width(tags) or 8.) / 2) + 3.
        for a, b in zip(points, points[1:]):
            length = math.dist(a, b)
            if length > 0:
                yield a, ((b[0] - a[0]) / length, (b[1] - a[1]) / length), length, margin


def _overlap(a, b, road):
    """Fractional interval of this walk running along one carriageway segment."""
    (x, y), (dx, dy), length, margin = road
    sx, sy = a[0] - x, a[1] - y
    px, py = b[0] - a[0], b[1] - a[1]
    along, across = dx * px + dy * py, dx * py - dy * px
    if abs(across) > abs(along) / 3:  # A crossing, not a parallel walk.
        return None
    lo, hi = 0., 1.
    for start, delta, left, right in (
            (dx * sx + dy * sy, along, 0., length),
            (dx * sy - dy * sx, across, -margin, margin)):
        if delta == 0:
            if not left <= start <= right:
                return None
            continue
        u, v = (left - start) / delta, (right - start) / delta
        lo, hi = max(lo, min(u, v)), min(hi, max(u, v))
        if lo >= hi:
            return None
    return lo, hi


def _sidewalk(points, roads):
    total = covered = 0.
    for a, b in zip(points, points[1:]):
        length = math.dist(a, b)
        total += length
        # Union adjacent and overlapping ways. Divided roads must not count
        # the same part of a crossing twice.
        end = 0.
        intervals = (_overlap(a, b, segment) for segment in roads)
        for lo, hi in sorted(i for i in intervals if i is not None):
            covered += length * max(0., hi - max(lo, end))
            end = max(end, hi)
    return total > 0 and covered >= .80 * total


def paths(origin, ways, x, z, span):
    local = projector(origin)
    bridges = [(way['tags'], way.get('geometry', [])) for way in ways
               if way['tags'].get('bridge') == 'yes']
    roads = list(_roads(bridges, local))
    for tags, geometry in bridges:
        if tags.get('highway') not in ('footway', 'cycleway', 'path', 'pedestrian'):
            continue
        points = [local(p) for p in geometry]
        if len(points) < 2:
            continue
        a, b = points[0], points[-1]
        # Each path is present in every overlapping road request. Give one
        # page the whole span, including piers and both approach contacts.
        if (math.floor((a[0] + b[0]) / (2*span)) != x or
                math.floor(-(a[1] + b[1]) / (2*span)) != z):
            continue
        if not _sidewalk(points, roads):
            yield dict(points=points, shared=tags['highway'] == 'cycleway', width=_width(tags))


def terrain_cells(lines, span):
    cells = set()
    for line in lines:
        xs, ys = zip(*line['points'])
        for i in range(math.floor(min(xs)/span), math.floor(max(xs)/span)+1):
            for j in range(math.floor(-max(ys)/span), math.floor(-min(ys)/span)+1):
                cells.add((i, j))
    return sorted(cells)
