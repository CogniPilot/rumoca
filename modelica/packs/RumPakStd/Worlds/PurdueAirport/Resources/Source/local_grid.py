"""Local airport project coordinates used by the pinned scenery data."""
from math import asinh, cos, radians, sin, sqrt, tan

LATITUDE = 40.412875
LONGITUDE = -86.939363
FEET = 0.3048
DATUM = 606 * FEET
BOUNDS = (-3500, -1950, 2900, 2050)
AIRFIELD = (-1200, -650, 1220, 500)
SPACING = 100
REGION_SPACING = 400
REGION_CELLS = (21, 20, 23, 20)
REGION = tuple(edge + sign * count * REGION_SPACING for edge, count, sign in
               zip(BOUNDS, REGION_CELLS, (-1, -1, 1, 1), strict=True))


def region_axis(axis):
    start, end = BOUNDS[axis], BOUNDS[axis + 2]
    outer_start, outer_end = REGION[axis], REGION[axis + 2]
    return [*range(outer_start, start, REGION_SPACING), *range(start, end + 1, SPACING),
            *range(end + REGION_SPACING, outer_end + 1, REGION_SPACING)]

_RADIUS = 6378137
_E2 = 0.00669437999014
_PHI = radians(LATITUDE)
_NS = _RADIUS / sqrt(1 - _E2 * sin(_PHI) ** 2)
_MS = _RADIUS * (1 - _E2) / (1 - _E2 * sin(_PHI) ** 2) ** 1.5
EAST_SCALE = radians(1) * _NS * cos(_PHI)
NORTH_SCALE = radians(1) * _MS
WEB_CENTRE = (_RADIUS * radians(LONGITUDE), _RADIUS * asinh(tan(_PHI)))
WEB_SCALE = (_RADIUS / (_NS * cos(_PHI)), _RADIUS / (_MS * cos(_PHI)))


def enu(longitude, latitude):
    return ((longitude - LONGITUDE) * EAST_SCALE, (latitude - LATITUDE) * NORTH_SCALE)


def web_bounds(bounds):
    return [WEB_CENTRE[i % 2] + coordinate * WEB_SCALE[i % 2] for i, coordinate in enumerate(bounds)]
