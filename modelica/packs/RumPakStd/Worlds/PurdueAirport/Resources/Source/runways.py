"""Render runway pavement and FAA marking patterns on the surveyed footprint."""
from itertools import product
from math import hypot, pi

from mesh import MeshBatch, frame, material, matrix

# Runway block numeral strokes in runway-facing coordinates. The thresholds
# and stripe groups are set out in metres using FAA AC 150/5340-1M.
NUMERALS = {
    "0": [(0.10, 0.0), (0.10, 1.0), (0.90, 1.0), (0.90, 0.0), (0.10, 0.0)],
    "1": [(0.27, 0.77), (0.55, 1.0), (0.55, 0.0)],
    "2": [(0.08, 0.79), (0.08, 1.0), (0.92, 1.0), (0.92, 0.56), (0.08, 0.43), (0.08, 0.0), (0.92, 0.0)],
    "3": [(0.08, 1.0), (0.92, 1.0), (0.92, 0.0), (0.08, 0.0), None, (0.28, 0.50), (0.91, 0.50)],
    "5": [(0.92, 1.0), (0.08, 1.0), (0.08, 0.53), (0.92, 0.53), (0.92, 0.0), (0.08, 0.0)],
    "8": [(0.10, 0.0), (0.10, 1.0), (0.90, 1.0), (0.90, 0.0), (0.10, 0.0), None, (0.11, 0.50), (0.89, 0.50)],
}


class Markings:
    def __init__(self, ground, origin, batch, z):
        self.ground, self.origin, self.batch, self.z = ground, origin, batch, z

    def box(self, start, end, offset, width):
        h = width / 2
        points = [(start, offset - h), (end, offset - h), (end, offset + h), (start, offset + h)]
        self.polygon(points)

    def polygon(self, points):
        footprint = [frame(*self.origin, x, y, 0)[:2] for x, y in points]
        self.ground.paint(self.batch, footprint, self.z)

    def line(self, a, b, width):
        x, y = a
        dx, dy = b[0] - x, b[1] - y
        scale = width / (2 * hypot(dx, dy))
        ox, oy = dy * scale, -dx * scale
        self.polygon([(x + ox, y + oy), (b[0] + ox, b[1] + oy),
                      (b[0] - ox, b[1] - oy), (x - ox, y - oy)])


def designate(ink, label, x_origin):
    centers = [0] if len(label) == 1 else [3.45, -3.45]
    for digit, across in zip(label, centers, strict=True):
        points = [None if point is None else (x_origin + point[1] * 15.0, across - (point[0] - 0.5) * 5.2)
                  for point in NUMERALS[digit]]
        for a, b in zip(points, points[1:]):
            if a is not None and b is not None:
                ink.line(a, b, 1.13)


def threshold(ink, label, displacement, width, precision):
    if precision:
        for j in range(12):
            across = (j - 5.5) * 3.05
            ink.box(6.096, 51.816, across, 1.8288)
        for side in (-1, 1):
            ink.box(304.8, 350.52, side * 11.43, 6.10)
            for along, stripes in [(152.4, 3), (457.2, 2), (609.6, 1), (762.0, 1)]:
                for offset in range(stripes):
                    ink.box(along, along + 22.86, side * (10.66 + 2.42 * offset), 1.83)
    if displacement:
        ink.box(-3.048, 0, 0, width - 1.83)
        for aft in (15, 47, 78):
            if aft + 15 >= displacement:
                continue
            tip = (-aft, 0)
            ink.line(tip, (-aft - 5.8, 1.5), 0.5)
            ink.line(tip, (-aft - 5.8, -1.5), 0.5)
            ink.line((-aft - 5.8, 0), (-aft - 14, 0), 0.5)
    designate(ink, label, 61.0 if precision else 21.0)


def make_runways(ground):
    runways = matrix("Layout", "runways")
    displacements = matrix("Layout", "thresholdDisplacement")
    batches = []
    for row, displaced, labels, precision in zip(
        runways, displacements, [("10", "28"), ("5", "23")], [True, False], strict=True
    ):
        x, y, heading, length, width = row
        runway_id = "/".join(labels)
        asphalt = MeshBatch(runway_id + " surveyed asphalt", material(
            "Grooved asphalt 10/28" if precision else "Asphalt 05/23",
            (0.285, 0.293, 0.288) if precision else (0.329, 0.338, 0.333),
            0.90 if precision else 0.86))
        white = MeshBatch(runway_id + " white paint", material("Weathered white " + runway_id, (0.84, 0.85, 0.81)))
        yellow = MeshBatch(runway_id + " yellow paint", material("Safety yellow " + runway_id, (0.84, 0.56, 0.075)))
        lift = 0.040 if precision else 0.015
        pavement = Markings(ground, (x, y, heading), asphalt, lift)
        ink = Markings(ground, (x, y, heading), white, lift + 0.006)
        pavement.box(0, length, 0, width)
        if precision:
            for side in (-1, 1):
                ink.box(0, length, side * (width / 2 - 0.46), 0.9144)
        start, end = (82, 82) if precision else (41 + displaced[0], 41 + displaced[1])
        for along in range(round(start), round(length - end - 37), 61):
            ink.box(along, along + 36.576, 0, 0.9144 if precision else 0.4572)
        for i, label in enumerate(labels):
            direction = heading + i * pi
            threshold_distance = displaced[i] if i == 0 else length - displaced[i]
            ex, ey, _ = frame(x, y, heading, threshold_distance, 0, 0)
            threshold(Markings(ground, (ex, ey, direction), white, lift + 0.006),
                      label, displaced[i], width, precision)
        if precision:
            make_end_markers(ground, (x, y, heading, length, width), asphalt, yellow, lift)
        batches.extend([asphalt, white, yellow])
    return batches


def make_end_markers(ground, runway, asphalt, yellow, lift):
    x, y, heading, length, width = runway
    for side, depth in [(0, 55), (1, 43)]:
        east, north, _ = frame(x, y, heading, side * length, 0, 0)
        origin = (east, north, heading + side * pi)
        Markings(ground, origin, asphalt, lift - 0.008).box(-depth, 0, 0, width)
        paint = Markings(ground, origin, yellow, lift - 0.002)
        for along, wing in product(range(1, depth - 11, 14), (-1, 1)):
            paint.line((-along, 0), (-along - 10, wing * (width / 2 - 0.6)), 0.75)
    marking = Markings(ground, (x, y, heading), yellow, lift + 0.007)
    for i in range(4):
        start = 4600 * 0.3048 - 1.5 + 0.9 * i
        if i < 2:
            marking.box(start, start + 0.3, 0, width - 1.8)
        else:
            for across in range(-20, 21, 3):
                marking.box(start, start + 0.3, across, 1.5)
