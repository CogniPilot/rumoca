"""Render runway pavement and FAA marking patterns on the surveyed footprint."""
from itertools import product
from math import ceil, hypot, pi

from mesh import MeshBatch, frame, material, matrix
import pavement as tarmac

# FAA AC 150/5340-1M, figure A-6. Coordinates in feet from the lower left.
# Inner contours cut through to the actual runway material.
FT = 0.3048
NUMERALS = {
    "0": [[(0, 0), (20, 0), (20, 60), (0, 60)],
          [(5, 10), (15, 10), (15, 50), (5, 50)]],
    "1": [[(2, 0), (7, 0), (7, 60), (2, 60), (0, 58), (0, 50), (2, 50)]],
    "2": [[(0, 0), (20, 0), (20, 10), (5, 10), (5, 17), (20, 40),
           (20, 60), (0, 60), (0, 44), (5, 44), (5, 50), (15, 50), (15, 41), (0, 18)]],
    "3": [[(0, 0), (20, 0), (20, 29), (12, 36), (20, 43), (20, 60),
           (0, 60), (0, 50), (15, 50), (15, 46), (3, 36), (15, 26), (15, 10), (0, 10)]],
    "5": [[(0, 0), (20, 0), (20, 38), (5, 38), (5, 50), (20, 50),
           (20, 60), (0, 60), (0, 28), (15, 28), (15, 10), (0, 10)]],
    "8": [[(0, 0), (20, 0), (20, 30.5), (16.5, 34), (20, 37.5), (20, 60),
           (0, 60), (0, 37.5), (3.5, 34), (0, 30.5)],
          [(5, 10), (15, 10), (15, 29), (5, 29)],
          [(5, 39), (15, 39), (15, 50), (5, 50)]],
}


def paint_bands(outlines):
    """Split an outline with holes into disjoint convex pieces for terrain clipping."""
    levels = sorted({y for ring in outlines for _, y in ring})
    edges = [(a, b) for ring in outlines for a, b in zip(ring, ring[1:] + ring[:1])]
    for low, high in zip(levels, levels[1:]):
        crossings = []
        for (x, y), (u, v) in edges:
            if min(y, v) <= low and high <= max(y, v):
                slope = (u - x) / (v - y)
                crossings.append((x + (low - y) * slope, x + (high - y) * slope))
        crossings.sort(key=sum)
        for left, right in zip(crossings[::2], crossings[1::2], strict=True):
            yield [(left[0], low), (right[0], low), (right[1], high), (left[1], high)]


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
    widths = [max(x for x, _ in NUMERALS[digit][0]) for digit in label]
    gap = 15
    across = (sum(widths) + gap * (len(label) - 1)) / 2
    for digit, width in zip(label, widths, strict=True):
        for band in paint_bands(NUMERALS[digit]):
            ink.polygon([(x_origin + h * FT, (across - x) * FT) for x, h in band])
        across -= width + gap


def centerline(ink, start, end, width):
    # Match the two threshold ends, absorbing any shortfall near the midpoint.
    length = (end - start) / FT
    count = ceil((length + 80) / 200 - 1e-6)
    shortfall = count * 200 - 80 - length
    half = ceil(shortfall / 80)
    reduction = shortfall / (2 * half + 1)
    cursor = start
    for i in range(2 * count - 1):
        span = 120 if i % 2 == 0 else 80
        if abs(i - count + 1) <= half:
            span -= reduction
        if i % 2 == 0:
            ink.box(cursor, cursor + span * FT, 0, width)
        cursor += span * FT


def threshold(ink, label, displacement, width, precision):
    if precision:
        for j in range(12):
            across = ((j - 5.5) * 10 + (2.5 if j >= 6 else -2.5)) * FT
            ink.box(6.096, 51.816, across, 1.8288)
        for side in (-1, 1):
            ink.box(304.8, 350.52, side * 11.43, 6.10)
            for along, stripes in [(152.4, 3), (457.2, 2), (609.6, 1)]:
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
    designate(ink, label, (210 if precision else 20) * FT)


def make_runways(ground):
    aggregate = tarmac.stock()
    runways = matrix("Layout", "runways")
    displacements = matrix("Layout", "thresholdDisplacement")
    batches = []
    for row, displaced, labels, precision in zip(
        runways, displacements, [("10", "28"), ("5", "23")], [True, False], strict=True
    ):
        x, y, heading, length, width = row
        runway_id = "/".join(labels)
        period = tarmac.PERIOD
        asphalt = MeshBatch(runway_id + " surveyed asphalt", tarmac.finish(precision, aggregate),
                            (0, 0, period, period) if precision else (period, 0, 0, period))
        white = MeshBatch(runway_id + " white paint", material("Weathered white " + runway_id, (0.84, 0.85, 0.81)))
        yellow = MeshBatch(runway_id + " yellow paint", material("Safety yellow " + runway_id, (0.84, 0.56, 0.075)))
        lift = 0.040 if precision else 0.015
        pavement = Markings(ground, (x, y, heading), asphalt, lift)
        ink = Markings(ground, (x, y, heading), white, lift + 0.006)
        pavement.box(0, length, 0, width)
        if precision:
            for side in (-1, 1):
                ink.box(0, length, side * (width / 2 - 0.46), 0.9144)
        inset = (310 if precision else 120) * FT
        centerline(ink, displaced[0] + inset, length - displaced[1] - inset,
                   (3 if precision else 1.5) * FT)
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
