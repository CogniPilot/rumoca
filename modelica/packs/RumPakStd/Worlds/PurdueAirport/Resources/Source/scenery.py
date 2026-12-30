"""Airport façades, reconstructed surroundings, and aerial terrain."""
import gzip
import json
from math import cos, pi, sin
from pathlib import Path
import re

from local_grid import AIRFIELD, BOUNDS, REGION
from mesh import MeshBatch, WORLD, cuboid, frame, material

SOURCE = Path(__file__).resolve().parent


def contains_cell(bounds, corners):
    west, south, east, north = bounds
    return (west <= corners[0][0] and south <= corners[0][1]
            and corners[-1][0] <= east and corners[-1][1] <= north)


def make_ground(ground, snapshots):
    # Keep the photographed ground albedo consistent across all three resolutions.
    albedo = (0.62, 0.73, 0.63)
    context = MeshBatch("USDA July 2025 approach terrain", material(
        "NAIP natural color, approaches", albedo, photo=snapshots / "approaches.jpg"), BOUNDS)
    detailed = MeshBatch("USDA July 2025 airport terrain", material(
        "NAIP natural color, airport", albedo, photo=snapshots / "airfield.jpg"), AIRFIELD)
    regional = MeshBatch("USDA 2025 Lafayette regional terrain", material(
        "NAIP natural color, Lafayette region", albedo, photo=snapshots / "region.jpg"), REGION)
    for i in range(ground.columns - 1):
        for j in range(ground.rows - 1):
            points = ground.corners(i, j)
            target = regional
            if contains_cell(AIRFIELD, points):
                target = detailed
            elif contains_cell(BOUNDS, points):
                target = context
            target.append(points, [(0, 1, 2), (3, 2, 1)])
    water = MeshBatch("Lafayette water", material("River surface", (0.048, 0.108, 0.126), 0.26))
    shores = json.loads(gzip.decompress((SOURCE / "openstreetmap-water.json.gz").read_bytes()))
    for triangle in shores["triangles"]:
        ground.paint(water, triangle, .07)
    return [regional, context, detailed, extend_ground(ground), water]


def extend_ground(ground):
    surrounding = MeshBatch("Terrain beyond the aerial survey",
                            material("Distant Indiana ground", (0.29, 0.33, 0.21)))
    # The far clip plane travels with the camera. Extend only the outer ring
    # so high-speed flights can leave the survey without exposing its edges.
    extent = 256_000
    xs = [-extent, *ground.eastings, extent]
    ys = [-extent, *ground.northings, extent]
    for i, (west, east) in enumerate(zip(xs, xs[1:])):
        for j, (south, north) in enumerate(zip(ys, ys[1:])):
            if i in (0, len(xs)-2) or j in (0, len(ys)-2):
                corners = [(x, y, ground.level(x, y)) for x, y in
                           [(west, south), (east, south), (west, north), (east, north)]]
                surrounding.append(corners, [(0, 1, 2), (3, 2, 1)])
    return surrounding


class AirportBuildings:
    def __init__(self):
        self.walls = MeshBatch("Precast and metal siding", material("Warm gray wall panels", (0.51, 0.50, 0.44)))
        self.brick = MeshBatch("Terminal and operations walls", material("Buff and dark brick", (0.36, 0.29, 0.23)))
        self.steel = MeshBatch("Standing-seam aircraft hangar roofs", material("Galvanized gray", (0.36, 0.38, 0.39)))
        self.red = MeshBatch("T-hangar sheet-metal roofs", material("Muted oxide", (0.26, 0.13, 0.105)))
        self.flat = MeshBatch("Terminal and office roofs", material("Gray thermoplastic roof", (0.39, 0.41, 0.42)))
        self.glass = MeshBatch("Terminal and tower glazing", material("Blue-gray glazing", (0.095, 0.16, 0.19), 0.23))
        self.door = MeshBatch("Aircraft hangar doors", material("Painted steel doors", (0.33, 0.37, 0.39)))
        self.trim = MeshBatch("Airport structure trim", material("Trim and mullions", (0.20, 0.22, 0.22)))

    def shell(self, row, kind, ordinal):
        east, north, up, hx, hy, hz, heading = row
        floor, ridge = up - hz, up + hz
        if kind in {"hangar", "t-hangar"}:
            eave = ridge - min(2.4, 0.14 * hy, hz * 0.37)
            walls = self.walls
            cuboid(walls, (east, north, (floor + eave) / 2, hx, hy, (eave - floor) / 2, heading))
            roof = self.red if kind == "t-hangar" and ordinal in (18, 19, 22, 23) else self.steel
            points = [frame(east, north, heading, x, y, z) for x, y, z in [
                (-hx, -hy, eave), (hx, -hy, eave), (hx, hy, eave), (-hx, hy, eave),
                (-hx, 0, ridge), (hx, 0, ridge),
            ]]
            roof.append(points, [(0, 1, 5, 4), (4, 5, 2, 3), (0, 4, 3), (1, 2, 5)])
            self.hangar_front(row, eave, kind)
            return
        if kind == "tower":
            self.tower(row)
            return
        walls = self.brick if kind == "terminal" or ordinal in (1, 2, 4) else self.walls
        cuboid(walls, (east, north, up - 0.10, hx, hy, hz - 0.10, heading))
        cuboid(self.flat, (east, north, ridge - 0.10, hx, hy, 0.10, heading))
        bands = 2 if kind == "terminal" else 1
        for band in range(bands):
            height = floor + (0.42 + 0.30 * band) * (ridge - floor)
            self.windows(row, height, span=0.89 if kind == "terminal" else 0.69)

    def hangar_front(self, row, eave, kind):
        east, north, up, hx, hy, hz, heading = row
        floor = up - hz
        bays = 6 if kind == "t-hangar" else 2
        rise = (eave - floor) * 0.79
        for k in range(bays):
            along = (k + 0.5) * (1.88 * hx / bays) - 0.94 * hx
            door = frame(east, north, heading, along, -hy - 0.035, floor + rise / 2)
            half_width = 0.84 * hx / bays
            cuboid(self.door, (*door, half_width, 0.052, rise / 2, heading))
            rail = frame(east, north, heading, along, -hy - 0.107, floor + rise * 0.82)
            cuboid(self.trim, (*rail, half_width, 0.018, 0.035, heading))

    def windows(self, row, height, span):
        east, north, _, hx, hy, hz, heading = row
        for side in (-1, 1):
            glass = frame(east, north, heading, 0, side * (hy + 0.04), height)
            cuboid(self.glass, (*glass, hx * span, 0.075, min(hz * 0.27, 1.05), heading))
            for i in range(1, min(12, 2 + int(hx / 2))):
                columns = min(12, 2 + int(hx / 2))
                x = hx * span * (2 * i / columns - 1)
                trim = frame(east, north, heading, x, side * (hy + 0.14), height)
                cuboid(self.trim, (*trim, 0.024, 0.041, min(hz * 0.27, 1.05), heading))

    def tower(self, row):
        east, north, up, hx, hy, hz, heading = row
        floor, full = up - hz, 2 * hz
        cuboid(self.brick, (east, north, floor + full * 0.41, hx * 0.74, hy * 0.74, full * 0.41, heading))
        cuboid(self.glass, (east, north, floor + full * 0.89, hx * 0.93, hy * 0.93, full * 0.10, heading))
        for z in (0.79, 0.985):
            cuboid(self.trim, (east, north, floor + full * z, hx, hy, full * 0.015, heading))

    def batches(self):
        return [self.walls, self.brick, self.steel, self.red, self.flat, self.glass, self.door, self.trim]


def make_buildings(ground):
    owned = AirportBuildings()
    info = (WORLD / "Layout.mo").read_text()
    text = re.search(r'buildingDescription\[\d+\]=\{(.*?)\}', info, re.S)[1]
    types = [entry.split("|")[1] for entry in json.loads("[" + text + "]")]
    for i, (row, subtype) in enumerate(zip(ground.buildings(), types, strict=True)):
        owned.shell(row, subtype, i)
    return owned.batches()


def canopy(batch, east, north, base, height, radius, twist, *, distant=False):
    rings = [(0.36, 0.45), (0.59, 1.0), (0.83, 0.67)]
    if distant:
        rings = [(0.43, 0.79), (0.74, 0.92)]
    steps = 5 if distant else 7
    vertices = []
    for level, spread in rings:
        for i in range(steps):
            theta = i * 2 * pi / steps + twist + 0.15 * level
            scale = spread * radius * (1 + 0.14 * sin(3 * theta))
            vertices.append((east + cos(theta) * scale, north + sin(theta) * scale,
                             base + height * (level + 0.04 * sin(5 * theta))))
    vertices.append((east + radius * 0.12, north, base + height))
    quads = [(a * steps + i, a * steps + (i + 1) % steps, (a + 1) * steps + (i + 1) % steps,
              (a + 1) * steps + i) for a in range(len(rings)-1) for i in range(steps)]
    last = (len(rings) - 1) * steps
    top = [(last + i, last + (i + 1) % steps, last + steps) for i in range(steps)]
    batch.append(vertices, [tuple(reversed(range(steps))), *quads, *top])


def make_trees(ground):
    tree_data = json.loads((SOURCE / "trees.json").read_text())
    crowns = [MeshBatch(f"Canopy clusters {i}", material(f"Midwest broadleaf {i}", color), smooth=True) for i, color in enumerate(
        [(0.091, 0.15, 0.055), (0.073, 0.122, 0.048), (0.117, 0.179, 0.064), (0.092, 0.135, 0.054)])]
    trunks = MeshBatch("Near-field tree trunks", material("Hickory and oak bark", (0.113, 0.084, 0.058)))
    for i, (x, y, height, scale, color) in enumerate(tree_data):
        base = ground.level(x, y)
        radius = max(1.0, min(4.7, height * 0.30)) * scale
        canopy(crowns[color], x, y, base, height, radius, i * 0.85, distant=abs(x)>1800 or abs(y)>900)
        if -1800 < x < 1750 and -1000 < y < 850:
            cuboid(trunks, (x, y, base + height * 0.22, 0.16, 0.16, height * 0.24, 0))
    stands = json.loads(gzip.decompress((SOURCE / "valley-canopy.json.gz").read_bytes()))
    for i, (x, y, height) in enumerate(stands):
        radius = min(8.2, height*.44)
        floor = ground.level(x, y)
        canopy(crowns[i % 4], x, y, floor, height, radius, i * 1.3, distant=True)
        if -2000 < x < 1900 and -1100 < y < 1100:
            cuboid(trunks, (x, y, floor+height*.22, .16, .16, height*.25, 0))
            for j in range(2):
                a = i * 2.47 + j * 2.8
                spread = .56 * radius
                canopy(crowns[(i+j) % 4], x+spread*cos(a), y+spread*sin(a), floor,
                       height*(.74+.115*sin(a)), radius*.73, a, distant=True)
    return [*crowns, trunks]
