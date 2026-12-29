"""Build the editable FreeCAD SUV and tessellate the same parts for Bundle Lab.

Run inside FreeCAD's Python console with SUV_OUTPUT_DIR set to a scratch folder.
CAD coordinates are millimetres, with +Y forward and +Z up. The GLB uses metres.
"""

import json
import math
import os
import struct
from array import array
from functools import lru_cache
from pathlib import Path

import FreeCAD as App
import MeshPart
import Part


V = App.Vector
DOC = App.newDocument("ParkSUV")
# Defender 110 proportions and 255/60 R20 wheels, in millimetres.
WHEELBASE = 3022.6
HALF_TRACK = 853
TIRE_RADIUS = 407
JOUNCE = 60
REBOUND = 135
# The complete road wheel fits within 414 mm of its pivot, including its tread
# shoulders and rim. Leave room for clearance and tessellation of concave cuts.
WHEEL_SWEEP_RADIUS = 428
ROOF_HEIGHT = 1966
GROUND_CLEARANCE = 226
FRONT_BUMPER = 2360
REAR_BUMPER = -2398
SPARE_BACK = -2656
GAUGE_Y = 623
GAUGE_Z = 1451
GAUGE_SWEEP = 135
GAUGES = (("Speedometer", -535, 150, 5, range(10, 151, 20)),
          ("Tachometer", -309, 7000, 200, range(0, 7001, 1000)))


def linear(channel):
    value = channel / 255
    return value / 12.92 if value <= .04045 else ((value + .055) / 1.055) ** 2.4


def rgb(color):
    return [linear((color >> shift) & 255) for shift in (16, 8, 0)]


def material(name, color, roughness, metallic=0, alpha=1, emission=None):
    surface = {
        "name": name,
        "pbrMetallicRoughness": {"baseColorFactor": [*rgb(color), alpha],
                                "metallicFactor": metallic, "roughnessFactor": roughness},
    }
    if alpha < 1:
        surface.update(alphaMode="BLEND", doubleSided=True)
    if emission is not None:
        surface["emissiveFactor"] = rgb(emission)
    return surface


MATERIALS = [
    material("BodyPaint", 0xEEEDE6, .28, .05),
    material("RoofPaint", 0x20242A, .22, .23),
    material("WheelPaint", 0x292B30, .32, .57),
    material("Bumper", 0x242930, .69),
    material("BrightTrim", 0xABB8BF, .3, .62),
    material("MirrorGlass", 0x81919B, .18, .65),
    material("Glazing", 0x6E8D9A, .17, alpha=.25),
    material("PrivacyGlass", 0x233B48, .16, alpha=.60),
    material("Tire", 0x232426, .93),
    material("SeatLeather", 0xD4CABA, .69),
    material("SeatInsert", 0xABA397, .84),
    material("CabinTrim", 0x2E353A, .6),
    material("CabinDisplay", 0x1C3444, .36, emission=0x233E50),
    material("CabinInstruments", 0x6BADBC, .42, emission=0x58828E),
    material("DialFace", 0x171B20, .71),
    material("DialBezel", 0x888D96, .36, .58),
    material("DialMark", 0xDDE7ED, .52, emission=0xC1D7E6),
    material("DialRedline", 0xE53B32, .52, emission=0xC62224),
    material("InstrumentCenter", 0x182028, .62, emission=0x19252E),
    material("Headlights", 0xA8BEC8, .25, .15, emission=0xFFF0D1),
    material("DaytimeRunningLights", 0xC7DBE4, .25, .15, emission=0xF1FAFF),
    material("ReverseLights", 0x9EAAB1, .26, emission=0xFFF4E7),
    material("TailLights", 0x9D2733, .26, emission=0xE31B2C),
    material("BrakeLights", 0x97313A, .26, emission=0xFF1611),
    material("LeftIndicators", 0xAD641B, .33, emission=0xFF9812),
    material("RightIndicators", 0xAD641B, .33, emission=0xFF9812),
    material("CabinDome", 0xC9BAA0, .44, emission=0xFFE0AE),
    material("LampBacking", 0x343D45, .45, .22),
    material("BrakeSteel", 0x697074, .63, .38),
    material("HeadlampBezel", 0x434A51, .36, .16),
    material("HeadlampReflector", 0xA6B1BC, .24, .24),
    material("HeadlampOptics", 0x74929F, .2, .12, alpha=.46),
    material("HeadlampCover", 0xC6D8E6, .15, alpha=.13),
]
MATERIAL_INDEX = {surface["name"]: index for index, surface in enumerate(MATERIALS)}
for name in ("Headlights", "DaytimeRunningLights", "ReverseLights", "TailLights",
             "BrakeLights", "LeftIndicators", "RightIndicators", "CabinDome"):
    MATERIALS[MATERIAL_INDEX[name]].setdefault("extensions", {})["KHR_materials_emissive_strength"] = {"emissiveStrength": 0}
for name in ("BodyPaint", "RoofPaint"):
    MATERIALS[MATERIAL_INDEX[name]]["extensions"] = {
        "KHR_materials_clearcoat": {"clearcoatFactor": .46, "clearcoatRoughnessFactor": .2},
    }


class Assembly:
    def __init__(self, name, at=(0, 0, 0), parent=None, rotation=None, mirror_size=None):
        self.name = name
        self.at = at
        self.rotation = rotation
        self.mirror_size = mirror_size
        self.parts = []
        self.children = []
        self.cad = DOC.addObject("App::Part", name)
        self.cad.Placement.Base = V(*at)
        if rotation is not None:
            self.cad.Placement.Rotation = rotation
        if parent is not None:
            parent.children.append(self)
            parent.cad.addObject(self.cad)

    def add(self, name, surface, shape, smooth=True):
        if shape.isNull() or not shape.isValid():
            raise RuntimeError(f"Invalid solid or surface for {name}")
        part = DOC.addObject("Part::Feature", name)
        part.Label = name
        part.Shape = shape
        self.cad.addObject(part)
        part.addProperty("App::PropertyString", "SurfaceFinish", "Visualization")
        part.SurfaceFinish = surface
        index = MATERIAL_INDEX[surface]
        if App.GuiUp:
            finish = MATERIALS[index]["pbrMetallicRoughness"]["baseColorFactor"]
            part.ViewObject.ShapeColor = tuple(channel ** (1 / 2.2) for channel in finish[:3])
            part.ViewObject.Transparency = round(100 * (1 - finish[3]))
        self.parts.append((index, shape, smooth))


def wire(points):
    return Part.makePolygon([*points, points[0]])


def rounded_outline(width, height, radius):
    points = []
    for sx, sy, start in [(1, 1, 0), (-1, 1, 90), (-1, -1, 180), (1, -1, 270)]:
        for angle in range(start, start + 91, 15):
            radians = math.radians(angle)
            points.append((sx * (width / 2 - radius) + radius * math.cos(radians),
                           sy * (height / 2 - radius) + radius * math.sin(radians)))
    return points


def rounded_wire(x, y, z, width, length, radius):
    return wire([V(x + u, y + v, z) for u, v in rounded_outline(width, length, radius)])


def cushion(x, y, z, width, length, height, radius):
    inset = min(10, height * .1)
    return Part.makeLoft([
        rounded_wire(x, y, z, width - 2 * inset, length - 2 * inset, radius),
        rounded_wire(x, y, z + height * .22, width, length, radius),
        rounded_wire(x, y, z + height * .8, width, length, radius),
        rounded_wire(x, y, z + height, width - 2 * inset, length - 2 * inset, radius),
    ], True, True)


def cylinder(radius, height, at, axis=(0, 0, 1)):
    return Part.makeCylinder(radius, height, V(*at), V(*axis))


def face(points, outward=None):
    outline = [V(*point) for point in points]
    if outward is not None and (outline[1] - outline[0]).cross(outline[2] - outline[0]).dot(V(*outward)) < 0:
        outline.reverse()
    origin, *outline = outline
    return Part.makeCompound([Part.Face(wire([origin, a, b])) for a, b in zip(outline, outline[1:])])


def stroke(points, radius):
    parts = []
    for start, end in zip(points, points[1:]):
        base = V(*start)
        delta = V(*end) - base
        parts.append(Part.makeCylinder(radius, delta.Length, base, delta.normalize()))
    return Part.makeCompound(parts)


def section(y, half_width, bottom, belt):
    dz = belt - bottom
    right = [(0, bottom), (.84, bottom), (.94, bottom + .07 * dz),
             (.99, bottom + .25 * dz), (1, bottom + .72 * dz),
             (.99, bottom + .91 * dz), (.955, belt - .025 * dz),
             (.88, belt), (0, belt)]
    outline = right + [(-x, z) for x, z in reversed(right[1:-1])]
    return wire([V(half_width * x, y, z) for x, z in outline])


def shell(sections):
    return Part.makeLoft([section(*dimensions) for dimensions in sections], True, True)


def wheel_sweeps():
    sweeps = []
    for y in (-WHEELBASE / 2, WHEELBASE / 2):
        for x in (-HALF_TRACK, HALF_TRACK):
            low = (x, y, TIRE_RADIUS - REBOUND)
            high = (x, y, TIRE_RADIUS + JOUNCE)
            sweeps.append(cylinder(WHEEL_SWEEP_RADIUS, JOUNCE + REBOUND, low).fuse([
                Part.makeSphere(WHEEL_SWEEP_RADIUS, V(*low)),
                Part.makeSphere(WHEEL_SWEEP_RADIUS, V(*high)),
            ]).removeSplitter())
    return sweeps


def exterior(chassis, sweeps):
    body = shell([
        (-2362, 778, 529, 1224), (-2340, 891, 470, 1260), (-2272, 955, 424, 1278),
        (-2140, 989, 403, 1283), (-1690, 1000, 411, 1295), (-1420, 1000, 416, 1300),
        (-1060, 975, 419, 1298), (240, 970, 419, 1297), (829, 981, 419, 1302),
        (1220, 1002, 423, 1310), (1650, 1002, 425, 1310), (1985, 985, 433, 1298),
        (2190, 956, 459, 1254), (2295, 917, 487, 1196), (2318, 839, 515, 1166),
        (2329, 774, 550, 1140),
    ])
    # Open the cabin below the beltline, leaving the floor, doors and tailgate solid.
    cabin = cushion(0, -553, 725, 1760, 3144, 770, 120)
    body = body.cut(cabin)
    for y in (-WHEELBASE / 2, WHEELBASE / 2):
        for side in (-1, 1):
            axis = (side, 0, 0)
            # The exposed cap needs clearance from the painted cut face at
            # x=414 mm. A coplanar cap flickers between both materials.
            pocket = body
            body = body.cut(cylinder(497, 675, (side * 414, y, TIRE_RADIUS), axis))
            liner = cylinder(490, 4, (side * 412, y, TIRE_RADIUS), axis)
            liner = liner.common(Part.makeBox(2250, 1100, 460, V(-1125, y - 550, 430)))
            lip_outer = cylinder(493, 665, (side * 422, y, TIRE_RADIUS), axis)
            lip_inner = cylinder(490, 675, (side * 417, y, TIRE_RADIUS), axis)
            lip = lip_outer.cut(lip_inner).common(pocket)
            chassis.add(f"Dark wheel well liner {side} {y}", "Bumper", Part.makeCompound([liner, lip]))
            outer = cylinder(553, 122, (side * 888, y, TIRE_RADIUS), axis)
            inner = cylinder(493, 158, (side * 872, y, TIRE_RADIUS), axis)
            clip = Part.makeBox(2250, 1220, 700, V(-1125, y - 610, 435))
            trim = outer.cut(inner).common(clip).cut(body)
            chassis.add(f"Wheel arch flare {side} {y}", "Bumper", trim)
    front_trim = body.common(Part.makeBox(2240, 430, 737, V(-1120, 1960, 0)))
    rear_trim = body.common(Part.makeBox(2240, 420, 654, V(-1120, -2420, 0)))
    chassis.add("Body-contoured lower bumper trim", "Bumper", Part.makeCompound([front_trim, rear_trim]))
    painted_body = body.cut(front_trim).cut(rear_trim)
    chassis.add("Painted body with open cabin and wheel wells", "BodyPaint", painted_body)
    chassis.add("Front bumper", "Bumper", shell([
        (2140, 870, 388, 729), (2220, 877, 382, 725), (2302, 841, 368, 720),
        (2342, 775, 378, 710), (FRONT_BUMPER, 670, 412, 680),
    ]))
    chassis.add("Rear bumper", "Bumper", shell([
        (REAR_BUMPER, 735, 402, 587), (-2378, 819, 365, 638),
        (-2312, 901, 360, 649), (-2151, 915, 390, 648),
    ]))
    underbody = cushion(0, -40, GROUND_CLEARANCE, 1360, 3250, 102, 112)
    chassis.add("Underbody protection", "Bumper", underbody.cut(sweeps))

    @lru_cache(maxsize=None)
    def bonnet_height(x, y):
        cuts = body.section(Part.makeLine(V(x, y, 900), V(x, y, 1400))).Vertexes
        return max(vertex.Point.z for vertex in cuts)

    for side in (-1, 1):
        chassis.add(f"Rocker cladding {side}", "Bumper", cushion(side * 897, 0, 373, 157, 2080, 155, 47))
        def vent_point(y, z):
            cuts = body.section(Part.makeLine(V(0, y, z), V(side * 1100, y, z))).Vertexes
            x = max(side * vertex.Point.x for vertex in cuts)
            return (side * (x + 2.5), y, z)

        # Follow the body skin at every row and column of the panel.
        grid = []
        for row in range(13):
            v = row / 12
            left = (954 + 5 * v, 1007 + 237 * v)
            right = (1045 + 11 * v, 1040 + 197 * v)
            grid.append([vent_point(*(a + (b - a) * col / 4 for a, b in zip(left, right)))
                         for col in range(5)])
        panels = [face([bottom[col], bottom[col + 1], top[col + 1], top[col]], (side, 0, 0))
                  for bottom, top in zip(grid, grid[1:]) for col in range(4)]
        chassis.add(f"Behind-arch vent {side}", "Bumper", Part.makeCompound(panels), True)
        bonnet_rows = []
        for row in range(17):
            v = row / 16
            bonnet_row = []
            for col in range(5):
                u = col / 4
                x = (542 + 2 * v) * (1 - u) + (745 - 83 * v) * u
                y = (1240 + 540 * v) * (1 - u) + (1230 + 620 * v) * u
                bonnet_row.append((side * x, y, bonnet_height(x, y) + 4.0))
            bonnet_rows.append(bonnet_row)
        bonnet_panels = [face([bottom[col], bottom[col + 1], top[col + 1], top[col]], (0, 0, 1))
                         for bottom, top in zip(bonnet_rows, bonnet_rows[1:]) for col in range(4)]
        chassis.add(f"Bonnet vent {side}", "Bumper", Part.makeCompound(bonnet_panels), False)

    roof = shell([
        (-2238, 789, 1859, 1889), (-2180, 857, 1868, 1930), (-2000, 888, 1884, 1954),
        (-1250, 894, 1894, 1962), (-330, 894, 1894, ROOF_HEIGHT), (390, 890, 1891, 1964),
        (708, 868, 1879, 1950), (784, 808, 1873, 1925),
    ])
    chassis.add("Contrast roof", "RoofPaint", roof)
    for side in (-1, 1):
        chassis.add(f"Low roof rail {side}", "Bumper", cushion(side * 725, -610, 1943, 63, 2290, 24, 28))
    return body


def glazing(chassis):
    front = [(-922, 1167, 1307), (922, 1167, 1307), (815, 758, 1900), (-815, 758, 1900)]
    rear = [(901, -2275, 1276), (-901, -2275, 1276), (-849, -2176, 1892), (849, -2176, 1892)]
    for name, points in [("Windscreen", front), ("Tailgate glass", rear)]:
        chassis.add(name, "Glazing" if name == "Windscreen" else "PrivacyGlass", face(points), False)
        chassis.add(name + " seal", "Bumper", stroke([*points, points[0]], 16))

    for side in (-1, 1):
        def outer(points):
            return [(side * x, y, z) for x, y, z in points]

        for name, points in [
            ("Front door glass", [(920, 1167, 1299), (943, 56, 1299), (858, 31, 1901), (817, 755, 1901)]),
            ("Rear door glass", [(943, 13, 1299), (957, -1028, 1299), (878, -1035, 1901), (860, -18, 1901)]),
            ("Cargo quarterlight", [(957, -1073, 1299), (912, -2254, 1278), (851, -2161, 1893), (878, -1085, 1901)]),
        ]:
            pane = outer(points)
            glass = "Glazing" if name == "Front door glass" else "PrivacyGlass"
            chassis.add(f"{name} {side}", glass, face(pane, (side, 0, 0)), False)
        for title, corners in [
            ("A pillar", [(900, 1171, 1293), (924, 1084, 1293), (843, 715, 1906), (805, 765, 1906)]),
            ("B pillar", [(944, 84, 1290), (946, -32, 1290), (864, -58, 1910), (859, 54, 1910)]),
            ("C pillar", [(958, -990, 1290), (963, -1124, 1290), (882, -1130, 1910), (880, -989, 1910)]),
            ("D pillar", [(937, -2139, 1285), (904, -2287, 1271), (846, -2186, 1904), (865, -2034, 1904)]),
        ]:
            pillar = face(outer(corners), (side, 0, 0))
            chassis.add(f"{title} {side}", "RoofPaint", pillar.extrude(V(-side * 34, 0, 0)), False)
        belt = [(922, 1148, 1301), (941, 70, 1299), (954, -1100, 1299), (908, -2260, 1278)]
        chassis.add(f"Window sill {side}", "Bumper", stroke(outer(belt), 12))
        for y in (165, -780):
            chassis.add(f"Body-color door pull {side} {y}", "BodyPaint",
                        cushion(side * 974, y, 1183, 33, 131, 32, 12))
        seams = [
            [(943, 39, 1295), (970, 41, 1112), (974, 35, 819), (964, 17, 527)],
            [(953, -1054, 1294), (976, -1065, 1120), (981, -1130, 936), (995, -1148, 801)],
        ]
        for i, points in enumerate(seams):
            chassis.add(f"Door shut line {side} {i}", "Bumper", stroke(outer(points), 2.6))
        mount = stroke([(side * 922, 977, 1350), (side * 1007, 965, 1354),
                        (side * 1051, 962, 1380)], 21)
        chassis.add(f"Door mirror mount {side}", "Bumper", mount)
        name = "LeftDoorMirror" if side < 0 else "RightDoorMirror"
        yaw, pitch = (12.5, -6) if side < 0 else (-25, -4)
        door_mirror(chassis, name, (side * 1060, 927, 1410), yaw, pitch)


def door_mirror(chassis, name, at, yaw, pitch):
    width, height, corner = 154, 102, 17
    aim = App.Rotation(V(0, 0, 1), yaw).multiply(App.Rotation(V(1, 0, 0), pitch))
    housing = Assembly(name + "Housing", at, chassis, rotation=aim)

    def section(depth, margin, radius=corner):
        return [V(x, depth, z) for x, z in rounded_outline(width + 2 * margin, height + 2 * margin, radius)]

    # Use one contour for the glass and its opening. The shell tapers toward
    # the front, while the glass sits behind the rim on the driver's side.
    lip = wire(section(-2.5, 6, 23))
    shell = Part.makeLoft([lip, wire(section(11, 10, 27)), wire(section(44, 7, 24)),
                           wire(section(69, -6, 23)), wire(section(77, -20, 20))], True, True)
    recess = Part.Face(wire(section(-4, .6, corner + .6))).extrude(V(0, 9, 0))
    housing.add(name + " shell and bezel", "RoofPaint", shell.cut(recess))
    glass = Assembly(name, parent=housing, mirror_size=(width, height))
    glass.add(name + " reflective surface", "MirrorGlass",
              Part.Face(wire(section(0, 0))), False)


def mirror(chassis, name, at, size, yaw, pitch):
    width, height = size

    def outline(extra):
        x, z, corner = width / 2 + extra, height / 2 + extra, 7
        return [(-x + corner, 0, -z), (x - corner, 0, -z), (x, 0, -z + corner),
                (x, 0, z - corner), (x - corner, 0, z), (-x + corner, 0, z),
                (-x, 0, z - corner), (-x, 0, -z + corner)]

    aim = App.Rotation(V(0, 0, 1), yaw).multiply(App.Rotation(V(1, 0, 0), pitch))
    housing = Assembly(name + "Housing", at, chassis, rotation=aim)
    mount = face(outline(5), (0, -1, 0)).extrude(V(0, 21, 0))
    housing.add(name + " bezel", "Bumper", mount, False)
    glass = Assembly(name, (0, -.8, 0), housing, mirror_size=size)
    glass.add(name + " reflective surface", "MirrorGlass", face(outline(0), (0, -1, 0)), False)


def lamp_ring(outer, inner):
    panels = []
    for i, (a, b) in enumerate(zip(outer, outer[1:] + outer[:1])):
        j = (i + 1) % len(outer)
        panels.append(face([a, b, inner[j], inner[i]], (0, 1, 0)))
    return Part.makeCompound(panels)


def front_headlamp(chassis, side, fitted):
    # The premium LED unit has a large circular optic tucked under a brow,
    # and two stacked indicator cells outboard of it.
    x, z = side * 673, 1048
    outline = [(-146, 57), (-132, 77), (92, 82), (134, 73), (149, 54),
               (147, -51), (131, -73), (101, -80), (-105, -82), (-137, -67), (-148, -44)]

    def perimeter(scale, depth):
        points = [(x + side * dx * scale, z + dz * scale) for dx, dz in outline]
        return fitted(points, 1, depth)

    def optic(radius, depth, center_x=None, center_z=None):
        cx, cz = (x - side * 27 if center_x is None else center_x,
                  z + 6 if center_z is None else center_z)
        points = [(cx + radius * math.cos(math.radians(a)), cz + radius * math.sin(math.radians(a)))
                  for a in range(0, 360, 15)]
        return fitted(points, 1, depth)

    def add(name, surface, shape):
        chassis.add(f"{name} {side}", surface, shape, False)

    add("Recessed headlamp shell", "LampBacking", face(perimeter(1, 10), (0, 1, 0)))
    add("Beveled headlamp surround", "HeadlampBezel", lamp_ring(perimeter(1, 12), perimeter(.94, 37)))
    add("Inset headlamp rim", "WheelPaint", lamp_ring(perimeter(.94, 37), perimeter(.87, 19)))
    add("Circular reflector bowl", "HeadlampBezel", lamp_ring(optic(76, 31), optic(62, 20)))
    add("Satin edge of reflector", "HeadlampReflector", lamp_ring(optic(65, 29), optic(55, 23)))
    add("Inner reflector", "HeadlampReflector", lamp_ring(optic(52, 31), optic(34, 25)))
    cx, cz = x - side * 27, z + 6
    add("Projector light source", "Headlights", face(optic(34, 28), (0, 1, 0)))
    add("Convex projector lens rim", "HeadlampOptics", lamp_ring(optic(36, 33), optic(24, 43)))
    add("Convex projector lens centre", "HeadlampOptics", face(optic(24, 43), (0, 1, 0)))
    angles = range(147, 394, 8)
    arc = [(cx + 69 * math.cos(math.radians(a)), cz + 66 * math.sin(math.radians(a))) for a in angles]
    add("Signature daytime running light", "DaytimeRunningLights", stroke(fitted(arc, 1, 38), 5.8))
    brow = [(cx - 64, z + 53), (cx - 27, z + 54), (cx + 27, z + 54), (cx + 64, z + 53)]
    add("Headlamp upper brow", "WheelPaint", stroke(fitted(brow, 1, 37), 4.8))

    indicator = "LeftIndicators" if side < 0 else "RightIndicators"
    for i, height in enumerate((-19, 20)):
        px, pz = x + side * 95, z + height
        add(f"Indicator reflector lip {i}", "HeadlampReflector",
            lamp_ring(optic(22, 31, px, pz), optic(17, 23, px, pz)))
        add(f"Indicator lens {i}", indicator, face(optic(17, 26, px, pz), (0, 1, 0)))
    add("Clear polycarbonate outer cover", "HeadlampCover", face(perimeter(.93, 52), (0, 1, 0)))

    source = fitted([(cx, cz)], 1, 64)[0]
    Assembly("LeftHeadlampOrigin" if side < 0 else "RightHeadlampOrigin", source, chassis)


def lamps(chassis, body):
    @lru_cache(maxsize=None)
    def skin(x, z, direction):
        axis = Part.makeLine(V(x, -3000, z), V(x, 3000, z))
        vertices = body.section(axis).Vertexes
        if not vertices:
            raise RuntimeError(f"Exterior detail extends beyond the body at x={x}, z={z}")
        return direction * max(direction * vertex.Point.y for vertex in vertices)

    def fitted(points, direction, offset):
        return [(x, skin(abs(x), z, direction) + direction * offset, z) for x, z in points]

    def lens(name, surface, x, z, width, height, direction, offset):
        # Fit across the curved skin so each panel follows the corner radius.
        panels = []
        for i in range(8):
            a, b = x - width / 2 + i * width / 8, x - width / 2 + (i + 1) * width / 8
            points = [(a, z - height / 2), (b, z - height / 2), (b, z + height / 2), (a, z + height / 2)]
            panels.append(face(fitted(points, direction, offset), (0, direction, 0)))
        chassis.add(name, surface, Part.makeCompound(panels), False)

    lens("Slim upper grille", "Bumper", 0, 1069, 978, 66, 1, 9)
    lens("Grille accent", "BrightTrim", 0, 1080, 842, 12, 1, 15)
    lens("Lower air intake", "Bumper", 0, 830, 1134, 129, 1, 10)
    for k, z in enumerate((781, 806, 831, 856, 881)):
        lens(f"Intake horizontal blade {k}", "LampBacking", 0, z, 1096, 4, 1, 14)
    for k, x in enumerate(range(-525, 526, 35)):
        lens(f"Intake vertical blade {k}", "LampBacking", x, 830, 4, 108, 1, 14)

    for side in (-1, 1):
        indicator = "LeftIndicators" if side < 0 else "RightIndicators"
        front_headlamp(chassis, side, fitted)
        x = side * 712
        lens(f"Vertical tail lamp trim {side}", "RoofPaint", x, 904, 157, 490, -1, 8)
        lens(f"Running tail light {side}", "TailLights", x, 1099, 76, 72, -1, 19)
        lens(f"Rear stop lamp {side}", "BrakeLights", x, 1004, 72, 68, -1, 18)
        lens(f"Rear amber marker {side}", indicator, x, 897, 48, 48, -1, 18)
        lens(f"Reverse lamp {side}", "ReverseLights", x, 816, 48, 32, -1, 18)
    chassis.add("High mounted stop bar", "BrakeLights", face([
        (-170, -2196, 1844), (170, -2196, 1844), (170, -2195, 1863), (-170, -2195, 1863),
    ], (0, -1, 0)), False)


def interior(chassis, sweeps):
    def add(name, surface, shape, smooth=True):
        chassis.add(name, surface, shape, smooth)

    carpet = cushion(0, -578, 832, 1660, 2790, 51, 48)
    add("Carpet and floor", "CabinTrim", carpet.cut(sweeps))
    add("Upper dash and demister", "CabinTrim", cushion(0, 814, 1174, 1690, 414, 183, 94))
    add("Dash leather brow", "CabinTrim", cushion(0, 753, 1342, 1634, 275, 46, 74))
    add("Drive console", "CabinTrim", cushion(0, 100, 947, 304, 972, 233, 78))
    console = cushion(0, -78, 1165, 245, 595, 21, 61)
    for y in (-150, 2):
        console = console.cut(cylinder(41, 45, (0, y, 1150)))
    add("Console cupholders", "BrightTrim", console)
    add("Gear selector", "CabinTrim", cushion(0, 225, 1178, 80, 107, 65, 30))
    add("Infotainment bezel", "CabinTrim", cushion(0, 643, 1258, 322, 88, 148, 24))
    add("Infotainment screen", "CabinDisplay", face([(-147, 595, 1274), (147, 595, 1274),
        (147, 600, 1392), (-147, 600, 1392)], (0, -1, 0)), False)
    for index, (x, z, width, height) in enumerate([
        (-99, 1358, 199, 7), (-99, 1338, 69, 7), (-18, 1338, 112, 7), (-99, 1297, 198, 3),
        (-86, 1308, 28, 13), (-17, 1308, 34, 13), (53, 1308, 28, 13),
    ]):
        add(f"Console graphic {index}", "CabinInstruments", face([
            (x, 594, z), (x + width, 594, z), (x + width, 594, z + height), (x, 594, z + height),
        ], (0, -1, 0)), False)
    add("Exposed dashboard crossbeam", "BrightTrim", cushion(0, 625, 1246, 1550, 67, 46, 26))
    add("Passenger storage shelf", "CabinTrim", cushion(549, 602, 1264, 483, 136, 36, 18))
    for x in (-83, 0, 83):
        add(f"Climate knob {x}", "WheelPaint", cylinder(23, 17, (x, 582, 1223), (0, -1, 0)))
    for x in (-643, -106, 106, 643):
        add(f"Vent {x}", "Bumper", cushion(x, 727, 1394, 147, 95, 12, 18))

    for side in (-1, 1):
        x = side * 426
        add(f"Front seat cushion {side}", "SeatLeather", cushion(x, 94, 945, 523, 524, 128, 99))
        add(f"Front seat insert {side}", "SeatInsert", cushion(x, 101, 1066, 405, 400, 16, 75))
        back = cushion(x, -208, 1019, 510, 175, 467, 62)
        back.rotate(V(x, -208, 1035), V(1, 0, 0), 11)
        add(f"Front seat back {side}", "SeatLeather", back)
        add(f"Front head restraint {side}", "SeatLeather", cushion(x, -294, 1418, 253, 109, 142, 42))
        for offset in (-63, 63):
            add(f"Front head restraint post {side} {offset}", "BrightTrim", cylinder(7, 94, (x + offset, -281, 1379)))
        add(f"Door trim and pocket {side}", "CabinTrim", cushion(side * 779, 24, 895, 129, 1616, 278, 40))
        add(f"Inside door pull {side}", "SeatInsert", cushion(side * 749, 230, 1167, 95, 406, 42, 33))
        add(f"Front seat belt {side}", "Bumper", stroke([(side * 718, -73, 1435), (side * 733, -126, 1057),
            (side * 621, -247, 939)], 15))

    add("Rear seat cushion", "SeatLeather", cushion(0, -914, 968, 1454, 473, 126, 94))
    for x in (-468, 0, 468):
        rear = cushion(x, -1187, 1039, 469, 163, 397, 58)
        rear.rotate(V(x, -1187, 1039), V(1, 0, 0), 9)
        add(f"Rear seat back {x}", "SeatInsert", rear)
        add(f"Rear head restraint {x}", "SeatLeather", cushion(x, -1268, 1403, 231, 115, 134, 43))

    cargo_floor = cushion(0, -1738, 878, 1535, 922, 48, 70)
    add("Cargo floor", "Bumper", cargo_floor.cut(sweeps))
    ribs = [stroke([(x, -1320, 924), (x, -2090, 924)], 4) for x in range(-600, 601, 90)]
    add("Cargo floor ribs", "CabinTrim", Part.makeCompound(ribs))
    for side in (-1, 1):
        add(f"Cargo interior quarter trim {side}", "CabinTrim",
            cushion(side * 802, -1705, 922, 149, 843, 268, 43))
        add(f"Upper cabin grab handle {side}", "SeatInsert",
            stroke([(side * 784, -846, 1833), (side * 784, -973, 1819), (side * 784, -1098, 1833)], 9))

    steering = Assembly("SteeringWheel", (-422, 506, 1277), chassis)
    steering.add("Steering wheel rim", "Bumper", Part.makeTorus(157, 17, V(), V(0, 1, .28)))
    steering.add("Driver airbag module", "CabinTrim", cylinder(64, 45, (0, -20, 0), (0, 1, 0)))
    spokes = [stroke([(0, 0, 0), (math.cos(angle) * 145, -math.sin(angle) * 33, math.sin(angle) * 140)], 12)
              for angle in (0, math.pi, 1.5 * math.pi)]
    steering.add("Three wheel spokes", "BrightTrim", Part.makeCompound(spokes))
    add("Warm cabin headliner", "SeatInsert", cushion(0, -708, 1860, 1570, 2690, 22, 92))
    add("Cabin dome lamp", "CabinDome", cushion(0, 160, 1849, 125, 105, 19, 25))
    Assembly("CabinLampOrigin", (0, 160, 1840), chassis)
    add("Interior mirror mount", "Bumper", stroke([(0, 633, 1779), (0, 704, 1869)], 8))
    mirror(chassis, "InteriorRearViewMirror", (0, 623, 1779), (241, 64), -17.5, 5.5)


def dial_number(value, x, z):
    segments = (
        ((0, 6), (3, 6)), ((3, 6), (3, 3)), ((3, 3), (3, 0)), ((3, 0), (0, 0)),
        ((0, 0), (0, 3)), ((0, 3), (0, 6)), ((0, 3), (3, 3)),
    )
    digits = ("012345", "12", "01643", "01623", "5612", "05623", "056432", "012", "0123456", "012356")
    text = str(value)
    left = x - (len(text) * 4.5 - 1.5) / 2
    return [stroke([(left + i * 4.5 + dx, GAUGE_Y - 1.2, z - 3 + dz) for dx, dz in segments[int(segment)]], .32)
            for i, digit in enumerate(text) for segment in digits[int(digit)]]


def dial_angle(value, maximum):
    return math.radians(GAUGE_SWEEP * (2 * value / maximum - 1))


def instrument_dial(chassis, gauge):
    name, x, maximum, step, labels = gauge
    center = (x, GAUGE_Y, GAUGE_Z)
    axis = (0, 1, 0)
    chassis.add(name + " face", "DialFace", cylinder(54, 3, center, axis))
    bezel = cylinder(57, 2.5, (x, GAUGE_Y - 2.5, GAUGE_Z), axis).cut(
        cylinder(54, 4, (x, GAUGE_Y - 3, GAUGE_Z), axis))
    chassis.add(name + " ring", "DialBezel", bezel)

    marks, redline, numbers = [], [], []
    for value in range(0, maximum + 1, step):
        angle = dial_angle(value, maximum)
        red = name == "Tachometer" and value >= 6500
        major = value in labels or value == 0
        target = redline if red else marks
        target.append(stroke([
            (x + r * math.sin(angle), GAUGE_Y - 1, GAUGE_Z + r * math.cos(angle))
            for r in (47 if major else 50, 53)], .7 if major else .38))
        if value in labels:
            label = value if maximum == 150 else value // 1000
            numbers.extend(dial_number(label, x + 38 * math.sin(angle), GAUGE_Z + 38 * math.cos(angle)))
    chassis.add(name + " ticks", "DialMark", Part.makeCompound(marks))
    chassis.add(name + " scale", "DialMark", Part.makeCompound(numbers))
    if redline:
        chassis.add(name + " redline", "DialRedline", Part.makeCompound(redline))

    needle = Assembly(name + "Needle", (x, GAUGE_Y - 4, GAUGE_Z))
    needle.add(name + " pointer", "DialMark", face([(-2, 0, -8), (2, 0, -8), (0, 0, 47)], (0, -1, 0)), False)
    needle.add(name + " hub", "DialFace", cylinder(4.5, 2, (0, -2, 0), axis))
    return needle


def instruments(chassis):
    housing = cushion(-422, GAUGE_Z, -GAUGE_Y - 33, 365, 134, 32, 22)
    housing.rotate(V(), V(1, 0, 0), 90)
    chassis.add("Instrument binnacle", "Bumper", housing)
    chassis.add("Instrument information panel", "InstrumentCenter", face([
        (-497, GAUGE_Y - .4, 1408), (-347, GAUGE_Y - .4, 1408),
        (-347, GAUGE_Y - .4, 1493), (-497, GAUGE_Y - .4, 1493),
    ], (0, -1, 0)), False)
    return [instrument_dial(chassis, gauge) for gauge in GAUGES]


def write_instrument_geometry(output):
    positions = "{" + ",".join(
        f"{{{x / 1000:.3f},{(GAUGE_Y - 4) / 1000:.3f},{GAUGE_Z / 1000:.3f}}}"
        for _, x, _, _, _ in GAUGES) + "}"
    output.write_text(f"""// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Defender110;
package InstrumentGeometry "Gauge centers and ranges from the FreeCAD export"
  constant Real centers[2,3]={positions} "Right, forward, up in metres";
  constant Real ranges[2]={{{GAUGES[0][2]}*.44704,{GAUGES[1][2]}}} "m/s and rpm";
  constant Real sweep={GAUGE_SWEEP}*Modelica.Constants.pi/180 "Half sweep in radians";
end InstrumentGeometry;
""", encoding="utf-8")


def road_wheel(side, spare=False):
    half_width = 127.5
    profile = [(-half_width, 264), (-half_width, 339), (-113, 384), (-93, 399),
               (-74, 407), (-48, 407), (-44, 403), (-37, 403), (-33, 407), (-6, 407),
               (-3, 403), (3, 403), (6, 407), (33, 407), (37, 403), (44, 403), (48, 407),
               (74, 407), (93, 399), (113, 384), (half_width, 339), (half_width, 264)]
    tire = Part.Face(wire([V(x, r, 0) for x, r in profile])).revolve(V(), V(1, 0, 0))
    axis = (side, 0, 0)
    rim = cylinder(271, 61, (side * 63, 0, 0), axis).cut(cylinder(240, 70, (side * 60, 0, 0), axis))
    rotor = cylinder(243 if spare else 208, 11, (side * 72, 0, 0), axis)
    hub = cylinder(73, 21, (side * 109, 0, 0), axis)
    spokes = []
    for index in range(6):
        angle = index * math.tau / 6
        radial, tangent = math.cos(angle), math.sin(angle)
        outline = [V(side * 108, r * radial - t * tangent, r * tangent + t * radial)
                   for r, t in [(55, -37), (221, -44), (243, -26), (243, 22), (220, 44), (55, 37)]]
        spokes.append(Part.Face(wire(outline)).extrude(V(side * 16, 0, 0)))
    lugs = [cylinder(8, 4, (side * 130, 43 * math.cos(a), 43 * math.sin(a)), axis)
            for a in (index * math.tau / 5 for index in range(5))]
    return [
        ("Tire carcass and tread grooves", "Tire", tire),
        ("Dark alloy rim and six spokes", "WheelPaint", Part.makeCompound([rim, hub, *spokes])),
        ("Spare wheel carrier" if spare else "Brake rotor", "Bumper" if spare else "BrakeSteel", rotor),
        ("Wheel fasteners", "BrightTrim", Part.makeCompound(lugs)),
    ]


def build_vehicle():
    chassis = Assembly("Chassis")
    sweeps = wheel_sweeps()
    body = exterior(chassis, sweeps)
    glazing(chassis)
    lamps(chassis, body)
    interior(chassis, sweeps)
    spare = Assembly("RearSpareWheel", (65, SPARE_BACK + 134, 1145), chassis)
    for name, surface, shape in road_wheel(1, spare=True):
        shape.rotate(V(), V(0, 0, 1), -90)
        spare.add(name, surface, shape)
    wheels = []
    for axle, y in [('Front', WHEELBASE / 2), ('Rear', -WHEELBASE / 2)]:
        for name, side in [('Left', -1), ('Right', 1)]:
            wheel = Assembly(axle + name, (side * HALF_TRACK, y, TIRE_RADIUS))
            for part, surface, shape in road_wheel(side):
                wheel.add(part, surface, shape)
            wheels.append(wheel)
    return [chassis, *wheels, *instruments(chassis)]


def gl_position(point):
    return (point[0] / 1000, point[2] / 1000, -point[1] / 1000)


def gl_normal(vector):
    return (vector.x, vector.z, -vector.y)


def paint_normals(vertices, faces):
    # Group only locally smooth faces. Sharp cut surfaces inside the wheel
    # openings would otherwise pull the normals on the flat outer panel.
    corners = [[] for _ in vertices]
    for indices, area_normal in faces:
        normal = area_normal / area_normal.Length
        for a, b, c in (indices, indices[1:] + indices[:1], indices[2:] + indices[:2]):
            angle = (vertices[b] - vertices[a]).getAngle(vertices[c] - vertices[a])
            corners[a].append((normal, angle))
    return corners


def triangles(shape, smooth, assembly, painted):
    settings = {"Chassis": (4.5, .39), "SteeringWheel": (1.6, .29)}
    linear, angular = settings.get(assembly, (4.7, .46))
    mesh = MeshPart.meshFromShape(Shape=shape, LinearDeflection=linear, AngularDeflection=angular, Relative=False)
    vertices, facets = mesh.Topology
    normals = [V() for _ in vertices]
    faces = []
    for i, j, k in facets:
        normal = (vertices[j] - vertices[i]).cross(vertices[k] - vertices[i])
        if normal.Length < 1e-9:
            continue
        faces.append(((i, j, k), normal))
        if smooth and not painted:
            for index in (i, j, k):
                normals[index] += normal
    corners = paint_normals(vertices, faces) if smooth and painted else None
    for indices, area_normal in faces:
        face_normal = area_normal / area_normal.Length
        for index in indices:
            averaged = normals[index]
            if corners is not None:
                averaged = sum((normal * angle for normal, angle in corners[index]
                                if normal.dot(face_normal) >= .92), V())
            normal = face_normal
            if smooth and averaged.Length > 1e-9:
                averaged = averaged / averaged.Length
                if averaged.dot(face_normal) >= .72:
                    normal = averaged
            yield (*gl_position(vertices[index]), *gl_normal(normal))


def export_gltf(roots, destination):
    geometry = bytearray()
    gltf = {"asset": {"version": "2.0", "generator": "FreeCAD / OpenCASCADE"}, "scene": 0,
            "extensionsUsed": ["KHR_materials_clearcoat", "KHR_materials_emissive_strength"],
            "scenes": [{"nodes": []}], "nodes": [], "meshes": [], "materials": MATERIALS,
            "buffers": [{}], "bufferViews": [], "accessors": []}

    def append(key, value):
        index = len(gltf[key])
        gltf[key].append(value)
        return index

    def accessor(values, component_type, data_type, count, target, **limits):
        offset = len(geometry)
        geometry.extend(values.tobytes())
        size = len(geometry) - offset
        geometry.extend(b"\0" * (-size % 4))
        view = append("bufferViews", {"buffer": 0, "byteOffset": offset, "byteLength": size, "target": target})
        return append("accessors", {"bufferView": view, "componentType": component_type,
                                    "type": data_type, "count": count, **limits})

    def node(assembly):
        root = {"name": assembly.name, "translation": gl_position(assembly.at)}
        if assembly.rotation is not None:
            x, y, z, w = assembly.rotation.Q
            root["rotation"] = [x, z, -y, w]
        if assembly.mirror_size is not None:
            root["extras"] = {"planarMirror": [dimension / 1000 for dimension in assembly.mirror_size]}
        index = append("nodes", root)
        primitives = []
        for material_index in sorted({index for index, _, _ in assembly.parts}):
            unique = {}
            positions, normals, indices = array('f'), array('f'), array('I')
            limits = [[math.inf] * 3, [-math.inf] * 3]
            for surface, shape, smooth in assembly.parts:
                if surface != material_index:
                    continue
                for vertex in triangles(shape, smooth, assembly.name, surface == MATERIAL_INDEX["BodyPaint"]):
                    if vertex not in unique:
                        unique[vertex] = len(unique)
                        positions.extend(vertex[:3])
                        normals.extend(vertex[3:])
                        for axis in range(3):
                            limits[0][axis] = min(limits[0][axis], vertex[axis])
                            limits[1][axis] = max(limits[1][axis], vertex[axis])
                    indices.append(unique[vertex])
            if not unique:
                continue
            position = accessor(positions, 5126, "VEC3", len(unique), 34962, min=limits[0], max=limits[1])
            normal = accessor(normals, 5126, "VEC3", len(unique), 34962)
            elements = accessor(indices, 5125, "SCALAR", len(indices), 34963)
            primitives.append({"attributes": {"POSITION": position, "NORMAL": normal},
                               "indices": elements, "material": material_index})
        if primitives:
            root["mesh"] = append("meshes", {"name": assembly.name + " shell", "primitives": primitives})
        if assembly.children:
            root["children"] = [node(child) for child in assembly.children]
        return index

    gltf["scenes"][0]["nodes"] = [node(root) for root in roots]
    gltf["buffers"][0]["byteLength"] = len(geometry)
    manifest = json.dumps(gltf, separators=(",", ":")).encode()
    manifest += b" " * (-len(manifest) % 4)
    with destination.open("wb") as out:
        out.write(struct.pack("<4sII", b"glTF", 2, 28 + len(manifest) + len(geometry)))
        out.write(struct.pack("<I4s", len(manifest), b"JSON"))
        out.write(manifest)
        out.write(struct.pack("<I4s", len(geometry), b"BIN\0"))
        out.write(geometry)


def main():
    output = Path(os.environ["SUV_OUTPUT_DIR"])
    output.mkdir(parents=True, exist_ok=True)
    roots = build_vehicle()
    DOC.recompute()
    DOC.saveAs(str(output / "park-suv.FCStd"))
    export_gltf(roots, output / "park-suv.glb")
    write_instrument_geometry(output / "InstrumentGeometry.mo")
    print(f"Generated FreeCAD source and GLB in {output}", flush=True)


main()
