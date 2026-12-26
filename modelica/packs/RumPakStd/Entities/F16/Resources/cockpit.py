"""Original cockpit geometry with mechanically linked flight instruments."""
from collections import defaultdict
from math import cos, pi, sin

import bpy

from airframe_mesh import MATERIALS, gltf_axes, material, mesh, panel, rod


def graphite():
    finish = material("Non-glare graphite cockpit paint", (0.04, 0.04, 0.04), roughness=0.82)
    finish["textured"] = True
    nodes = finish.node_tree.nodes
    color = nodes.new("ShaderNodeTexImage")
    color.image = bpy.data.images.load(str(MATERIALS / "cockpit-graphite.jpg"), check_existing=True)
    finish.node_tree.links.new(color.outputs["Color"], nodes.get("Principled BSDF").inputs["Base Color"])
    return finish


def box(name, center, dimensions, finish, parent, *, radius=0.012):
    x, y, z = center
    a, b, c = [v / 2 for v in dimensions]
    corner = min(radius, 0.85 * b, 0.85 * c)
    bevel = min(corner * 0.45, a * 0.35)
    points = []
    for layer, inset in ((-a, bevel), (-a + bevel, 0), (a - bevel, 0), (a, bevel)):
        for m, n, quadrant in ((1, 1, 0), (-1, 1, 1), (-1, -1, 2), (1, -1, 3)):
            for i in range(4):
                angle = (quadrant + i / 3) * pi / 2
                points.append((x + layer, y + m * (b - corner) + cos(angle) * (corner - inset),
                               z + n * (c - corner) + sin(angle) * (corner - inset)))
    ring = len(points) // 4
    faces = [tuple(reversed(range(ring))), tuple(range(3 * ring, 4 * ring))]
    for row in range(3):
        for i in range(ring):
            first, next_point = row * ring + i, row * ring + (i + 1) % ring
            faces.append((first, next_point, next_point + ring, first + ring))
    return mesh(name, points, faces, finish, parent)


def dial_point(origin, radius, angle, offset=0):
    x, y, z = origin
    return (x - offset, y - radius * sin(angle), z + radius * cos(angle))


def label(caption, location, size, finish, parent):
    root, origin = parent
    font = bpy.data.curves.new(caption, "FONT")
    font.body = caption
    font.size = size
    font.align_x = "CENTER"
    font.align_y = "CENTER"
    font.materials.append(finish)
    obj = bpy.data.objects.new(caption, font)
    bpy.context.collection.objects.link(obj)
    obj.parent = root
    obj.location = gltf_axes(location) - origin
    obj.rotation_euler.x = pi / 2
    bpy.ops.object.select_all(action="DESELECT")
    obj.select_set(True)
    bpy.context.view_layer.objects.active = obj
    bpy.ops.object.convert(target="MESH")


def seat(hull, frame, cushion, trim, belts):
    box("Seat pan", (1.96, 0, 0.418), (0.56, 0.48, 0.075), frame, hull, radius=0.025)
    box("Seat cushion", (1.99, 0, 0.462), (0.47, 0.38, 0.074), cushion, hull, radius=0.034)
    back = [(1.86, -0.218, 0.44), (1.56, -0.155, 0.96),
            (1.56, 0.155, 0.96), (1.86, 0.218, 0.44)]
    panel("Reclined seat shell", back, 0.055, frame, hull, (1, 0, 0))
    panel("Reclined seat pad", [(x + 0.044, y * 0.86, z) for x, y, z in back],
          0.048, cushion, hull, (1, 0, 0))
    box("Seat headrest", (1.52, 0, 1.021), (0.112, 0.232, 0.160), cushion, hull, radius=0.047)
    box("Seat headrest backing", (1.454, 0, 0.998), (0.048, 0.227, 0.152), frame, hull, radius=0.031)
    for side in (-1, 1):
        rod("Seat guide rail", (1.855, side * 0.211, 0.418), (1.53, side * 0.128, 0.999), 0.016, trim, hull, 10)
        panel("Seat harness", [(1.63, side * 0.109, 0.960), (1.63, side * 0.062, 0.960),
              (1.89, side * 0.014, 0.511), (1.89, side * 0.061, 0.511)], 0.005, belts, hull, (1, 0, 0))
        panel("Lap belt",[(x,side*y,z) for x,y,z in [(1.88,.16,.527),(1.94,.16,.528),
            (2.09,.054,.509),(2.04,.036,.509)]],.006,belts,hull)
        box("Lap buckle",(2.06,side*.05,.519),(.067,.036,.015),trim,hull,radius=.005)
        box("Seat side bolster", (1.97, side * 0.184, 0.478), (0.38, 0.075, 0.091), cushion, hull, radius=0.030)


def cockpit_console(hull, side, frame, trim, key, accent):
    panel_top = [(1.55, 0.354, 0.633), (1.54, 0.492, 0.682),
                 (2.43, 0.523, 0.688), (2.88, 0.483, 0.710),
                 (2.89, 0.365, 0.690), (2.42, 0.349, 0.654)]
    panel("Tapered side console", [(x, side*y, z) for x, y, z in panel_top], 0.072, frame, hull)
    for first, last in [(0, 5), (5, 4), (4, 3), (1, 2), (2, 3)]:
        ends = [(panel_top[i][0], side*panel_top[i][1], panel_top[i][2] + 0.027) for i in (first, last)]
        rod("Console edge trim", *ends, 0.010, trim, hull, 8)
    control_x, control_y = (2.26, side * 0.447) if side > 0 else (2.54, side * 0.419)
    rod("Throttle stem" if side > 0 else "Sidestick stem", (control_x, control_y, 0.686),
        (control_x, control_y, 0.767), 0.028, frame, hull, 12)
    box("Throttle grip" if side > 0 else "Sidestick grip", (control_x + 0.026, control_y, 0.792),
        (0.091, 0.093 if side > 0 else 0.053, 0.072), key, hull, radius=0.021)
    if side < 0:
        rod("Grip switch cap", (control_x + 0.025, control_y, 0.814),
            (control_x + 0.025, control_y, 0.832), 0.014, accent, hull, 10)
    # A printed legend under each control doubles as the touch surface.
    x = 2.62 if side > 0 else 2.15
    y = side * .427
    box("Switch mounting plate", (x,y,.729), (.39,.163,.033), frame,hull,radius=.006)
    points = [(x+side*u*.19,y+side*v*.078,.746) for u,v in [(-1,-1),(1,-1),(1,1),(-1,1)]]
    display_surface("ConsoleLeft" if side>0 else "ConsoleRight",points,
                    [(0,0),(1,0),(1,1),(0,1)],key,hull)
    for i in range(4):
        px = x+(i-1.5)*.095
        rod("Selector socket", (px,y,.746),(px,y,.752),.023,trim,hull,20)
        rod("Selector cap", (px,y,.752),(px,y,.777),.016,key,hull,16)
        for offset in (-.066,.066):
            rod("Panel screw", (px,y+offset,.746),(px,y+offset,.748),.004,trim,hull,8)
    for k in range(4):
        z = .708+.013*k
        rod("Control gaiter",(control_x,control_y,z),(control_x,control_y,z+.009),
            .041-.003*k,trim,hull,16)


def glareshield(hull, housing, lip):
    # The shaped brow passes behind the combiner base and clears its sightline.
    width = [-0.535, -0.502, -0.442, -0.325, -0.215, -0.10, 0.10, 0.215, 0.325, 0.442, 0.502, 0.535]
    near = [(3.033 + 0.087 * (abs(y) / 0.535) ** 2, y, 1.039 - 0.171 * (abs(y) / 0.535) ** 2.9)
            for y in width]
    far = [(x + 0.352, y * 0.91, z - 0.072) for x, y, z in near]
    points = [*near, *far, *[(x + 0.008, y * 0.988, z - 0.036) for x, y, z in near]]
    count = len(near)
    faces = [(i, i + 1, i + count + 1, i + count) for i in range(count-1)]
    mesh("Sculpted glare shield", points[:2 * count], faces, housing, hull, smooth=True)
    mesh("Padded glare shield brow", near + points[2 * count:], faces, lip, hull, smooth=True)
    for start, end in zip(near, near[1:]):
        rod("Glare shield rolled edge", start, end, 0.010, lip, hull, 10)


def deck(hull, dark, wall, cushion, bezel, trim, key, accent, belts):
    box("Floor", (2.36, 0, 0.26), (2.31, 1.00, 0.094), dark, hull)
    box("Rear cockpit wall", (1.19, 0, 0.533), (0.15, 0.79, 0.415), wall, hull, radius=0.049)
    seat(hull, wall, cushion, trim, belts)
    for side in (-1, 1):
        cockpit_console(hull, side, wall, bezel, key, accent)
        panel("Side canopy sill reinforcement", [(1.52, side*0.48, 0.67), (1.65, side*0.60, 0.70),
              (2.96, side*0.595, 0.69), (3.06, side*0.48, 0.714)], 0.036, bezel, hull)
    panel("Main flight panel", [(3.18,-0.52,0.42), (3.18,-0.53,0.81), (3.18,-0.46,0.978),
          (3.18,-0.28,1.035), (3.18,0.28,1.035), (3.18,0.46,0.978), (3.18,0.53,0.81),
          (3.18,0.52,0.42)], 0.09, dark, hull, (1,0,0))
    glareshield(hull, wall, bezel)
    for y in (-0.345, 0.345):
        box("Panel lower return", (3.13, y, 0.44), (0.08, 0.36, 0.034), bezel, hull)


def hud_combiner(hull, frame, glass):
    def point(y, z):
        return (2.98 - (z - 1.035) * 0.26, y, z)

    crown = [point(y, 1.372 - 0.045 * (y / 0.235) ** 2) for y in
             [-0.235, -0.176, -0.1175, -0.05875, 0, 0.05875, 0.1175, 0.176, 0.235]]
    corners = [point(-0.202, 1.035), *crown, point(0.202, 1.035)]
    panel("HUD combiner glass", corners, 0.007, glass, hull, (1,0,0))
    display = [(x - 0.006, y, z) for x, y, z in corners]
    display_surface("HUDDisplay", display, [(0.5 - y / 0.47, (z - 1.035) / 0.35) for _, y, z in display], glass, hull)
    rod("HUD combiner base", corners[-1], corners[0], 0.011, frame, hull, 12)
    for side in (-1, 1):
        panel("Tapered HUD combiner support", [point(side * y, z) for y, z in
              [(0.201, 1.028), (0.223, 1.029), (0.245, 1.308), (0.227, 1.323)]],
              0.025, frame, hull, (1, 0, 0))
        box("HUD frame mount", (2.995, side * 0.212, 1.037), (0.052, 0.055, 0.029),
            frame, hull, radius=0.011)


def display_surface(name, points, coordinates, glass, hull):
    screen = mesh(name, points, [tuple(range(len(points)))], glass, hull)
    uv = screen.data.uv_layers.new(name="Display")
    for loop in screen.data.loops:
        uv.data[loop.index].uv = coordinates[loop.vertex_index]


def multifunction_display(hull, name, y, housing, glass, key, trim):
    box(name + " casting", (3.105, y, 0.79), (0.092, 0.284, 0.295), housing, hull, radius=0.019)
    box(name + " inset screen surround", (3.060, y, 0.79), (0.010, 0.229, 0.235), trim, hull, radius=0.010)
    vertices = [(3.051, y + side * 0.106, 0.79 + height * 0.108) for side, height in
                [(1, -1), (1, 1), (-1, 1), (-1, -1)]]
    display_surface(name, vertices, [(0, 0), (0, 1), (1, 1), (1, 0)], glass, hull)
    for direction in (-1, 1):
        for index in range(-2, 3):
            box("Display option key", (3.044, y + direction * 0.126, 0.79 + index * 0.038),
                (0.015, 0.017, 0.019), key, hull, radius=0.0036)
            button = name + "Page" if index == 0 and direction == -1 else "Display option key"
            box(button, (3.044, y + index * 0.039, 0.79 + direction * 0.126),
                (0.015, 0.022, 0.018), key, hull, radius=0.0036)
        for height in (-0.132, 0.132):
            pos = (y + direction * 0.124, 0.79 + height)
            rod("Display mounting screw", (3.050, *pos), (3.044, *pos), 0.006, trim, hull, 8)


def integrated_panel(hull, housing, key, marks, trim, glass):
    box("Integrated control panel flange", (3.095, 0, 0.927), (0.086, 0.342, 0.191), trim, hull, radius=0.023)
    box("Integrated control panel face", (3.050, 0, 0.928), (0.032, 0.319, 0.179), housing, hull, radius=0.016)
    for column, caption in enumerate(("COM", "NAV", "ILS", "ENT", "CLR")):
        y, z = 0.110 - column * 0.055, 0.990
        rod("Control panel selector collar", (3.037, y, z), (3.025, y, z), 0.022, trim, hull, 20)
        rod("Control panel selector", (3.026, y, z), (3.015, y, z), 0.0175, key, hull, 16)
        label(caption, (3.013, y, z), 0.009, marks, hull)
    for row, captions in enumerate([("1", "2", "3", "4"), ("5", "6", "7", "8"), ("RCL", "9", "0", "SEQ")]):
        for column, caption in enumerate(captions):
            y, z = 0.085 - column * 0.057, 0.951 - row * 0.036
            box("Recessed keypad key", (3.027, y, z), (0.027, 0.046, 0.027), key, hull, radius=0.005)
            label(caption, (3.012, y, z), 0.011, marks, hull)
    for y in (-0.128, 0.128):
        rod("Control panel thumb wheel", (3.019, y, 0.867), (3.019, y, 0.949), 0.011, trim, hull, 14)
        for i in range(5):
            z = 0.871 + 0.017 * i
            rod("Thumb wheel knurl", (3.011, y, z - 0.002), (3.011, y, z + 0.002), 0.006, key, hull, 10)
    box("Data display housing", (3.087, -0.337, 0.967), (0.050, 0.188, 0.052), trim, hull, radius=0.010)
    box("Data display recessed glass", (3.058, -0.337, 0.968), (0.010, 0.172, 0.038), glass, hull, radius=0.006)
    display_surface("DataDisplay", [(3.052,-.337+u*.082,.968+v*.017)
                    for u,v in [(1,-1),(1,1),(-1,1),(-1,-1)]],
                    [(0,0),(0,1),(1,1),(1,0)],glass,hull)
    box("Caution annunciator housing", (3.092, 0.34, 0.967), (0.055, 0.172, 0.051), housing, hull, radius=0.008)
    for y in (0.291, 0.340, 0.389):
        box("Caution annunciator lens", (3.062, y, 0.970), (0.008, 0.042, 0.031), glass, hull, radius=0.004)


def ring(name, p, radius, width, finish, hull):
    vertex = [dial_point(p, r, 2 * pi * i / 36, 0.029)
              for r in (radius - width, radius) for i in range(36)]
    faces = [(i, i + 36, (i + 1) % 36 + 36, (i + 1) % 36) for i in range(36)]
    mesh(name, vertex, faces, finish, hull)


def gauge(hull, animated, point, radius, name, tick_labels, bezel, face, scale, pointer):
    x, y, z = point
    rod(name + " instrument face", (x - 0.021, y, z), (x + 0.027, y, z), radius, face, hull, 40)
    ring(name + " bezel", point, radius * 1.06, radius * 0.15, bezel, hull)
    for i in range(len(tick_labels)):
        a = (i / (len(tick_labels) - 1) * 2 - 1) * 0.75 * pi
        first = dial_point(point, radius * 0.90, a, 0.030)
        end = dial_point(point, radius * 0.78, a, 0.030)
        rod(name + " mark", first, end, 0.0017, scale, hull, 6)
        if i % 2 == 0:
            label(tick_labels[i], dial_point(point, radius * 0.64, a, 0.034), radius * 0.20, scale, hull)
    label(name, (x - 0.033, y, z - radius * 0.36), radius * 0.18, scale, hull)
    rod(name + " needle", (x - 0.037, y, z - radius * 0.13),
        (x - 0.037, y, z + radius * 0.79), radius * 0.022, pointer, animated, 10)
    rod(name + " hub", (x - 0.041, y, z), (x - 0.033, y, z), radius * 0.089, bezel, animated, 16)


def sphere_band(name, center, r, upper, finish, parent):
    x, y, z = center
    steps, segments = 28, 8
    lower, higher = (0, pi / 2) if upper else (-pi / 2, 0)
    vertices = [(x+r*cos(a)*cos(b), y+r*cos(a)*sin(b), z+r*sin(a))
                for a in [lower+(higher-lower)*i/segments for i in range(segments+1)]
                for b in [2*pi*j/steps for j in range(steps)]]
    faces = [(i*steps+j, i*steps+(j+1)%steps, (i+1)*steps+(j+1)%steps, (i+1)*steps+j)
             for i in range(segments) for j in range(steps)]
    mesh(name, vertices, faces, finish, parent, smooth=True)


def attitude(hull, animated, point, bezel, marks, sky, earth):
    x, y, z = point
    r = 0.087
    for upper, finish in [(True, sky), (False, earth)]:
        sphere_band("Attitude sky" if upper else "Attitude ground", point, r, upper, finish, animated)
    for degrees in [-20, -10, 0, 10, 20]:
        alpha = degrees * pi / 180
        rx = x - r * cos(alpha) - 0.001
        rz = z + r * sin(alpha)
        half = (0.44 if not degrees else 0.26 if abs(degrees) == 10 else 0.20) * r
        rod("Pitch ladder", (rx, y - half, rz), (rx, y + half, rz), 0.0017, marks, animated, 8)
    # The pilot looks down at the sphere from above the panel. Project its
    # apparent centre onto the recessed face so the shell masks the rim.
    rim = (x - r + 0.019, y, z + 0.029)
    ring("Attitude frame", rim, r * 1.27, r * 0.39, bezel, hull)
    for side in (-1, 1):
        rod("Attitude aircraft reference", (x-r-0.005, y + side * r * 0.48, z),
            (x-r-0.005, y + side * r * 0.84, z), 0.0025, marks, hull, 8)


def compass(hull, animated, point, bezel, face, scale, pointer):
    x, y, z = point
    r = 0.09
    rod("Heading card", (x - 0.021, y, z), (x + 0.018, y, z), r, face, animated, 36)
    ring("Heading bezel", point, r * 1.07, r * 0.14, bezel, hull)
    for i in range(36):
        a = i * pi / 18
        rod("Heading mark", dial_point(point, r * 0.88, a, 0.024),
            dial_point(point, r * (0.73 if i % 3 == 0 else 0.81), a, 0.024), 0.0014, scale, animated, 6)
    for i, text in enumerate("NESW"):
        label(text, dial_point(point, 0.050, i * pi / 2, 0.026), 0.024, scale, animated)
    rod("True heading index", (x-0.032, y, z+r*0.63), (x-0.032, y, z+r*1.06), 0.0026, pointer, hull, 8)


def batch_static_cockpit(children):
    # The three display surfaces retain their mesh names and original UVs.
    isolated = {"ConsoleLeft", "ConsoleRight", "DataDisplay", "HUD combiner glass", "HUDDisplay", "LeftDisplay", "RightDisplay", "LeftDisplayPage", "RightDisplayPage", "Seat headrest",
                "Seat headrest backing", "Reclined seat shell", "Reclined seat pad"}
    groups = defaultdict(list)
    for child in children:
        if child.type == "MESH" and child.name not in isolated and len(child.data.materials) == 1:
            groups[child.data.materials[0]].append(child)
    for finish, parts in groups.items():
        if len(parts) < 2:
            continue
        bpy.ops.object.select_all(action="DESELECT")
        for part in parts:
            part.select_set(True)
        bpy.context.view_layer.objects.active = parts[0]
        bpy.ops.object.join()
        parts[0].name = "Cockpit " + finish.name


def cockpit(hull, links, pivots):
    existing = set(hull[0].children)
    dark = graphite()
    wall = material("Graphite avionics housings", (0.061, 0.068, 0.076), roughness=0.69)
    cushion = material("Seat upholstery", (0.081, 0.088, 0.072), roughness=0.94)
    bezel = material("Instrument bezel", (0.053, 0.059, 0.068), 0.15, roughness=0.58)
    trim = material("Machined control panel trim", (0.14, 0.145, 0.158), 0.35, roughness=0.48)
    belts = material("Seat harness webbing", (0.24, 0.22, 0.155), roughness=0.90)
    accent = material("Guarded control cap", (0.44, 0.080, 0.052), roughness=0.48)
    key = material("Molded cockpit switches", (0.135, 0.143, 0.152), roughness=0.67)
    face = material("Instrument dial", (0.016, 0.024, 0.023), emission=0.2)
    scale = material("Instrument phosphorescent paint", (0.71, 0.76, 0.58), emission=0.48)
    pointer = material("Instrument pointer", (0.92, 0.60, 0.23), emission=0.65)
    sky = material("Attitude indicator sky", (0.082, 0.21, 0.39), emission=0.24)
    earth = material("Attitude indicator ground", (0.27, 0.115, 0.056), emission=0.24)
    deck(hull, dark, wall, cushion, bezel, trim, key, accent, belts)
    hud_combiner(hull, bezel, material("HUD optical glass", (0.09, 0.24, 0.18), roughness=0.10, alpha=0.085))
    display_glass = material("Avionics screen glass", (0.011, 0.021, 0.022), roughness=0.31)
    integrated_panel(hull, dark, key, scale, trim, display_glass)
    multifunction_display(hull, "LeftDisplay", 0.34, dark, display_glass, key, bezel)
    multifunction_display(hull, "RightDisplay", -0.34, dark, display_glass, key, bezel)
    for name, title, labels, radius in [
        ("AirspeedNeedle", "TAS KT", [str(i) for i in range(0, 801, 100)], 0.061),
        ("AltitudeNeedle", "MSL ×1000 FT", [str(i) for i in range(0, 51, 5)], 0.061),
        ("PowerNeedle", "PWR %", [str(i) for i in range(0, 101, 10)], 0.048),
    ]:
        gauge(hull, links[name], pivots[name], radius, title, labels, bezel, face, scale, pointer)
    attitude(hull, links["AttitudeSphere"], pivots["AttitudeSphere"], bezel, scale, sky, earth)
    compass(hull, links["HeadingRose"], pivots["HeadingRose"], bezel, face, scale, pointer)
    batch_static_cockpit([part for part in hull[0].children if part not in existing])
