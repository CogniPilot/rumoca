"""Generate the original F-16 exterior GLB with Blender's bundled Python."""
from argparse import ArgumentParser
from bisect import bisect_right
from collections import defaultdict
from math import cos, pi, sin, sqrt
from os import environ
from pathlib import Path
from subprocess import run as run_tool
import sys
import re

import bmesh
import bpy
from mathutils import Vector

AUTHORING = Path(__file__).resolve().parent
ROOT = AUTHORING.parents[4] / "modelica/packs/RumPakStd/Entities/F16/Resources"
sys.path.insert(0, str(AUTHORING))

from airframe_mesh import MATERIALS, blend_sections, cockpit_row, coat, loft, material, mesh, node, panel, rod, section_strip, shaped_loft
from airframe_surfaces import livery, service_panels, tail, wing, wingtip
from cockpit import cockpit
from canopy import canopy, check_travel
from exterior_lights import exterior_lights
from gear_bays import make_bays, run, undercarriage
from nozzle import nozzle, rotors
from tail_details import tail_hardware
from inlet import intake
from arcade_pieces import export_pieces, rail as pylon

RIG = (ROOT.parent / "Rig.mo").read_text()
PIVOTS = [
    tuple(float(value) for value in row.split(","))
    for row in re.search(r"pivots\[linkCount,3\]=\[(.*?)\]", RIG, re.S)[1].split(";")
]
LINK_NAMES = re.findall(r'"([A-Za-z]+)"', re.search(r"linkNames.*?\{(.*?)\}", RIG, re.S)[1])
AXES = [tuple(float(value) for value in row.split(","))
        for row in re.search(r"axes\[linkCount,3\]=\[(.*?)\]", RIG, re.S)[1].split(";")]
ARGS = ArgumentParser(description=__doc__)
ARGS.add_argument("--output", type=Path, default=ROOT / "Visualization" / "F16.glb")
ARGS.add_argument("--blend", type=Path, help="Save the editable airframe and all its textures")
ARGS.add_argument("--material-python", default="python3",
                  help="Python interpreter with Pillow")
ARGS.add_argument("--check-travel",action="store_true")
OPTIONS = ARGS.parse_args(sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else [])
OUTPUT = OPTIONS.output
# Pillow must load native extensions against the selected Python's libraries.
# Blender and the build shell can supply an incompatible libdl or image codec.
material_env = environ.copy()
material_env.pop("LD_LIBRARY_PATH", None)
run_tool([OPTIONS.material_python, AUTHORING / "Materials" / "derive-maps.py", MATERIALS],
         check=True, env=material_env)


def rig_values(field):
    return tuple(float(n) for n in re.search(field+r"\[3\].*?=\{([^}]*)\}", RIG)[1].split(","))


def wheel(name, center, radius, width, parent):
    x, y, z = center
    rings = [(-.50,.65),(-.51,.79),(-.473,.903),(-.386,.966),(-.31,.994)]
    for groove in (-.208,0,.208):
        rings.extend([(groove-.043,1),(groove-.025,.977),(groove+.025,.977),(groove+.043,1)])
    rings += [(-y,r) for y,r in reversed(rings[:5])]
    steps = 44
    vertices = [(x+radius*r*cos(2*pi*i/steps),y+t*width,z+radius*r*sin(2*pi*i/steps))
                for t,r in rings for i in range(steps)]
    faces = [(j*steps+i,(j+1)*steps+i,(j+1)*steps+(i+1)%steps,j*steps+(i+1)%steps)
             for j in range(len(rings)-1) for i in range(steps)]
    faces.extend([tuple(range(steps)), tuple(reversed(range(len(vertices)-steps,len(vertices))))])
    mesh(name + " molded tire", vertices, faces, rubber, parent, smooth=True)
    for side in (-1,1):
        def axle(tag, distance, height, size, finish, dx=0, dz=0, steps=32):
            y0 = y + side * width * distance
            rod(name+" "+tag, (x+dx,y0,z+dz), (x+dx,y0+side*height,z+dz),
                radius*size, finish, parent, steps)
        axle("rim lip",.485,.013,.565,white)
        axle("rim shadow",.488+.013/width,.005,.511,dark)
        axle("wheel dish",.488+.018/width,.004,.477,white)
        axle("brake hub",.488+.022/width,.014,.237,steel)
        axle("axle cap",.488+.036/width,.008,.142,white)
        for j in range(10):
            a = j*pi/5
            axle("vent",.488+.022/width,.0018,.087,dark,
                 radius*.362*cos(a),radius*.362*sin(a),14)
            axle("flange bolt",.488+.036/width,.005,.028,dark,
                 radius*.178*cos(a),radius*.178*sin(a),6)


def interpolate(points, offsets, x):
    i = min(len(points)-2, max(0, bisect_right(offsets, x)-1))
    a, b = points[i:i+2]
    t = (x-a[0])/(b[0]-a[0])
    return [p+t*(q-p) for p, q in zip(a[1:], b[1:], strict=True)]


def cockpit_sections(fuselage):
    # Lower metal/glass interface shared by the cockpit cut, sill and hood.
    # The shoulder of the bubble rolls gently inwards at the waist.
    profile = list(blend_sections([
        (.92, .887, .902), (1.15, .761, 1.005), (1.36, .693, 1.093),
        (1.72, .650, 1.265), (2.14, .603, 1.436), (2.74, .553, 1.556),
        (3.12, .519, 1.534), (3.55, .484, 1.384), (3.92, .453, 1.145),
        (4.38, .426, .776), (4.57, .449, .627), (4.68, .484, .548),
    ],16))
    stations = [station[0] for station in profile]
    for x,width,height,center in fuselage:
        if OPENING[0] <= x <= OPENING[1]:
            sill,crown = interpolate(profile,stations,x)
            half = width*sqrt(max(.012,1-((sill-center)/height)**2))
            if x>2.94:
                # An elliptic foredeck turns continuously around the windshield.
                t = min(1,(x-2.94)/.82)
                rim = .564*sqrt(1-((x-2.88)/1.818)**2)
                half += (rim-half)*t*t*(3-2*t)
            sill = center + height*sqrt(1-(half/width)**2)
            yield x,half,sill,max(.012,crown-sill)


def cockpit_tub(hull, opening, trim):
    window = list(opening.values())
    shoulders = [s for s in body_rows if s[0] in opening]
    for side in (-1, 1):
        top, ledge, floor = [], [], []
        for x, half, sill, _ in window:
            top.append((x, side*half, sill))
            ledge.append((x, side*(half-.057), sill-.022))
            floor.append((x, side*min(.55,half-.036), .221))
        for name, a, b, mat in [
            ("Fixed sill",top,ledge,trim),
            ("Cockpit liner",ledge,floor,trim),
        ]:
            count = len(a)
            faces = [(i,i+1,i+count+1,i+count) for i in range(count-1)]
            if side > 0:
                faces = [face[::-1] for face in faces]
            mesh(name, a+b, faces, mat, hull, smooth=True, mapping="cylinder")
    for j,label in [(0,"Rear"),(-1,"Forward")]:
        x,half,z,_ = window[j]
        arc = cockpit_row(shoulders[j],HULL_STEPS,window[j])[HULL_STEPS//7: HULL_STEPS//2-HULL_STEPS//7+1]
        width = min(.55,half-.036)
        rim = arc+[(x,-half+.057,z-.022),(x,-width,.221),(x,width,.221),(x,half-.057,z-.022)]
        face = tuple(range(len(rim)))
        mesh(label+" cockpit bulkhead",rim,[face if j==0 else face[::-1]],trim,hull)
    for end,label in [(lambda x:x<=1.94,"Rear shelf"),(lambda x:x>=3.67,"Cowl support")]:
        rows = [[(x,-y+.022,z-.014),(x,y-.022,z-.014),
                 (x,y-.022,.22),(x,-y+.022,.22)]
                for x,y,z,_ in window if end(x)]
        section_strip(label,rows,trim,hull,False)


def mirrored(points, side):
    return [(x, side * y, z) for x, y, z in points]

def check_fittings():
    from mathutils.bvhtree import BVHTree
    flight = (ROOT.parent / "Flight.mo").read_text()
    offsets = re.search(r"final offset=\[([^\]]+)\]",flight)[1].split(";")
    mount, _ = pylon(steel,dark)
    for row in offsets[2:]:
        x,y,z = map(float,row.split(","))
        wing = bpy.data.objects["Blended wing "+("Left" if y>0 else "Right")].data
        bvh = BVHTree.FromPolygons([v.co for v in wing.vertices],[p.vertices[:] for p in wing.polygons])
        contact = 0
        for obj in mount.children:
            for vertex in obj.data.vertices:
                p = vertex.co + Vector((-y,x,z))
                if p.z < 0:
                    continue
                top = bvh.ray_cast((p.x,p.y,1),(0,0,-1))[0]
                bottom = bvh.ray_cast((p.x,p.y,-1),(0,0,1))[0]
                if top is None or bottom is None or p.z < bottom.z:
                    continue
                assert p.z < top.z-.008, (row,obj.name,p,top)
                contact += 1
        assert contact>=4, ("Floating saddle",row,contact)
    for obj in list(mount.children)+[mount]:
        bpy.data.objects.remove(obj,do_unlink=True)
    print("All four saddles seated below the upper wing skin")


def bake_tail_paint():
    # Keep the stencils editable in the source and export each painted panel
    # as a single mesh. Hosts move or hide its material layers together.
    for name in ("Swept fixed fin", "Vertical tail cap"):
        panel = bpy.data.objects[name]
        paint = [child for child in panel.children if child.type == "MESH"]
        with bpy.context.temp_override(active_object=panel,selected_editable_objects=[panel,*paint]):
            bpy.ops.object.join()


def batch_skin(roots):
    preserved = {"HUDDisplay","LeftDisplay","RightDisplay","LeftDisplayPage","RightDisplayPage","Nozzle interior","Exhaust petals",
                 "Fan_Sharp","Fan_Swept","Turbine_Sharp","Turbine_Swept","ConsoleLeft","ConsoleRight","DataDisplay",
                 "InletPositionLeft","InletPositionRight","TailPosition","TailStrobe",
                 "LandingLamp","TaxiLamp","Swept fixed fin","Vertical tail cap"}
    prefixes = ("Deck","Blended wing ","Tip rail ","Navigation lens ","Fin static wick")
    for root in roots:
        groups = defaultdict(list)
        for part in root.children:
            if part.type == "MESH" and part.name not in preserved and not part.name.startswith(prefixes):
                groups[tuple(part.data.materials)].append(part)
        for parts in groups.values():
            if len(parts) < 2:
                continue
            with bpy.context.temp_override(active_object=parts[0],selected_editable_objects=parts):
                bpy.ops.object.join()


bpy.ops.object.select_all(action="SELECT")
bpy.ops.object.delete(use_global=False)
body = node("Airframe", (0, 0, 0))
links = {name: node(name, pivot) for name, pivot in zip(LINK_NAMES, PIVOTS, strict=True)}

gray = coat("Matte upper airframe paint", "upper")
light_gray = coat("Matte lower airframe paint", "lower")
nose = coat("Radar-transparent gray radome", "radome")
glass = material("Tinted canopy glazing", (.212, .219, .193), .025, .105, alpha=.245)
steel = material("Satin steel", (0.39, 0.42, 0.45), 0.72, 0.34)
dark = material("Intake and nozzle interiors", (0.021, 0.024, 0.028))
rubber = material("Tire rubber", (0.024, 0.024, 0.026))
white = material("Gear enamel", (0.71, 0.71, 0.66), 0.17)
red = material("Port navigation lens", (0.53, 0.025, 0.021), 0.22, 0.24)
green = material("Starboard navigation lens", (0.02, 0.39, 0.22), 0.22, 0.24)
seam = material("Gray panel joints", (0.097, 0.112, 0.129), roughness=0.74)

fuselage_stations = [
    (-6.735, 0.54, 0.54, -0.105), (-6.57, 0.56, 0.56, -0.10),
    (-5.35, 0.76, 0.67, -0.06), (-3.64, 0.94, 0.779, -0.03),
    (-1.70, 1.05, 0.86, 0.00), (0.08, 1.10, 0.87, 0.02),
    (0.92, 1.06, 0.85, 0.045), (1.15, 1.03, 0.83, 0.045), (1.36,1.018,.833,.049), (1.72, .99, .827, .050),
    (2.45, 0.91, 0.78, 0.034), (3.14, 0.805, 0.71, 0.02), (3.63, 0.74, 0.65, 0.002),
    (4.16, 0.68, 0.58, -0.02), (4.46,.647,.551,-.026),
    (4.606,.631,.538,-.03), (4.68,.623,.531,-.031), (5.082, 0.58, 0.50, -0.04),
]
HULL_STEPS = 84
OPENING = (.92, 4.68)
body_rows = [row for row in blend_sections(fuselage_stations) if row[0]<2.45 or row[0]>4.68]
body_rows.extend(row for row in blend_sections(fuselage_stations,13) if 2.45<=row[0]<=4.68)
body_rows.sort()
body_x = [row[0] for row in body_rows]


def shoulder(x,y):
    width,height,center = interpolate(body_rows,body_x,x)
    return center+height*sqrt(1-(y/width)**2)


sections = list(cockpit_sections(body_rows))
aperture = {s[0]: s for s in sections if OPENING[0] <= s[0] <= OPENING[1]}
# The underside flattens over the inlet splitter before blending into the radome.
def splitter_clearance(x):
    profile = [(1.45,0), (2.45,.197), (3.14,.290), (3.63,.251), (3.935,.213), (4.16,.184), (5.082,0)]
    if x < profile[0][0]:
        return 0
    curve = list(blend_sections(profile))
    return interpolate(curve,[s[0] for s in curve],x)[0]


fuselage = loft("Fuselage", body_rows, gray, body, lower=light_gray,
    belly_lift=splitter_clearance,
    opening=aperture, steps=HULL_STEPS, cap_front=False, cap_back=False,
    underside_cut=lambda x,y,z: (-.75<x<1.53 and z<-.33 and abs(y)<.985)
    or (1.42<x<3.30 and abs(y)<.645 and z<-.215))
forward_gray = coat("Forward fuselage paint", "forward")
fuselage.data.materials.append(forward_gray)
# Split the skin and its UVs on the paint plane, including across curved panels.
surface = bmesh.new()
surface.from_mesh(fuselage.data)
bmesh.ops.bisect_plane(surface,geom=[*surface.verts,*surface.edges,*surface.faces],
                        plane_co=(0,.55,0),plane_no=(0,1,-.9),dist=.000001)
for face in surface.faces:
    point = face.calc_center_median()
    if face.material_index == 0 and point.y > .55 + .9*point.z:
        face.material_index = 2
surface.to_mesh(fuselage.data)
surface.free()
service_panels(fuselage_stations, seam, body)
shaped_loft("Nose cone", [
    (5.08, 0.581, 0.501, -0.04), (5.62, 0.488, 0.436, -0.055), (6.20, 0.376, 0.34, -0.083),
    (6.70, 0.220, 0.207, -0.108), (7.08, 0.094, 0.098, -0.126), (7.28, 0.027, 0.027, -0.136),
    (7.34, 0.012, 0.012, -0.138),
], nose, body, cap_back=False)
loft("Airspeed pitot probe", [(7.309,0.018,0.018,-0.137),(7.39,0.010,0.010,-0.137),
    (7.678,0.0035,0.0035,-0.137)], steel, body, steps=16)
shaped_loft("Dorsal spine fairing", [
    (-6.55, 0.10, 0.052, 0.434), (-5.15, 0.44, 0.23, 0.57),
    (-3.45, 0.45, 0.20, 0.691), (-1.90, 0.42, 0.12, 0.81), (0.92, 0.20, 0.049, 0.85),
], gray, body)
cockpit_tub(body, aperture, dark)
canopy(body, links["Canopy"], glass, dark, forward_gray, steel, sections, PIVOTS[13], shoulder)
cockpit(body, links, dict(zip(LINK_NAMES, PIVOTS, strict=True)),
        float(re.search(r'attitudeTilt\(.*?\)=([0-9.]+)',RIG)[1]))
if OPTIONS.check_travel:
    check_travel(body,links["Canopy"],float(re.search(r'canopyStop\(.*?\)=([0-9.]+)',RIG)[1]))
door_grids = intake(body, light_gray, steel, dark, PIVOTS[LINK_NAMES.index("Fan")])
nozzle(body, steel, dark, float(re.search(r'nozzleStop\(.*?\)=([0-9.]+)',RIG)[1]))
rotors(links)

for side, label in ((1, "Left"), (-1, "Right")):
    wing(side, label, gray, body, links)
    rail = wingtip(side, label, body, light_gray, steel, dark, red if side > 0 else green)
    batch_skin([rail])

tail_hardware(body,links,gray,light_gray,dark,-AXES[LINK_NAMES.index("SpeedBrakeUpper")][2])
rudder = LINK_NAMES.index("Rudder")
tail(forward_gray, body, links, PIVOTS[rudder], AXES[rudder])
livery(body,rig_values("arcadePort"))
make_bays(body,links,light_gray,white,steel,*door_grids)
undercarriage(body,links,dict(zip(LINK_NAMES, PIVOTS, strict=True)),
              rig_values("strutTravel"),white,steel,dark,rubber)
for label, radius, width in zip(
        ("NoseWheel", "MainWheelLeft", "MainWheelRight"),
        rig_values("wheelRadii"), rig_values("wheelWidths"), strict=True):
    wheel(label, PIVOTS[LINK_NAMES.index(label)], radius, width, links[label])
exterior_lights(body, links)
if OPTIONS.check_travel:
    check_fittings()
if OPTIONS.blend:
    bpy.context.view_layer.update()
    bpy.ops.file.pack_all()
    bpy.ops.wm.save_as_mainfile(filepath=str(OPTIONS.blend.resolve()),compress=True)
bake_tail_paint()
batch_skin([body[0],*(part[0] for part in links.values())])
bpy.ops.export_scene.gltf(filepath=str(OUTPUT),
                          export_format="GLB", export_yup=True, export_extras=True, export_vertex_color="ACTIVE")
GAME = OUTPUT.with_name(OUTPUT.stem+"-game.glb")
export_pieces(GAME)
EXPORTED_SCENES = {
    OUTPUT: ["Airframe", *LINK_NAMES],
    GAME: ["AIM9X", "Pylon", "Cannon", "CannonRound", "Tracer"],
}
