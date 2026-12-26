"""Generate the original F-16 exterior GLB with Blender's bundled Python."""
from argparse import ArgumentParser
from bisect import bisect_right
from collections import defaultdict
from math import cos, pi, sin, sqrt
from pathlib import Path
import sys
import re

import bpy

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT))

from airframe_mesh import blend_sections, coat, loft, material, mesh, node, panel, rod, shaped_loft
from airframe_surfaces import service_panels, tail, wing
from cockpit import cockpit
from exterior_lights import exterior_lights
from gear_bays import make_bays
from nozzle import nozzle
from inlet import intake

RIG = (ROOT.parent / "Rig.mo").read_text()
PIVOTS = [
    tuple(float(value) for value in row.split(","))
    for row in re.search(r"pivots\[linkCount,3\]=\[(.*?)\]", RIG, re.S)[1].split(";")
]
LINK_NAMES = re.findall(r'"([A-Za-z]+)"', re.search(r"linkNames.*?\{(.*?)\}", RIG, re.S)[1])
ARGS = ArgumentParser(description=__doc__)
ARGS.add_argument("--output", type=Path, default=ROOT / "Visualization" / "F16.glb")
OUTPUT = ARGS.parse_args(sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else []).output


def wheel(name, center, radius, width, parent):
    x, y, z = center
    rings = [(-0.50, 0.77), (-0.48, 0.88), (-0.34, 0.98), (-0.25, 1.0),
             (0.25, 1.0), (0.34, 0.98), (0.48, 0.88), (0.50, 0.77)]
    steps = 32
    vertices = [(x+radius*r*cos(2*pi*i/steps),y+t*width,z+radius*r*sin(2*pi*i/steps))
                for t,r in rings for i in range(steps)]
    faces = [(j*steps+i,(j+1)*steps+i,(j+1)*steps+(i+1)%steps,j*steps+(i+1)%steps)
             for j in range(len(rings)-1) for i in range(steps)]
    faces.extend([tuple(range(steps)), tuple(reversed(range(len(vertices)-steps,len(vertices))))])
    mesh(name + " molded tire", vertices, faces, rubber, parent, smooth=True)
    rod(name + " hub", (x, y - width * 0.53, z), (x, y + width * 0.53, z), radius * 0.55, steel, parent)
    for j in range(8):
        px, pz = x+radius*.42*cos(j*pi/4), z+radius*.42*sin(j*pi/4)
        for side in (-1,1):
            rod(name + " hub fastener", (px,y+side*.53*width,pz), (px,y+side*.56*width,pz),
                radius*0.042, dark, parent, 8)


def canopy(hinge, glazing, seal, fuselage):
    sections = [
        (0.91, 0.18, 0.74, 0.04), (1.21, 0.50, 0.70, 0.34),
        (1.68, 0.62, 0.70, 0.62), (2.36, 0.64, 0.70, 0.74),
        (2.94, 0.62, 0.70, 0.68), (3.51, 0.55, 0.68, 0.57),
        (4.08, 0.45, 0.63, 0.38), (4.51, 0.28, 0.56, 0.15),
        (4.67, 0.10, 0.53, 0.03),
    ]
    sections = list(blend_sections(sections, subdivisions=4))
    hull = list(blend_sections(fuselage))
    offsets = [station[0] for station in hull]
    seated = []
    for x, half, z, rise in sections:
        i = min(len(hull)-2,max(0,bisect_right(offsets,x)-1))
        a,b = hull[i:i+2]
        t = (x-a[0])/(b[0]-a[0])
        width,height,center = [p+t*(q-p) for p,q in zip(a[1:],b[1:],strict=True)]
        sill = center+height*sqrt(max(0,1-(half/width)**2))-.008
        seated.append((x,half,sill,max(.018,z+rise-sill)))
    sections = seated
    across = 41
    shell = [(x, half*cos(i*pi/(across-1)), z+top*sin(i*pi/(across-1)))
             for x, half, z, top in sections for i in range(across)]
    faces = [(i+j*across, i+1+j*across, i+1+(j+1)*across, i+(j+1)*across)
             for i in range(across-1) for j in range(len(sections)-1)]
    mesh("Single-piece bubble glazing", shell, faces, glazing, hinge, smooth=True)
    for side in (-1, 1):
        for a, b in zip(sections, sections[1:]):
            rod("Canopy sill", (a[0], side*a[1], a[2]), (b[0], side*b[1], b[2]), 0.024, seal, hinge, 12)
    for section, tag, radius in [(sections[0],"aft",.019),(sections[-1],"front",.017)]:
        x,y,z,_ = section
        rod("Canopy "+tag+" seal",(x,-y,z),(x,y,z),radius,seal,hinge,12)


def mirrored(points, side):
    return [(x, side * y, z) for x, y, z in points]

def batch_skin(roots):
    preserved = {"HUDDisplay","LeftDisplay","RightDisplay","LeftDisplayPage","RightDisplayPage","Nozzle interior","Exhaust petals","ConsoleLeft","ConsoleRight","DataDisplay",
                 "InletPositionLeft","InletPositionRight","TailPosition","TailStrobe",
                 "LandingLamp","TaxiLamp","Swept fixed fin","Vertical tail cap"}
    prefixes = ("Blended wing ","Tip rail ","Navigation lens ","Fin static wick")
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
glass = material("Tinted canopy glazing", (0.20, 0.205, 0.187), 0.22, 0.11, alpha=0.36)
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
    (0.92, 1.06, 0.85, 0.045), (1.15, 1.03, 0.83, 0.045), (1.63, 1.00, 0.835, 0.05),
    (2.45, 0.91, 0.78, 0.034), (3.14, 0.805, 0.71, 0.02), (3.63, 0.74, 0.65, 0.002),
    (4.16, 0.68, 0.58, -0.02), (5.082, 0.58, 0.50, -0.04),
]
shaped_loft("Fuselage", fuselage_stations, gray, body, lower=light_gray, opening=(1.15, 3.63), cap_front=False,
    underside_cut=lambda x,y,z: (-2.10<x<.18 and .53<abs(y)<1.055 and z<-.47)
    or (1.97<x<3.24 and abs(y)<.57 and z<-.37))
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
canopy(links["Canopy"], glass, dark, fuselage_stations)
cockpit(body, links, dict(zip(LINK_NAMES, PIVOTS, strict=True)))
intake(body, light_gray, steel, dark)
nozzle(body, steel, dark)

for side, label in ((1, "Left"), (-1, "Right")):
    wing(side, label, gray, body, links)
    panel("Tip rail " + label, mirrored([(-1.61, 4.79, 0.11), (-1.71, 4.98, 0.11),
          (-4.06, 4.98, 0.07), (-4.06, 4.79, 0.07)], side), 0.14, light_gray, body)
    panel("Navigation lens " + label, mirrored([(-1.87, 4.88, 0.12), (-1.87, 4.985, 0.12),
          (-2.12, 4.985, 0.12), (-2.05, 4.88, 0.12)], side), 0.15, red if side > 0 else green, body)
    panel("Ventral stabilizing strake " + label, mirrored([(-3.87, 0.61, -0.60),
          (-5.91, 0.55, -0.53), (-6.30, 0.83, -1.01), (-5.33, 0.87, -1.08)], side),
          0.05, light_gray, body, (0, side, 0))
    main = links["MainGear" + label]
    rod("Main strut " + label, (-0.43, side * 0.72, -0.68), (-0.77, side * 0.98, -1.39), 0.10, white, main)
    rod("Oleo piston " + label, (-0.77, side * 0.98, -1.39), (-0.95, side * 1.10, -1.81), 0.061, steel, main)
    rod("Main brace " + label, (-0.07, side * 0.67, -0.76), (-0.95, side * 1.10, -1.81), 0.035, steel, main)
    rod("Main side stay " + label, (-0.14, side * 0.48, -0.69), (-0.56, side * 0.94, -1.29), 0.037, white, main)
    rod("Main hydraulic cylinder " + label, (-0.38, side * 0.64, -0.71), (-0.70, side * 0.93, -1.16), 0.047, steel, main)
    rod("Main hydraulic piston " + label, (-0.70, side * 0.93, -1.16), (-0.82, side * 1.03, -1.42), 0.025, steel, main)
    rod("Main brake line " + label, (-0.71, side * 1.01, -1.24), (-0.80, side * 1.15, -1.70), 0.013, rubber, main, 8)
    rod("Main torque link upper " + label, (-0.72, side * 0.93, -1.27), (-0.56, side * 1.04, -1.52), 0.026, white, main)
    rod("Main torque link lower " + label, (-0.56, side * 1.04, -1.52), (-0.87, side * 1.04, -1.67), 0.026, white, main)
    wheel("Main " + label, (-0.95, side * 1.12, -1.87), 0.30, 0.24, links["MainWheel" + label])

    for tag, direction, finish in (("Upper",1,gray),("Lower",-1,light_gray)):
        leaf = links["SpeedBrake" + tag]
        panel("Speed brake " + tag + label,
              [(-5.94,side*.62,direction*.07),(-5.94,side*1.02,direction*.07),
               (-6.89,side*.965,direction*.025),(-7.06,side*.61,direction*.025)],
              .036,finish,leaf)
        rod("Clamshell hinge",(-5.94,side*.62,direction*.07),
            (-5.94,side*1.02,direction*.07),.04,steel,leaf,12)
        for width in (.68,.89):
            rod("Brake stiffener",(-6.02,side*width,direction*.045),
                (-6.80,side*width,direction*.006),.016,steel,leaf,8)

tail(gray, body, links)
nose_gear = links["NoseGear"]
rod("Nose strut", (3.49, 0, -0.94), (3.51, 0, -1.48), 0.075, white, nose_gear)
rod("Nose oleo piston", (3.51, 0, -1.48), (3.52, 0, -1.93), 0.049, steel, nose_gear)
rod("Nose fork", (3.52, -0.17, -1.93), (3.52, 0.17, -1.93), 0.065, steel, nose_gear)
rod("Nose retracting drag brace", (3.22, 0, -0.81), (3.56, 0, -1.31), 0.042, white, nose_gear)
rod("Nose torque link upper", (3.54, 0.03, -1.45), (3.66, 0.03, -1.61), 0.024, white, nose_gear)
rod("Nose torque link lower", (3.66, 0.03, -1.61), (3.55, 0.03, -1.73), 0.024, white, nose_gear)
wheel("Nose", (3.52, 0, -1.93), 0.24, 0.18, links["NoseWheel"])
exterior_lights(body, links)
for name, original_station in {
    "NoseGear": 3.49, "NoseWheel": 3.52, "NoseGearDoor": 3.28,
    "MainGearLeft": -.43, "MainGearRight": -.43, "MainWheelLeft": -.95, "MainWheelRight": -.95,
}.items():
    root, pivot = links[name]
    for part in root.children:
        part.location.y += pivot.y - original_station
make_bays(body,links,light_gray,white,steel)
batch_skin([body[0],*(part[0] for part in links.values())])
bpy.ops.export_scene.gltf(filepath=str(OUTPUT),
                          export_format="GLB", export_yup=True)
