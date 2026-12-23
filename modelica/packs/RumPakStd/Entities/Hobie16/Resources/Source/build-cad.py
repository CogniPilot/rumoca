"""Build an editable FreeCAD assembly from the Blender hull sections."""

import json
import os
from pathlib import Path

import FreeCAD as App
import Mesh
import Part
import Sketcher

output = Path(os.environ["HOBIE_CAD_OUTPUT"])
source = json.loads(Path(os.environ["HOBIE_CAD_REFERENCE"]).read_text())
doc = App.newDocument("Hobie16")
doc.Label = "Hobie 16"
dimensions = doc.addObject("Spreadsheet::Sheet", "Dimensions")
stations = source["sections"]
x_min, x_max = stations[0][0], stations[-1][0]
points = [point for _,outline in stations for point in outline]
y_min, y_max = min(p[0] for p in points), max(p[0] for p in points)
y_center = (y_min + y_max) / 2
length = x_max-x_min
beam = y_max-y_min
depth = max(p[1] for p in points)-min(p[1] for p in points)
rows = [
    ("HullLength", f"{length} mm"),
    ("HullBeam", f"{beam} mm"),
    ("HullDepth", f"{depth} mm"),
    ("HullRocker", "0 mm"),
    ("HalfSpacing", f"{y_center} mm"),
    ("FrontBeamX", "405 mm"),
    ("AftBeamX", "-1400 mm"),
    ("BeamHeight", "375 mm"),
    ("FrontCrown", "68 mm"),
    ("AftCrown", "35 mm"),
    ("FrontSweep", "35 mm"),
    ("MastLength", "8070 mm"),
    ("MastStepHeight", "410 mm"),
]
for row, (name, value) in enumerate(rows, 1):
    dimensions.set(f"A{row}", name)
    dimensions.set(f"B{row}", "=" + value)
    dimensions.setAlias(f"B{row}", name)


def loft(name, profiles, *, ruled=False):
    solid = doc.addObject("Part::Loft", name)
    solid.Sections = profiles
    solid.Solid = True
    solid.Ruled = ruled
    for profile in profiles:
        profile.Visibility = False
    return solid


hull_axes = App.Rotation(App.Vector(0, 0, 1), App.Vector(0, -1, 0), App.Vector(1, 0, 0), "XYZ")
profiles = []
for index, (x, outline) in enumerate(stations, 1):
    profile = doc.addObject("Sketcher::SketchObject", f"HullSection{index:02d}")
    profile.Label = f"Hull station {x:g} mm"
    profile.Placement = App.Placement(App.Vector(x, 0, 0), hull_axes)
    normalized = (x - (x_min+x_max)/2)/(length/2)
    profile.setExpression("Placement.Base.z", f"{normalized**2} * Dimensions.HullRocker")
    vertices = [App.Vector(z, y_center - y, 0) for y, z in outline]
    edges = [Part.LineSegment(a, b) for a, b in zip(vertices, vertices[1:] + vertices[:1])]
    indices = profile.addGeometry(edges, False)
    # Keep the outline closed when a station point is moved in Sketcher.
    profile.addConstraint([
        Sketcher.Constraint("Coincident", a, 2, b, 1)
        for a, b in zip(indices, indices[1:] + indices[:1])
    ])
    profiles.append(profile)

master = loft("HullMaster", profiles, ruled=True)
master.Label = "Hull master (edit the station sketches here)"
master.Visibility = False
mirror = doc.addObject("Part::Mirroring", "HullMirror")
mirror.Source = master
mirror.Normal = App.Vector(0, 1, 0)
mirror.Visibility = False
for name, label, shape, spacing in (
    ("PortHull", "Port hull", master, "Dimensions.HalfSpacing"),
    ("StarboardHull", "Starboard hull (mirrored)", mirror, "-Dimensions.HalfSpacing"),
):
    hull = doc.addObject("App::Link", name)
    hull.Label = label
    hull.setLink(shape)
    hull.setExpression("LinkPlacement.Base.y", spacing)
    for axis, value, dimension in (("x", length, "Length"), ("y", beam, "Beam"), ("z", depth, "Depth")):
        hull.setExpression("ScaleVector." + axis, f"Dimensions.Hull{dimension} / ({value} mm)")

beam_axes = App.Rotation(App.Vector(1, 0, 0), -90)
for end in ("Front", "Aft"):
    profiles = []
    for index, fraction in enumerate((-1, -0.75, -0.5, 0, 0.5, 0.75, 1), 1):
        crown = 1-fraction**2
        profile = doc.addObject("Sketcher::SketchObject", f"{end}BeamSection{index}")
        profile.Placement.Rotation = beam_axes
        profile.setExpression("Placement.Base.x",
            "Dimensions.FrontBeamX + " + str(crown) + " * Dimensions.FrontSweep" if end == "Front" else "Dimensions.AftBeamX")
        profile.setExpression("Placement.Base.y", f"{fraction} * Dimensions.HalfSpacing")
        profile.setExpression("Placement.Base.z", f"Dimensions.BeamHeight + {crown} * Dimensions.{end}Crown")
        profile.addGeometry(Part.Ellipse(App.Vector(), 57, 50), False)
        profiles.append(profile)
    loft(f"{end}Crossbeam", profiles)

mast = doc.addObject("Part::Cylinder", "Mast")
mast.Radius = 44
mast.Placement.Rotation = App.Rotation(App.Vector(0, 1, 0), -6.42)
mast.setExpression("Height", "Dimensions.MastLength")
mast.setExpression("Placement.Base.x", "Dimensions.FrontBeamX + Dimensions.FrontSweep")
mast.setExpression("Placement.Base.z", "Dimensions.MastStepHeight")

reference = doc.addObject("App::DocumentObjectGroup", "MeshReference")
reference.Label = "Original mesh reference (toggle visibility)"
for name, faces in source["reference"].items():
    feature = doc.addObject("Mesh::Feature", "Reference" + name.title().replace(" ", ""))
    feature.Label = name
    feature.Mesh = Mesh.Mesh(faces)
    reference.addObject(feature)
    feature.Visibility = False
reference.Visibility = False
doc.recompute()

for name in ("PortHull", "StarboardHull", "FrontCrossbeam", "AftCrossbeam", "Mast"):
    obj = doc.getObject(name)
    shape = obj.Shape
    if "Invalid" in obj.State or shape.isNull() or not shape.isValid() or shape.Volume <= 0:
        raise ValueError(f"{name} did not build a valid solid")
doc.PortHull.Visibility = True
doc.StarboardHull.Visibility = True
doc.saveAs(str(output))
print(f"Saved {output}")
