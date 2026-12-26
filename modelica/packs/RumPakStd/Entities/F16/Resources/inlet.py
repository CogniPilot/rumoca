"""F-16 chin inlet in forward-left-up body coordinates."""
from math import copysign, cos, pi, sin

from airframe_mesh import blend_sections, material, mesh, rod


def intake(body, skin, edge, dark):
    # Follow the lower fuselage from aft to front, round the lip, then
    # turn back up over the nose wheel bay. Wind the liner towards the flow.
    shell = [(-2.24, .52, -.44, -.91), (-.59, .67, -.41, -1.10),
             (1.26, .73, -.40, -1.205), (2.91, .73, -.49, -1.184),
             (3.30, .717, -.60, -1.246), (3.66, .693, -.69, -1.285)]
    lip = [(3.697, .687, -.694, -1.28), (3.714, .671, -.706, -1.268),
           (3.70, .654, -.722, -1.252), (3.66, .645, -.729, -1.24)]
    duct = [(3.48, .626, -.712, -1.196), (3.26, .60, -.648, -1.075),
            (3.04, .585, -.516, -.895), (2.88, .572, -.403, -.779),
            (2.52, .542, -.247, -.666), (2.04, .50, -.15, -.61)]
    path = list(blend_sections(shell, 4)) + lip + duct
    steps = 64
    points, faces, zones = [], [], []
    for j, (x, width, top, bottom) in enumerate(path):
        for i in range(steps):
            theta = i*2*pi/steps
            y, z = cos(theta), sin(theta)
            # The upper edge is nearly flat. The lower half is a broad bowl.
            height = copysign(abs(z)**(.43 if z > 0 else 1.14), z)
            points.append((x, width*y, top+(bottom-top)*(.5-.5*height)))
            if not j:
                continue
            a = (j-1)*steps+i
            b = (j-1)*steps+(i+1)%steps
            if 1.55 < (path[j-1][0]+x)/2 < 2.92 and abs(y*width)<.265 and z<0 and j<=20:
                continue
            faces.append((a,b,b+steps,a+steps))
            zones.append(0 if j<=20 else 1 if j<=23 else 2 if j<=25 else 3 if j==26 else 4)
    faces.append(tuple(range(len(points)-steps,len(points))))
    zones.append(4)
    obj = mesh("Chin inlet",points,faces,skin,body,smooth=True,mapping="cylinder")
    for finish in (edge, material("Intake ivory",(.40,.31,.20),.06,.43),
                   material("Intake throat",(.135,.088,.051)),dark):
        obj.data.materials.append(finish)
    for face,zone in zip(obj.data.polygons,zones,strict=True):
        face.material_index=zone
    rod("Inlet splitter",(3.615,0,-1.238),(3.615,0,-.718),.009,edge,body,12)
    rod("Inlet upper brace",(3.622,0,-.69),(3.622,0,-.61),.023,skin,body,12)
