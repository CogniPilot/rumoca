"""Variable-area exhaust with a stationary hinge ring and recessed burner."""
from math import cos, pi, sin

from airframe_mesh import gltf_axes, loft, material, mesh


def nozzle(parent, steel, dark):
    loft("Exhaust collar", [(-6.79, .55, .55, -.11), (-6.66, .56, .56, -.10)], steel, parent)
    loft("Nozzle interior", [(-6.86, .47, .47, -.11), (-6.84, .47, .47, -.11)], dark, parent)
    # Follow a petal from its fixed hinge to the lip, then return along the liner.
    # The seams between adjacent leaves are recessed, including at full opening.
    stations = [(-6.76,.545,0),(-6.84,.548,.003),(-7.17,.468,.081),
                (-7.35,.414,.127),(-7.365,.402,.127),(-7.358,.375,.127),
                (-7.31,.369,.118),(-7.04,.397,.043),(-6.85,.445,0)]
    edge = [(-.5,-.015),(-.415,-.015),(-.398,0),(0,.006),(.398,0),(.415,-.015)]
    contour = [(2*pi*(i+t)/16, depth) for i in range(16) for t,depth in edge]
    count = len(contour)
    def profile(opening):
        for row,(x,radius,travel) in enumerate(stations):
            for angle,depth in contour:
                r = radius + opening*travel + depth*(1 if row<5 else -.52)
                yield (x, r*cos(angle), -.11+r*sin(angle))
    faces = []
    for row in range(len(stations)-1):
        for i in range(count):
            a, b = row*count+i, row*count+(i+1)%count
            faces.append((a,a+count,b+count,b))
    metal = material("Heat-tinted titanium", (.32,.279,.235), .55,.41)
    shell = mesh("Exhaust petals",list(profile(0)),faces,metal,parent)
    shell.data.materials.append(dark)
    shell.data.materials.append(steel)
    for face in shell.data.polygons:
        row, index = divmod(face.index,count)
        face.material_index = 1 if index%len(edge) in (0,5) or row>=6 else 2 if row in (3,4) else 0
    shell.shape_key_add(name="Basis")
    expanded = shell.shape_key_add(name="NozzleOpen")
    for point, position in zip(expanded.data,profile(1),strict=True):
        point.co = gltf_axes(position)-parent[1]
